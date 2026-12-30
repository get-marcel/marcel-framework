package marcel.test

import cats.effect.testkit.TestControl
import cats.effect.{IO, Ref, Resource}
import cats.syntax.all.*
import com.sun.net.httpserver.HttpServer
import marcel.core.EventId
import marcel.read.CommittedState
import marcel.runtime.*
import marcel.runtime.store.*
import munit.CatsEffectSuite

import java.net.{HttpURLConnection, InetAddress, InetSocketAddress}
import java.nio.file.{Files as JFiles, Path}
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*

class StandbyDatabaseSpec extends CatsEffectSuite:

  private val uuid = "standby-app"
  private val secret = Array.fill[Byte](32)(7)
  private val nextMachine = MachineAddress(FlyMachineId("next"), "http://127.0.0.1:1")

  private val fresh = CpuTimes(worked = 1.second, withheld = 0.seconds, cpus = 1)
  private val spent = CpuTimes(worked = 51.seconds, withheld = 54.seconds, cpus = 1)

  private val freshPath: Resource[IO, Path] =
    Resource
      .make(IO.blocking(JFiles.createTempDirectory("standby-database-")))(directory =>
        IO.blocking(fs2.io.file.Path.fromNioPath(directory))
          .flatMap(fs2.io.file.Files[IO].deleteRecursively(_))
      )
      .map(_.resolve("app.db"))

  // The machine that holds the lease, and how often it was asked for the app.
  private val holder: Resource[IO, (MachineAddress, IO[Int])] =
    Resource
      .make(IO.blocking {
        val asked = AtomicInteger(0)
        val server = HttpServer.create(InetSocketAddress(InetAddress.getLoopbackAddress, 0), 0)
        server.createContext(
          "/",
          exchange =>
            asked.incrementAndGet()
            exchange.sendResponseHeaders(HttpURLConnection.HTTP_ACCEPTED, -1)
            exchange.close()
        )
        server.start()
        server -> asked
      })((server, _) => IO.blocking(server.stop(0)))
      .map((server, asked) =>
        val url = s"http://127.0.0.1:${server.getAddress.getPort}"
        MachineAddress(FlyMachineId("old"), url) -> IO(asked.get)
      )

  private final class Waiting(
      val asked: IO[Int],
      val releaseLease: IO[Unit],
      val end: IO[Unit]
  )

  // Runs `check` beside a waiting machine that prepared until `timesAfter`.
  private def whileWaiting[A](timesAfter: CpuTimes)(check: Waiting => IO[A]): IO[A] =
    TestControl.executeEmbed(
      (freshPath, holder).tupled.use { case (path, (holderMachine, asked)) =>
        for
          (log, _) <- InMemoryS3Ops.fresh
          now <- IO.realTime
          acquired <- log
            .acquireLease(uuid, "old", now.toMillis, ttlMs = 3_600_000L, Some(holderMachine))
          lease = acquired match
            case Right(AcquireOutcome.Acquired(lease)) => lease
            case other => fail(s"unexpected outcome $other")
          times <- Ref.of[IO, CpuTimes](fresh)
          wait = DatabaseLock
            .hold(path, appName = None)
            .use(lock =>
              StandbyDatabase(
                appName = None,
                uuid,
                lock,
                log,
                prepareFile = times.set(timesAfter).as(None),
                replay = _.eventCount.map(
                  ReplayedLog(
                    CommittedState.start(None),
                    _,
                    ReplayedLog.Start.AtTables(EventId.logStart)
                  )
                ),
                leaseRequest = Some(LeaseRequest(None, nextMachine, secret)),
                CpuCredit(appName = None, times.get)
              ).prepareWhileLeaseHeld
            )
          result <- wait.background.use(outcome =>
            check(Waiting(asked, log.releaseLease(uuid, lease), outcome.flatMap(_.embedNever)))
          )
        yield result
      }
    )

  test("a machine whose preparation spent the CPU credit saves some before it asks"):
    whileWaiting(timesAfter = spent)(waiting =>
      (IO.sleep(95.seconds) *> waiting.asked, IO.sleep(2.seconds) *> waiting.asked).tupled
    ).assertEquals((0, 1))

  test("a machine with CPU credit left asks at once"):
    whileWaiting(timesAfter = fresh.copy(worked = 40.seconds))(waiting =>
      IO.sleep(1.second) *> waiting.asked
    ).assertEquals(1)

  test("a lease that becomes free ends the saving, and nobody is asked"):
    whileWaiting(timesAfter = spent)(waiting =>
      for
        _ <- IO.sleep(31.seconds)
        _ <- waiting.releaseLease
        _ <- waiting.end
        endedAt <- IO.monotonic
        asked <- waiting.asked
      yield (endedAt, asked)
    ).assertEquals((32.seconds, 0))
