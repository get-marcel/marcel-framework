package marcel.test

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import io.circe.Json
import marcel.core.*
import marcel.runtime.store.{DatabaseFile, DatabaseLock, EventStore}
import munit.CatsEffectSuite

import java.io.{BufferedReader, InputStreamReader}
import java.nio.file.{Files as JFiles, Path}
import java.time.Instant
import java.util.concurrent.TimeoutException
import scala.concurrent.duration.*

class DatabaseLockSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val dbPath = ResourceFunFixture(
    fs2.io.file.Files[IO].tempDirectory.map(_.toNioPath.resolve("data").resolve("app.db"))
  )

  private def hold(path: Path): Resource[IO, DatabaseLock] = DatabaseLock.hold(path, appName = None)

  dbPath.test("the next holder waits until the one before it releases the lock"): path =>
    for
      steps <- IO.ref(List.empty[String])
      _ <- hold(path).use { lock =>
        for
          next <- hold(path).surround(steps.update(_ :+ "next")).start
          _ <- IO.sleep(500.millis)
          _ <- steps.update(_ :+ "released")
          _ <- lock.release *> lock.release
          _ <- next.joinWithNever
        yield ()
      }
      order <- steps.get
    yield assertEquals(order, List("released", "next"))

  private val stored: Event = Event.EntityCreated(
    EventEnvelope(id = EventId("a"), t = Instant.EPOCH, txn = TxnId("txn"), causation = None),
    EntityName("user"),
    Ref("a"),
    Map("name" -> Json.fromString("a")),
    Version(1)
  )

  private final case class HolderProcess(nextLine: IO[String], kill: IO[Unit])

  private def holderProcess(path: Path): Resource[IO, HolderProcess] =
    val start = IO.blocking {
      val process = ProcessBuilder(
        Path.of(System.getProperty("java.home"), "bin", "java").toString,
        "-cp",
        sys.env.getOrElse(
          "MARCEL_TEST_CLASSPATH",
          fail("MARCEL_TEST_CLASSPATH unset: run via sbt")
        ),
        "marcel.test.DatabaseHolder",
        path.toString
      ).redirectError(ProcessBuilder.Redirect.INHERIT).start()
      process -> BufferedReader(InputStreamReader(process.getInputStream))
    }
    def kill(process: Process): IO[Unit] =
      IO.blocking(process.destroyForcibly().waitFor()).void
    Resource
      .make(start)((process, _) => kill(process))
      .map((process, output) => HolderProcess(IO.interruptible(output.readLine()), kill(process)))

  dbPath.test("another process has the lock and the store until it is killed"): path =>
    EventStore.appendTo(path)(List(stored)) *> holderProcess(path).use { holder =>
      for
        ready <- holder.nextLine
        openWhileAlive <- DatabaseFile.isOpen(path)
        lockedWhileAlive <- hold(path).use_.timeout(1.second).attempt
        _ <- holder.kill
        _ <- hold(path).use_
        openAfterwards <- DatabaseFile.isOpen(path)
        events <- EventStore.readAll(path)
      yield
        assertEquals(ready, DatabaseHolder.Ready)
        assert(openWhileAlive)
        assert(lockedWhileAlive.left.exists(_.isInstanceOf[TimeoutException]), lockedWhileAlive)
        assert(!openAfterwards)
        assertEquals(events, List(stored))
    }

  dbPath.test("a holder that gives up in the same process leaves the lock in place"): path =>
    hold(path).use { lock =>
      for
        givenUp <- hold(path).use_.timeout(500.millis).attempt
        lines <- holderProcess(path).use(other =>
          (other.nextLine <* lock.release, other.nextLine).tupled
        )
      yield
        assert(givenUp.left.exists(_.isInstanceOf[TimeoutException]), givenUp)
        assertEquals(
          lines,
          (
            "[marcel] boot: another process of this machine is preparing or opening the database; " +
              "waiting for it",
            DatabaseHolder.Ready
          )
        )
    }

  dbPath.test("a store of this process is open until it closes"): path =>
    for
      whileOpen <- EventStore.open(path).surround(DatabaseFile.isOpen(path))
      afterwards <- DatabaseFile.isOpen(path)
    yield
      assert(whileOpen)
      assert(!afterwards)

  dbPath.test("a missing file and one that is not a database are not open"): path =>
    for
      missing <- DatabaseFile.isOpen(path)
      wasCreated <- IO.blocking(JFiles.exists(path))
      _ <- IO.blocking {
        JFiles.createDirectories(path.getParent)
        JFiles.write(path, Array.fill[Byte](8_192)(7))
      }
      notADatabase <- DatabaseFile.isOpen(path)
    yield
      assert(!missing)
      assert(!wasCreated)
      assert(!notADatabase)
