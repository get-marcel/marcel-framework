package marcel.test

import marcel.core.AppCodeFailure
import marcel.runtime.{RequestThreads, blockingAppCode}
import marcel.server.MarcelServer

import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import com.comcast.ip4s.{host, port}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.implicits.*
import org.http4s.websocket.WebSocketFrame

import java.util.concurrent.{CountDownLatch, TimeUnit}
import scala.concurrent.duration.*

class RequestThreadsSpec extends CatsEffectSuite:
  private val threadName: IO[String] = IO(Thread.currentThread.getName)
  private val blockingThreadName: IO[String] =
    RequestThreads.blocking(Thread.currentThread.getName)

  private def isRequestThread(name: String): Boolean = name.startsWith("marcel-request-")

  private def await(latch: CountDownLatch): Boolean = latch.await(20, TimeUnit.SECONDS)

  test("code that may block stays on the thread of its request"):
    RequestThreads
      .serve((threadName, blockingThreadName, blockingAppCode(Thread.currentThread.getName)).tupled)
      .map { (request, blocking, appCode) =>
        assert(isRequestThread(request), request)
        assertEquals((blocking, appCode), (request, request))
      }

  test("outside a request, code that may block leaves the compute threads"):
    // One more blocked call than the compute pool has threads.
    val calls = Runtime.getRuntime.availableProcessors + 1
    val released = CountDownLatch(1)
    val blocked = RequestThreads.blocking {
      val wasReleased = await(released)
      (wasReleased, Thread.currentThread.getName)
    }
    (blocked.parReplicateA(calls), IO.sleep(100.millis) *> IO(released.countDown())).parTupled
      .map { (ends, _) =>
        assert(ends.forall(_._1), "the blocked calls held the compute threads")
        assert(!ends.exists((_, name) => isRequestThread(name)))
      }

  test("a request goes back to where it came from"):
    (RequestThreads.serve(IO.unit) *> threadName).map(name => assert(!isRequestThread(name), name))

  test("requests that wait or compute hold no other request back"):
    val others = 100
    val hasStarted = CountDownLatch(others)
    val released = CountDownLatch(1)
    val waiting = RequestThreads.serve(blockingAppCode {
      hasStarted.countDown()
      await(released)
    })
    val computing = RequestThreads.serve(blockingAppCode {
      while released.getCount > 0 do Thread.onSpinWait()
    })
    val computingCount = Runtime.getRuntime.availableProcessors
    val quick = RequestThreads.serve(blockingAppCode(1 + 1))
    (waiting.parReplicateA(others), computing.parReplicateA_(computingCount)).parTupled.background
      .use { ends =>
        (IO.blocking(assert(await(hasStarted))) *> quick.replicateA(20).timeout(20.seconds))
          .guarantee(IO(released.countDown()))
          .map(answers => assertEquals(answers, List.fill(20)(2))) *>
          ends.flatMap(_.embedNever).map((waits, _) => assert(waits.forall(identity)))
      }

  test("a throw and an endless recursion fail only their request"):
    def endless(depth: Int): Int = 1 + endless(depth + 1)
    for
      thrown <- RequestThreads.serve(blockingAppCode[Int](sys.error("broken"))).attempt
      overflow <- RequestThreads.serve(blockingAppCode(endless(0))).attempt
      next <- RequestThreads.serve(blockingAppCode(1))
    yield
      assertEquals(thrown.left.map(_.getMessage), Left("broken"))
      assert(overflow.left.exists(_.isInstanceOf[AppCodeFailure]))
      assertEquals(next, 1)

  test("cancelling a request waits for the code that runs, and runs nothing after it"):
    val hasStarted = CountDownLatch(1)
    val released = CountDownLatch(1)
    for
      hasEnded <- IO.ref(false)
      hasRunNext <- IO.ref(false)
      isCancelled <- Deferred[IO, Unit]
      body = blockingAppCode {
        hasStarted.countDown()
        await(released)
      }
      request <- RequestThreads
        .serve(
          (body <* hasEnded.set(true)).uncancelable *> hasRunNext.set(true)
        )
        .start
      _ <- IO.blocking(assert(await(hasStarted)))
      cancelling <- (request.cancel *> isCancelled.complete(())).start
      _ <- IO.sleep(100.millis)
      wasCancelledEarly <- isCancelled.tryGet
      _ <- IO(released.countDown())
      _ <- cancelling.join.timeout(20.seconds)
      ended <- hasEnded.get
      ranNext <- hasRunNext.get
    yield
      assertEquals(wasCancelledEarly, None)
      assert(ended)
      assert(!ranNext)

  test("cancelling a request that waits for an event ends it at once"):
    for
      isWaiting <- Deferred[IO, Unit]
      request <- RequestThreads.serve(isWaiting.complete(()) *> IO.never[Unit]).start
      _ <- isWaiting.get
      _ <- request.cancel.timeout(20.seconds)
    yield ()

  test("the server runs a request on them, except one that waits for the writer"):
    val app = MarcelServer.onRequestThreads(HttpApp(_ => threadName.flatMap(Ok(_))))
    List(
      uri"/" -> true,
      uri"/__marcel/queries/Search" -> true,
      uri"/__marcel/commands/Create" -> false,
      uri"/webhooks/payments" -> false
    ).traverse_ { (uri, isServed) =>
      app
        .run(Request(Method.POST, uri))
        .flatMap(_.as[String])
        .map(name => assertEquals(isRequestThread(name), isServed, uri.renderString))
    }

  test("the server runs an upgrade on them, and the messages of its WebSocket elsewhere"):
    val names = blockingThreadName.map(name => if isRequestThread(name) then "request" else "other")
    MarcelServer
      .httpServer(host"127.0.0.1", port"0")
      .withHttpWebSocketApp { sockets =>
        val routes = HttpRoutes.of[IO] { case GET -> Root / "socket" =>
          names.flatMap { opening =>
            sockets.build(
              _.evalMap(_ => names.map(message => WebSocketFrame.Text(s"$opening $message")))
            )
          }
        }
        MarcelServer.onRequestThreads(routes.orNotFound)
      }
      .withShutdownTimeout(Duration.Zero)
      .build
      .flatMap(server =>
        SyncTestSocket.open(
          java.net.URI(s"ws://127.0.0.1:${server.address.getPort}/socket"),
          "no-session"
        )
      )
      .use(socket =>
        (socket.send("first") *> socket.next, socket.send("second") *> socket.next).tupled
      )
      .assertEquals(("request other", "request other"))
