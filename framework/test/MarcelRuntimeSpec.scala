package marcel.test

import marcel.boot.MarcelRuntime
import marcel.runtime.QueryThreads
import marcel.server.MarcelServer

import cats.effect.unsafe.IORuntime
import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import com.comcast.ip4s.*
import org.http4s.{HttpApp, Response}

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.blocking
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class MarcelRuntimeSpec extends munit.FunSuite:
  private def withSingleCpu[A](use: IORuntime ?=> A): A = withCpus(1)(use)

  private def withCpus[A](cpuCount: Int)(use: IORuntime ?=> A): A =
    val runtime = MarcelRuntime.forCpus(cpuCount)
    try use(using runtime)
    finally runtime.shutdown()

  private def completes[A](program: IO[A])(using IORuntime): A =
    program.unsafeRunTimed(20.seconds).getOrElse(fail("the program did not end in 20 s"))

  private val computeThread: IO[String] = IO(Thread.currentThread.getName)

  private def liveComputeThreads(): Int =
    Thread.getAllStackTraces.keySet.asScala.count(_.getName.startsWith("marcel-compute-"))

  private def awaitComputeThreads(expected: Int): Unit =
    val deadline = 10.seconds.fromNow
    while liveComputeThreads() != expected do
      if deadline.isOverdue() then fail(s"never exactly $expected compute threads")
      Thread.sleep(10)

  test("a process with one CPU has a pool of its own, and others that of Cats Effect"):
    withSingleCpu:
      assert(completes(computeThread).startsWith("marcel-compute-"))
    val runtime = MarcelRuntime.forCpus(2)
    try assert(completes(computeThread)(using runtime).startsWith("io-compute-"))
    finally runtime.shutdown()

  test("with one CPU, fibers go on while many others wait for them under `blocking`"):
    withSingleCpu:
      val waiters = 20
      completes(
        Deferred[IO, Unit].flatMap: released =>
          val waiting = IO(blocking(released.get.unsafeRunSync()))
          (IO.sleep(200.millis) *> released.complete(())).background
            .surround(waiting.parReplicateA_(waiters))
      )

  test("with one CPU, a wait outside `blocking` beside one inside it leaves a thread to end both"):
    withSingleCpu:
      val released = CountDownLatch(1)
      val inside = IO(blocking(released.await()))
      val outside = IO(released.await())
      val release = IO.sleep(200.millis) *> IO(released.countDown())
      try completes((inside, outside, release).parTupled.void)
      finally released.countDown()

  test(
    "with one CPU, two threads more than those that wait are alive, and three later under load"
  ):
    withSingleCpu:
      val waiters = 20
      val released = CountDownLatch(1)
      val waiting = IO(blocking(released.await())).parReplicateA_(waiters).unsafeToFuture()
      try awaitComputeThreads(waiters + 2)
      finally released.countDown()
      completes(IO.fromFuture(IO.pure(waiting)))
      val reading = IO(blocking(Thread.sleep(1))) *> IO.sleep(5.millis)
      completes(
        reading.foreverM.parReplicateA_(4).background.surround(IO.blocking(awaitComputeThreads(3)))
      )

  List(1, 2).foreach: cpuCount =>
    test(s"blocking calls that compute do not hold another one back, with cpuCount=$cpuCount"):
      withCpus(cpuCount):
        val hasRun = AtomicBoolean()
        val deadline = 10.seconds.fromNow
        val computing = IO.blocking:
          while !hasRun.get && deadline.hasTimeLeft() do Thread.onSpinWait()
          hasRun.get
        // Enough to fill any pool that has one thread per CPU.
        val calls = Runtime.getRuntime.availableProcessors
        val other = IO.sleep(200.millis) *> QueryThreads.serve(IO.blocking(hasRun.set(true)))
        // Cats Effect's own compute threads would make the calls in place.
        assertEquals(
          completes(QueryThreads.serve(computing).parReplicateA(calls).both(other))._1,
          List.fill(calls)(true)
        )

  test("with one CPU, timers, blocking calls and fibers that yield all make progress"):
    withSingleCpu:
      val yielding = IO.cede.replicateA_(1_000)
      val sleeping = IO.sleep(5.millis) *> IO.blocking(Thread.sleep(5))
      completes((yielding, sleeping).parTupled.parReplicateA_(50))

  test("with one CPU, the HTTP server answers connections opened at once"):
    withSingleCpu:
      val server = MarcelServer
        .httpServer(ipv4"127.0.0.1", port"0")
        .withHttpApp(HttpApp.pure(Response[IO]().withEntity("answer")))
        // The client keeps its connections open.
        .withShutdownTimeout(Duration.Zero)
        .build
      val bodies = server.use: running =>
        val request = HttpRequest.newBuilder(URI(running.baseUri.renderString)).build()
        IO.blocking(
          HttpClient.newHttpClient().send(request, HttpResponse.BodyHandlers.ofString()).body
        ).parReplicateA(20)
      assertEquals(completes(bodies), List.fill(20)("answer"))
