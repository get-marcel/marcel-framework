package marcel.test

import marcel.boot.MarcelRuntime

import cats.effect.unsafe.IORuntime
import cats.effect.{Deferred, IO}
import cats.syntax.all.*

import scala.concurrent.blocking
import scala.concurrent.duration.*

class MarcelRuntimeSpec extends munit.FunSuite:
  private def withSingleCpu[A](use: IORuntime ?=> A): A =
    val runtime = MarcelRuntime.forCpus(1)
    try use(using runtime)
    finally runtime.shutdown()

  private def completes[A](program: IO[A])(using IORuntime): A =
    program.unsafeRunTimed(20.seconds).getOrElse(fail("the program did not end in 20 s"))

  private val computeThread: IO[String] = IO(Thread.currentThread.getName)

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

  test("with one CPU, timers, blocking calls and fibers that yield all make progress"):
    withSingleCpu:
      val yielding = IO.cede.replicateA_(1_000)
      val sleeping = IO.sleep(5.millis) *> IO.blocking(Thread.sleep(5))
      completes((yielding, sleeping).parTupled.parReplicateA_(50))

  test("with one CPU, the threads that stood in for waiting ones end"):
    withSingleCpu:
      completes(IO(blocking(())).parReplicateA_(1_000))
      val threads = computeThread.parReplicateA(100).map(_.toSet)
      completes((IO.sleep(1.second) *> threads).iterateUntil(_.sizeIs <= 2))
