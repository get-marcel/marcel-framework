package marcel.test

import marcel.boot.MarcelRuntime
import marcel.runtime.MarcelLog
import marcel.server.AppRunner

import cats.effect.unsafe.IORuntime
import cats.effect.{Deferred, ExitCode, IO, IOApp, Resource}
import cats.syntax.all.*

import java.io.PrintStream

object LoggingProcess extends IOApp:
  enum Ending:
    case Return, FatalError, FailedFlush, FatalOutput, Termination

  val Ready = "ready"
  val Lines: List[String] = (1 to 3_000).map(number => s"line $number").toList

  override protected def runtime: IORuntime = MarcelRuntime.global

  private val log: IO[Unit] = Lines.traverse_(MarcelLog.untagged)

  private val failOutput: IO[Unit] = IO {
    System.setOut(
      new PrintStream(System.out):
        override def print(text: String): Unit = throw OutOfMemoryError("a full heap")
    )
  }

  // With one CPU, only the flush of the log waits on the thread that failed.
  private val failDuringFlush: IO[Unit] = IO.blocking {
    val failing = Thread.currentThread
    Thread { () =>
      while failing.getState != Thread.State.TIMED_WAITING do Thread.onSpinWait()
      failing.interrupt()
    }.start()
    throw OutOfMemoryError("a full heap")
  }

  private val serveUntilTerminated: IO[Unit] =
    Deferred[IO, Throwable].flatMap(
      AppRunner.useUntilFatal(Resource.make(IO.println(Ready))(_ => log), _)
    )

  def run(args: List[String]): IO[ExitCode] =
    (Ending.valueOf(args.head) match
      case Ending.Return => log
      case Ending.FatalError => log *> IO.blocking(throw OutOfMemoryError("a full heap"))
      case Ending.FailedFlush => failDuringFlush
      case Ending.FatalOutput => failOutput *> log *> IO.never
      case Ending.Termination => serveUntilTerminated
    ).as(ExitCode.Success)
