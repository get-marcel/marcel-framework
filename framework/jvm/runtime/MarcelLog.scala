package marcel.runtime

import cats.effect.IO

import java.lang.Runtime as JavaRuntime
import scala.concurrent.duration.*

/** Writes log lines to the process output, tagged with the app `name` when there is one.
  *
  * A line is written soon after the call, in call order, to the `System.out` of the call. A caller
  * waits only when the output is far behind.
  */
object MarcelLog:
  private val MaxFlush = 2.seconds

  private lazy val output =
    val started = LogOutput(capacity = 10_000)
    JavaRuntime.getRuntime.addShutdownHook(Thread(() => started.flush(MaxFlush): Unit))
    started

  def line(name: Option[String], msg: String): IO[Unit] = untagged(tagged(name, msg))

  /** Synchronous variant for code that runs on the handler's thread, such as `EffectJournal`. */
  def lineSync(name: Option[String], msg: String): Unit =
    output.add(System.out, tagged(name, msg))

  /** A line that carries its own tag. */
  private[marcel] def untagged(text: String): IO[Unit] = IO.defer {
    val terminal = System.out
    if output.tryAdd(terminal, text) then IO.unit else IO.blocking(output.add(terminal, text))
  }

  /** Waits for the lines logged so far, but not for long: the output may be stuck. */
  private[marcel] val flush: IO[Unit] = IO.blocking(output.flush(MaxFlush)).void

  private def tagged(name: Option[String], msg: String): String =
    val tag = name.fold("[marcel]")(n => s"[marcel:$n]")
    s"$tag $msg"

  /** A failure as the log shows it, with the start of its stack trace. */
  private[marcel] def describe(failure: Throwable): String =
    (failure.toString :: failure.getStackTrace.take(10).toList).mkString("\n  ")
