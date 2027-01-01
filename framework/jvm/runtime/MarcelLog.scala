package marcel.runtime

import cats.effect.IO

import java.lang.Runtime as JavaRuntime
import scala.concurrent.duration.*

/** Writes log lines to the process output, tagged with the app `name` when there is one.
  *
  * A line is written soon after the call, in call order, to the `System.out` of the call. A caller
  * waits only while 10,000 earlier lines still wait for the output.
  */
object MarcelLog:
  private val MaxFlush = 2.seconds

  private lazy val output =
    val started = LogOutput(capacity = 10_000)
    try JavaRuntime.getRuntime.addShutdownHook(Thread(() => started.flush(MaxFlush): Unit))
    catch case _: IllegalStateException => () // The JVM is already shutting down.
    started

  def line(name: Option[String], msg: String): IO[Unit] = untagged(tagged(name, msg))

  /** Synchronous variant for code that runs on the handler's thread, such as `EffectJournal`. */
  def lineSync(name: Option[String], msg: String): Unit = untaggedSync(tagged(name, msg))

  /** Writes `text` as it is, with no tag added. */
  private[marcel] def untagged(text: String): IO[Unit] = IO.defer {
    val terminal = System.out
    if output.tryAdd(terminal, text) then IO.unit else IO.blocking(output.add(terminal, text))
  }

  private[marcel] def untaggedSync(text: String): Unit = output.add(System.out, text)

  /** Waits for the lines logged so far, but at most 2 seconds: the output may be stuck. */
  private[marcel] val flush: IO[Unit] = IO.blocking(flushSync())

  private[marcel] def flushSync(): Unit = output.flush(MaxFlush): Unit

  private def tagged(name: Option[String], msg: String): String =
    val tag = name.fold("[marcel]")(n => s"[marcel:$n]")
    s"$tag $msg"

  /** A failure as the log shows it, with the start of its stack trace. */
  private[marcel] def describe(failure: Throwable): String =
    (failure.toString :: failure.getStackTrace.take(10).toList).mkString("\n  ")
