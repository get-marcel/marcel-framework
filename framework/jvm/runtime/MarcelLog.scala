package marcel.runtime

import cats.effect.IO

/** Writes log lines to the process output, tagged with the app `name` when there is one. */
object MarcelLog:
  def line(name: Option[String], msg: String): IO[Unit] =
    QueryThreads.blocking(lineSync(name, msg))

  /** Synchronous variant for code that runs on the handler's thread, such as `EffectJournal`. */
  def lineSync(name: Option[String], msg: String): Unit =
    val tag = name.fold("[marcel]")(n => s"[marcel:$n]")
    System.out.println(s"$tag $msg")

  /** A failure as the log shows it, with the start of its stack trace. */
  private[marcel] def describe(failure: Throwable): String =
    (failure.toString :: failure.getStackTrace.take(10).toList).mkString("\n  ")
