package marcel.runtime

import cats.effect.IO

/** Writes log lines to the process output, tagged with the app `name` when there is one. */
object MarcelLog:
  def line(name: Option[String], msg: String): IO[Unit] =
    val tag = name.fold("[marcel]")(n => s"[marcel:$n]")
    RequestThreads.blocking(System.out.println(s"$tag $msg"))

  /** Synchronous variant for sinks that run inside `IO.blocking` on the handler thread (e.g. the
    * per-call `effect.call` lines emitted by `EffectJournal`), so they interleave correctly with
    * the handler's own output.
    */
  def lineSync(name: Option[String], msg: String): Unit =
    val tag = name.fold("[marcel]")(n => s"[marcel:$n]")
    println(s"$tag $msg")
