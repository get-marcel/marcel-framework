package marcel.runtime

import cats.effect.IO

/** Single sink for runtime/server log lines. Plain `IO.println`, so the lines reach the process
  * output. The `name` is the app name; when present lines are tagged `[marcel:<name>]`, otherwise
  * just `[marcel]`.
  */
object MarcelLog:
  def line(name: Option[String], msg: String): IO[Unit] =
    val tag = name.fold("[marcel]")(n => s"[marcel:$n]")
    IO.println(s"$tag $msg")

  /** Synchronous variant for sinks that run inside `IO.blocking` on the handler thread (e.g. the
    * per-call `effect.call` lines emitted by `EffectJournal`), so they interleave correctly with
    * the handler's own output.
    */
  def lineSync(name: Option[String], msg: String): Unit =
    val tag = name.fold("[marcel]")(n => s"[marcel:$n]")
    println(s"$tag $msg")
