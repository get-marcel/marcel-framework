package marcel.runtime

import marcel.core.AppCodeFailure

import cats.effect.IO

/** Runs app code on the blocking pool; an error of the app fails this `IO`, never the process. */
private[marcel] def blockingAppCode[A](body: => A): IO[A] =
  IO.blocking(AppCodeFailure.contained(body))
