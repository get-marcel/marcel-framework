package marcel.runtime

import marcel.core.AppCodeFailure

import cats.effect.IO

/** Runs `body` on the blocking pool as [[AppCodeFailure.contained]] does. */
private[marcel] def blockingAppCode[A](body: => A): IO[A] =
  IO.blocking(AppCodeFailure.contained(body))
