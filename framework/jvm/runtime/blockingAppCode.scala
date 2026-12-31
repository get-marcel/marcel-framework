package marcel.runtime

import marcel.core.AppCodeFailure

import cats.effect.IO

private[marcel] def blockingAppCode[A](body: => A): IO[A] =
  RequestThreads.blocking(AppCodeFailure.contained(body))
