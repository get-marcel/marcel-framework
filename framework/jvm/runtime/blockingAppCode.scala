package marcel.runtime

import marcel.core.AppCodeFailure

import cats.effect.IO

private[marcel] def blockingAppCode[A](body: => A): IO[A] =
  HandlerThreads.run(AppCodeFailure.contained(body))
