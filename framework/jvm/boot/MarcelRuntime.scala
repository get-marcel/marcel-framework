package marcel.boot

import cats.effect.unsafe.{IORuntime, IORuntimeBuilder}

import java.util.concurrent.Executors
import scala.concurrent.ExecutionContext

/** Blocking uses virtual threads; compute uses Cats Effect's default pool. */
object MarcelRuntime:
  lazy val global: IORuntime =
    val blockingExecutor = Executors.newThreadPerTaskExecutor(
      Thread.ofVirtual().name("marcel-blocking-", 0L).factory()
    )
    IORuntimeBuilder()
      .setBlocking(
        ExecutionContext.fromExecutor(blockingExecutor),
        () => blockingExecutor.shutdown()
      )
      .build()
