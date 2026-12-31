package marcel.boot

import cats.effect.unsafe.{IORuntime, IORuntimeBuilder}

import java.util.concurrent.Executors
import scala.concurrent.ExecutionContext

/** Blocking uses virtual threads. Compute uses Cats Effect's default pool, or a [[SingleCpuPool]]
  * in a process with one CPU.
  */
object MarcelRuntime:
  lazy val global: IORuntime = forCpus(Runtime.getRuntime.availableProcessors)

  private[marcel] def forCpus(cpuCount: Int): IORuntime =
    val blockingExecutor = Executors.newThreadPerTaskExecutor(
      Thread.ofVirtual().name("marcel-blocking-", 0L).factory()
    )
    val builder = IORuntimeBuilder().setBlocking(
      ExecutionContext.fromExecutor(blockingExecutor),
      () => blockingExecutor.shutdown()
    )
    if cpuCount > 1 then builder.build()
    else
      val pool = SingleCpuPool()
      builder.setCompute(ExecutionContext.fromExecutor(pool), () => pool.shutdown()).build()
