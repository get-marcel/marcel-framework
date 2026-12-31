package marcel.boot

import cats.effect.unsafe.{IORuntime, IORuntimeBuilder, Scheduler}

import java.util.concurrent.{Executors, ScheduledThreadPoolExecutor}
import scala.concurrent.ExecutionContext

/** Compute uses Cats Effect's default pool, or one whose idle threads sleep in a process with one
  * CPU. In both, `IO.blocking` runs on platform threads.
  */
object MarcelRuntime:
  lazy val global: IORuntime = forCpus(Runtime.getRuntime.availableProcessors)

  private[marcel] def forCpus(cpuCount: Int): IORuntime =
    if cpuCount > 1 then
      val blockingExecutor = Executors.newThreadPerTaskExecutor(
        Thread.ofVirtual().name("marcel-blocking-", 0L).factory()
      )
      IORuntimeBuilder()
        .setBlocking(
          ExecutionContext.fromExecutor(blockingExecutor),
          () => blockingExecutor.shutdown()
        )
        .build()
    else forSingleCpu()

  private def forSingleCpu(): IORuntime =
    val compute = SingleCpuPool()
    val timers = ScheduledThreadPoolExecutor(
      1,
      Thread.ofPlatform().daemon().name("marcel-timers").factory()
    )
    // The default scheduler holds a cancelled timer until its time comes.
    timers.setRemoveOnCancelPolicy(true)
    // No `setBlocking`: a virtual thread that computes holds the one carrier.
    IORuntimeBuilder()
      .setCompute(ExecutionContext.fromExecutor(compute), () => compute.shutdown())
      .setScheduler(Scheduler.fromScheduledExecutor(timers), () => timers.shutdown())
      .build()
