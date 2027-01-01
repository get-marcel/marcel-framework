package marcel.boot

import marcel.runtime.MarcelLog

import cats.effect.unsafe.{IORuntime, IORuntimeBuilder, Scheduler}

import java.util.concurrent.ScheduledThreadPoolExecutor
import scala.concurrent.ExecutionContext

/** Compute uses Cats Effect's default pool, or one whose idle threads sleep in a process with one
  * CPU. In both, `IO.blocking` runs on platform threads.
  */
object MarcelRuntime:
  lazy val global: IORuntime = forCpus(Runtime.getRuntime.availableProcessors)

  private[marcel] def forCpus(cpuCount: Int): IORuntime =
    if cpuCount > 1 then flushingLog(IORuntimeBuilder()).build()
    else forSingleCpu()

  private def forSingleCpu(): IORuntime =
    val compute = SingleCpuPool()
    val timers = ScheduledThreadPoolExecutor(
      1,
      Thread.ofPlatform().daemon().name("marcel-timers").factory()
    )
    // The default scheduler holds a cancelled timer until its time comes.
    timers.setRemoveOnCancelPolicy(true)
    flushingLog(
      IORuntimeBuilder()
        .setCompute(ExecutionContext.fromExecutor(compute), () => compute.shutdown())
        .setScheduler(Scheduler.fromScheduledExecutor(timers), () => timers.shutdown())
    ).build()

  // On a fatal error Cats Effect halts the JVM, which skips its shutdown hooks.
  private def flushingLog(builder: IORuntimeBuilder): IORuntimeBuilder =
    builder.addShutdownHook(() =>
      try MarcelLog.flushSync()
      // An error here would keep Cats Effect from halting the JVM.
      catch case _: Throwable => ()
    )
