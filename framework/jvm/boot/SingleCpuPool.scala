package marcel.boot

import java.util.concurrent.{LinkedBlockingQueue, ThreadPoolExecutor, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.{BlockContext, CanAwait}

/** Compute threads for a process with one CPU. A thread of Cats Effect's own pool that is woken
  * there can spin until its time slice ends, while the thread it waits for needs that CPU.
  *
  * Code under `scala.concurrent.blocking` can wait for a fiber that needs a thread, so the pool
  * always keeps one thread more than those that wait there.
  */
private[boot] final class SingleCpuPool
    extends ThreadPoolExecutor(
      SingleCpuPool.Threads,
      Int.MaxValue,
      1L,
      TimeUnit.SECONDS,
      LinkedBlockingQueue[Runnable]()
    ):
  setThreadFactory(new ComputeThread(_))

  private val waiting = AtomicInteger()

  private def changeWaiting(difference: Int): Unit =
    val after = waiting.addAndGet(difference)
    if after.max(after - difference) >= SingleCpuPool.Threads then resize()

  private def resize(): Unit =
    synchronized(setCorePoolSize(SingleCpuPool.Threads.max(waiting.get + 1)))

  private final class ComputeThread(task: Runnable) extends Thread(task) with BlockContext:
    setName(s"marcel-compute-${threadId()}")
    setDaemon(true)

    def blockOn[T](thunk: => T)(implicit permission: CanAwait): T =
      changeWaiting(1)
      // A nested `blocking` waits on this same thread, so it counts once.
      try BlockContext.withBlockContext(BlockContext.defaultBlockContext)(thunk)
      finally changeWaiting(-1)

private[boot] object SingleCpuPool:
  // One more than the CPUs, for work that waits without `blocking`.
  private val Threads = 2
