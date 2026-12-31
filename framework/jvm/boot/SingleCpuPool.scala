package marcel.boot

import java.util.concurrent.{LinkedBlockingQueue, ThreadPoolExecutor, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.{BlockContext, CanAwait}

// Cats Effect's own pool spins on one CPU; an idle thread sleeps here.
private[boot] final class SingleCpuPool
    extends ThreadPoolExecutor(
      SingleCpuPool.MinThreads,
      Int.MaxValue,
      // Idle threads take turns, so under load a longer limit would never pass.
      0L,
      TimeUnit.SECONDS,
      LinkedBlockingQueue[Runnable]()
    ):
  import SingleCpuPool.MinThreads

  setThreadFactory(new ComputeThread(_))

  private val threadsInBlocking = AtomicInteger()

  // Code under `blocking` can wait for a fiber that needs one more thread.
  private def resize(): Unit = synchronized {
    val needed = MinThreads.max(threadsInBlocking.get + 1)
    if needed > getCorePoolSize then
      setCorePoolSize(needed)
      // A task being queued right now would not start the thread by itself.
      prestartAllCoreThreads(): Unit
    else if needed == MinThreads then setCorePoolSize(MinThreads)
  }

  private final class ComputeThread(task: Runnable) extends Thread(task) with BlockContext:
    setName(s"marcel-compute-${threadId()}")
    setDaemon(true)

    def blockOn[T](thunk: => T)(implicit permission: CanAwait): T =
      val threads = threadsInBlocking.incrementAndGet()
      try
        if threads >= MinThreads then resize()
        // A nested `blocking` waits on this same thread, so it counts once.
        BlockContext.withBlockContext(BlockContext.defaultBlockContext)(thunk)
      finally if threadsInBlocking.decrementAndGet() == MinThreads - 1 then resize()

private[boot] object SingleCpuPool:
  // One more than the CPUs, for work that waits without `blocking`.
  val MinThreads = 2
