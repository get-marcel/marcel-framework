package marcel.boot

import java.util.concurrent.{LinkedBlockingQueue, ThreadPoolExecutor, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.{BlockContext, CanAwait}

// An idle thread must sleep: one that spins keeps the CPU from its waker.
private[boot] final class SingleCpuPool
    extends ThreadPoolExecutor(
      SingleCpuPool.MinThreads,
      Int.MaxValue,
      // Idle threads take turns, so under load a longer limit would never pass.
      0L,
      TimeUnit.SECONDS,
      LinkedBlockingQueue[Runnable]()
    ):
  import SingleCpuPool.{MinThreads, SpareThreads}

  setThreadFactory(new ComputeThread(_))

  private val threadsInBlocking = AtomicInteger()

  // Code under `blocking` can wait for a fiber that needs another thread.
  private def resize(): Unit = synchronized {
    val neededThreads = MinThreads.max(threadsInBlocking.get + SpareThreads)
    if neededThreads > getCorePoolSize then
      setCorePoolSize(neededThreads)
      // A task being queued right now would not start the thread by itself.
      prestartAllCoreThreads(): Unit
    else if neededThreads == MinThreads then setCorePoolSize(MinThreads)
  }

  private final class ComputeThread(task: Runnable) extends Thread(task) with BlockContext:
    setName(s"marcel-compute-${threadId()}")
    setDaemon(true)

    def blockOn[T](thunk: => T)(implicit permission: CanAwait): T =
      val blockedThreads = threadsInBlocking.incrementAndGet()
      try
        if blockedThreads + SpareThreads > MinThreads then resize()
        // A nested `blocking` waits on this same thread, so it counts once.
        BlockContext.withBlockContext(BlockContext.defaultBlockContext)(thunk)
      finally if threadsInBlocking.decrementAndGet() + SpareThreads == MinThreads then resize()

private[boot] object SingleCpuPool:
  // One of them can wait without `blocking` while the other runs fibers.
  private val SpareThreads = 2

  // The first `blocking` must not start a thread: every table read has one.
  private val MinThreads = SpareThreads + 1
