package marcel.runtime

import cats.effect.IO

import java.util.concurrent.Executors
import java.util.concurrent.atomic.AtomicLong
import scala.concurrent.ExecutionContext

/** Platform threads: a few virtual ones that compute would hold back the rest. */
private[marcel] object QueryThreads:
  // Daemon, because the pool is never shut down.
  private final class QueryThread(task: Runnable, number: Long)
      extends Thread(task, s"marcel-query-$number"):
    setDaemon(true)

  private val started = AtomicLong()

  // No limit: with one, slow outside calls would make other queries wait.
  private val threads = ExecutionContext.fromExecutor(
    Executors.newCachedThreadPool(QueryThread(_, started.getAndIncrement()))
  )

  def serve[A](query: IO[A]): IO[A] = query.evalOn(threads)

  def blocking[A](body: => A): IO[A] = IO.defer {
    Thread.currentThread match
      case _: QueryThread => IO.delay(body)
      case _ => IO.blocking(body)
  }
