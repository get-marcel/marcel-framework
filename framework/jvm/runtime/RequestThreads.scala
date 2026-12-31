package marcel.runtime

import cats.effect.IO

import java.util.concurrent.Executors
import java.util.concurrent.atomic.AtomicLong
import scala.concurrent.ExecutionContext

/** Platform threads that may block, one for each request that is running code. A request moves to
  * them once, so that its handler and its log lines need no move of their own.
  *
  * They are not virtual threads: those take turns only when they wait, so a few handlers that
  * compute, or that read much from SQLite, would hold every other request back.
  */
private[marcel] object RequestThreads:
  private final class RequestThread(task: Runnable, number: Long)
      extends Thread(task, s"marcel-request-$number"):
    setDaemon(true)

  private val started = AtomicLong()

  // No limit: with one, slow outside calls would make other requests wait.
  // Never shut down: a request may leave fibers here, and idle threads end.
  private val threads = ExecutionContext.fromExecutor(
    Executors.newCachedThreadPool(RequestThread(_, started.getAndIncrement()))
  )

  def serve[A](request: IO[A]): IO[A] = request.evalOn(threads)

  /** Runs `body` on this thread if it belongs to a request, and like `IO.blocking` elsewhere. */
  def blocking[A](body: => A): IO[A] = IO.defer {
    Thread.currentThread match
      case _: RequestThread => IO.delay(body)
      case _ => IO.blocking(body)
  }
