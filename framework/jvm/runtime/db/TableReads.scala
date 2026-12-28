package marcel.runtime.db

import cats.effect.{IO, Resource}

import java.sql.Connection
import java.util.concurrent.{ConcurrentLinkedQueue, Semaphore}
import scala.concurrent.blocking
import scala.util.control.NonFatal

/** Read connections to the file with the entity tables. A read blocks its thread, and raises an
  * [[UnreadableTable]] when `select` fails.
  */
private[marcel] trait TableReads:
  def read[A](select: Connection => A): A

private[marcel] final class UnreadableTable(cause: Throwable)
    extends RuntimeException(s"an entity table cannot be read: ${cause.getMessage}", cause)

private[marcel] object TableReads:
  private val MaxConnections = 4

  def pooled(open: () => Connection): Resource[IO, TableReads] =
    Resource.make(IO(Pool(open)))(pool => IO.blocking(pool.close())).map(identity[TableReads])

  private final class Pool(open: () => Connection) extends TableReads:
    private val permits = Semaphore(MaxConnections)
    private val idle = ConcurrentLinkedQueue[Connection]()

    // A state may outlive its runtime. Written while holding every permit.
    @volatile private var isClosed = false

    def read[A](select: Connection => A): A = holdingPermit(permits) {
      if isClosed then throw IllegalStateException("the runtime of these rows is closed")
      val connection = Option(idle.poll()).getOrElse(open())
      try select(connection)
      catch case NonFatal(error) => throw UnreadableTable(error)
      finally idle.add(connection): Unit
    }

    def close(): Unit =
      permits.acquire(MaxConnections)
      try
        isClosed = true
        Iterator.continually(idle.poll()).takeWhile(_ != null).foreach(_.close())
      finally permits.release(MaxConnections)

  /** Reads through the [[TableReads]] that the last change left, and fails before the first. */
  final class SwitchableReads extends TableReads:
    private val permits = Semaphore(Int.MaxValue, true)

    // Reads run outside IO. Written while holding every permit.
    @volatile private var current: Either[Throwable, TableReads] =
      Left(IllegalStateException("the event store is not open"))

    def read[A](select: Connection => A): A = holdingPermit(permits) {
      current
        .fold(cause => throw IllegalStateException("no file to read rows from", cause), identity)
        .read(select)
    }

    /** Runs `change` with every read held back. However it ends, they go on through `opened`. */
    def during[A](change: IO[A])(opened: IO[TableReads]): IO[A] =
      IO.blocking(permits.acquire(Int.MaxValue))
        .bracket(_ => change.guarantee(opened.attempt.flatMap(next => IO(this.current = next))))(
          _ => IO(permits.release(Int.MaxValue))
        )

  private def holdingPermit[A](permits: Semaphore)(read: => A): A = blocking {
    permits.acquire()
    try read
    finally permits.release()
  }
