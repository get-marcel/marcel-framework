package marcel.runtime.db

import cats.effect.{IO, Resource}

import java.sql.Connection
import java.util.concurrent.{ConcurrentLinkedQueue, Semaphore}
import scala.concurrent.blocking

/** Read connections to the file that holds the entity tables. A read blocks the calling thread. */
private[marcel] trait TableReads:
  def read[A](select: Connection => A): A

private[marcel] object TableReads:
  private val MaxConnections = 4

  /** Opens up to `MaxConnections` connections as they are needed. */
  def pooled(open: () => Connection): Resource[IO, TableReads] =
    Resource.make(IO(Pool(open)))(pool => IO.blocking(pool.close())).map(identity[TableReads])

  private final class Pool(open: () => Connection) extends TableReads:
    private val permits = Semaphore(MaxConnections)
    private val idle = ConcurrentLinkedQueue[Connection]()
    @volatile private var isClosed = false

    def read[A](select: Connection => A): A =
      if !permits.tryAcquire() then blocking(permits.acquire())
      try
        if isClosed then throw IllegalStateException("the runtime of these rows is closed")
        val connection = Option(idle.poll()).getOrElse(open())
        try select(connection)
        finally idle.add(connection): Unit
      finally permits.release()

    def close(): Unit =
      permits.acquire(MaxConnections)
      try
        isClosed = true
        Iterator.continually(idle.poll()).takeWhile(_ != null).foreach(_.close())
      finally permits.release(MaxConnections)

  /** Reads through the [[TableReads]] last given to it, and fails before the first. */
  final class Switched extends TableReads:
    private val permits = Semaphore(Int.MaxValue, true)
    @volatile private var current = Option.empty[TableReads]

    def read[A](select: Connection => A): A =
      if !permits.tryAcquire() then blocking(permits.acquire())
      try
        current
          .getOrElse(throw IllegalStateException("the event store is not open"))
          .read(select)
      finally permits.release()

    /** Holds every read back while `swap` runs. Reads fail afterwards if it raises. */
    def replaceWith(swap: IO[TableReads]): IO[Unit] =
      IO.blocking(permits.acquire(Int.MaxValue))
        .bracket(_ =>
          IO(this.current = None) *> swap.flatMap(next => IO(this.current = Some(next)))
        )(_ => IO(permits.release(Int.MaxValue)))
