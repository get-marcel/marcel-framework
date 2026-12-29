package marcel.runtime.store

import marcel.core.EventId
import marcel.runtime.db.{EntityTableRepo, EntityTables}

import cats.effect.{IO, Resource}

import java.nio.channels.FileChannel
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}
import java.sql.{Connection, DriverManager}
import scala.util.Using

private[marcel] final case class LogAnchor(seq: Long, eventId: EventId)

/** The event where a file's entity tables stand, and the code that computed them, if known. */
private[marcel] final case class TablesPosition(
    anchor: LogAnchor,
    stamp: Option[EntityTables.Stamp]
)

/** The event store's file as a whole, copied and replaced beside a store that may be open. */
private[marcel] object DatabaseFile:
  /** Why boot does not go on from a database file, the local one or a copy of it in S3. */
  enum Unusable:
    case Missing

    /** The tables stand at no event of the file's own log. */
    case WithoutPosition
    case NotInCanonicalLog(anchor: LogAnchor)
    case OtherFormat(version: Int)
    case Unreadable(error: Throwable)
    case S3Failed(error: Throwable)

    /** Whether the event store can still open the file. */
    def canBeOpened: Boolean = this match
      case OtherFormat(_) | Unreadable(_) => false
      case Missing | WithoutPosition | NotInCanonicalLog(_) | S3Failed(_) => true

  /** Where the entity tables of the closed store at `path` stand in its own log. */
  def anchorOf(path: Path): IO[Either[Unusable, LogAnchor]] =
    IO.blocking(Files.exists(path)).flatMap {
      case false => IO.pure(Left(Unusable.Missing))
      case true =>
        connect(path)
          .use(connection => IO.blocking(anchorIn(connection)))
          .handleError(error => Left(Unusable.Unreadable(error)))
    }

  /** Copies the store at `source`, whose writers go on, to the new file `target`. The copy ends
    * where the tables stand. Once the runtime is promoted, S3 confirmed all of that; before, the
    * tables also hold boot events that S3 lacks. None when the tables stand nowhere in the log.
    */
  def copy(source: Path, target: Path): IO[Option[TablesPosition]] =
    connect(source).use(vacuumInto(_, target)) *>
      connect(target).use(connection => IO.blocking(endAtTables(connection)))

  /** Puts the closed file `replacement` in the place of the store at `path`. */
  def replace(path: Path, replacement: Path): IO[Unit] = IO.blocking {
    Using.resource(FileChannel.open(replacement, StandardOpenOption.WRITE))(_.force(true))
    moveOver(path, replacement)
    syncDirectoryOf(path)
  }

  def delete(path: Path): IO[Unit] = IO.blocking(deleteFiles(path))

  /** A file beside `path` that exists only while in use, even if an earlier process left it. Makes
    * the directory of `path`.
    */
  def scratch(path: Path, suffix: String): Resource[IO, Path] =
    val file = path.resolveSibling(s"${path.getFileName}.$suffix")
    val directory = IO.blocking(Files.createDirectories(path.toAbsolutePath.getParent))
    Resource.make(directory *> delete(file).as(file))(_ => delete(file))

  def usableBytesBeside(path: Path): IO[Long] =
    IO.blocking(Files.getFileStore(path.toAbsolutePath.getParent).getUsableSpace)

  private[store] def deleteFiles(path: Path): Unit =
    filesOf(path).foreach(Files.deleteIfExists(_): Unit)

  /** Moves a checkpointed file over the closed store at `path`. A crash can undo the move until
    * [[syncDirectoryOf]].
    */
  private[store] def moveOver(path: Path, replacement: Path): Unit =
    filesOf(path).drop(1).foreach(Files.deleteIfExists(_): Unit)
    Files.move(
      replacement,
      path,
      StandardCopyOption.ATOMIC_MOVE,
      StandardCopyOption.REPLACE_EXISTING
    ): Unit

  private[store] def syncDirectoryOf(path: Path): Unit =
    Using.resource(FileChannel.open(path.toAbsolutePath.getParent, StandardOpenOption.READ))(
      _.force(true)
    )

  private def filesOf(path: Path): List[Path] =
    List("", "-wal", "-shm").map(suffix => path.resolveSibling(s"${path.getFileName}$suffix"))

  // A shutdown must not wait minutes for a large copy.
  private def vacuumInto(source: Connection, target: Path): IO[Unit] =
    Resource
      .fromAutoCloseable(IO.blocking(source.prepareStatement("VACUUM INTO ?")))
      .use { statement =>
        IO.blocking {
          statement.setString(1, target.toString)
          statement.execute(): Unit
        }.cancelable(IO.blocking(statement.cancel()))
      }

  private def endAtTables(copy: Connection): Option[TablesPosition] =
    val position = positionIn(copy)
    position.foreach { found =>
      Using.resource(copy.createStatement()) { statement =>
        statement.executeUpdate(s"DELETE FROM events WHERE seq > ${found.anchor.seq}"): Unit
      }
    }
    position

  private def anchorIn(connection: Connection): Either[Unusable, LogAnchor] =
    EventStore.formatOf(connection) match
      case EventStore.FormatVersion =>
        positionIn(connection).map(_.anchor).toRight(Unusable.WithoutPosition)
      case other => Left(Unusable.OtherFormat(other))

  private def positionIn(connection: Connection): Option[TablesPosition] =
    EntityTableRepo.storedPosition(connection).flatMap { stored =>
      EventStore
        .seqOf(connection, stored.cursor)
        .map(seq => TablesPosition(LogAnchor(seq, stored.cursor), stored.stamp))
    }

  private def connect(path: Path): Resource[IO, Connection] =
    Resource.fromAutoCloseable(IO.blocking {
      val connection = DriverManager.getConnection(s"jdbc:sqlite:$path")
      Using.resource(connection.createStatement())(_.execute("PRAGMA busy_timeout=5000"): Unit)
      connection
    })
