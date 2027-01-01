package marcel.runtime.store

import marcel.core.EventId
import marcel.runtime.db.{EntityTableRepo, EventBlockRepo, TablesStamp}

import cats.effect.{IO, Resource}

import org.sqlite.{ProgressHandler, SQLiteConfig, SQLiteErrorCode, SQLiteException, SQLiteOpenMode}

import java.nio.channels.FileChannel
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}
import java.sql.{Connection, DriverManager}
import scala.util.Using

private[marcel] final case class LogAnchor(seq: Long, eventId: EventId)

/** The event where a file's entity tables stand, and the code that computed them, if known. */
private[marcel] final case class TablesPosition(
    anchor: LogAnchor,
    stamp: Option[TablesStamp]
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

  /** Whether any process of this machine has the store at `path` open. False when no store is
    * there: the file is missing, damaged or something else. Hold its [[DatabaseLock]] to ask, or
    * another process can open it right after the answer. Asking keeps others out for a moment.
    */
  def isOpen(path: Path): IO[Boolean] =
    IO.blocking(Files.exists(path)).ifM(isExclusiveUseRefused(path), IO.pure(false))

  private def isExclusiveUseRefused(path: Path): IO[Boolean] =
    val config = SQLiteConfig()
    config.setBusyTimeout(0)
    // In WAL mode, this lock is refused while any other connection exists.
    config.setLockingMode(SQLiteConfig.LockingMode.EXCLUSIVE)
    Resource
      .fromAutoCloseable(IO.blocking(config.createConnection(s"jdbc:sqlite:$path")))
      .use(connection =>
        IO.blocking(Using.resource(connection.createStatement()) { statement =>
          statement.execute("BEGIN EXCLUSIVE"): Unit
          statement.execute("ROLLBACK"): Unit
        })
      )
      .as(false)
      .recover {
        case error: SQLiteException if primaryCode(error) == SQLiteErrorCode.SQLITE_BUSY.code =>
          true
        case error: SQLiteException if NotAStore.contains(primaryCode(error)) => false
      }

  private val NotAStore =
    Set(SQLiteErrorCode.SQLITE_NOTADB.code, SQLiteErrorCode.SQLITE_CORRUPT.code)

  // The low byte of an extended result code is its primary code.
  private def primaryCode(error: SQLiteException): Int = error.getResultCode.code & 0xff

  /** Copies the store at `source`, whose writers go on, to the new file `target`. The copy ends
    * where the tables stand. Once the runtime is promoted, S3 confirmed all of that; before, the
    * tables also hold boot events that S3 lacks. None when the tables stand nowhere in the log.
    * `bytesPerSecond` limits how fast `target` grows.
    */
  def copy(source: Path, target: Path, bytesPerSecond: Long): IO[Option[TablesPosition]] =
    connect(source).use(vacuumInto(_, target, bytesPerSecond)) *>
      connect(target).use(connection => IO.blocking(endAtTables(connection)))

  /** Puts the closed store at `replacement` in the place of the store at `path`. */
  def replace(path: Path, replacement: Path): IO[Unit] = IO.blocking {
    checkpoint(replacement)
    Using.resource(FileChannel.open(replacement, StandardOpenOption.WRITE))(_.force(true))
    moveOver(path, replacement)
    syncDirectoryOf(path)
  }

  /** Moves what the closed store at `path` has beside its main file into that file. */
  private[store] def checkpoint(path: Path): Unit =
    val config = SQLiteConfig()
    config.resetOpenMode(SQLiteOpenMode.CREATE)
    val connection = config.createConnection(s"jdbc:sqlite:$path")
    try
      val statement = connection.createStatement()
      try
        val result = statement.executeQuery("PRAGMA wal_checkpoint(TRUNCATE)")
        val (busy, logFrames, checkpointedFrames) =
          (result.getInt(1), result.getInt(2), result.getInt(3))
        if busy != 0 || logFrames != checkpointedFrames then
          throw IllegalStateException(
            s"checkpoint of $path was partial: busy=$busy log=$logFrames " +
              s"checkpointed=$checkpointedFrames"
          )
      finally statement.close()
    finally connection.close()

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
  private def vacuumInto(source: Connection, target: Path, bytesPerSecond: Long): IO[Unit] =
    Resource
      .fromAutoCloseable(IO.blocking(source.prepareStatement("VACUUM INTO ?")))
      .use { statement =>
        IO.blocking {
          statement.setString(1, target.toString)
          val pace = Pace(target, bytesPerSecond, startNanos = System.nanoTime)
          ProgressHandler.setHandler(source, Pace.OperationsPerCheck, pace)
          statement.execute(): Unit
        }.cancelable(IO.blocking(statement.cancel()))
      }

  /** Holds SQLite back while the file it writes is ahead of `bytesPerSecond`. */
  private final class Pace(file: Path, bytesPerSecond: Long, startNanos: Long)
      extends ProgressHandler:
    private var syncedBytes = 0L

    override protected def progress(): Int =
      val bytes = if Files.exists(file) then Files.size(file) else 0L
      if bytes - syncedBytes >= Pace.BytesPerSync then
        // Else the system writes it all at once later, and commits wait behind it.
        Using.resource(FileChannel.open(file, StandardOpenOption.WRITE))(_.force(false))
        syncedBytes = bytes
        val dueNanos = startNanos + (bytes.toDouble / bytesPerSecond * 1e9).toLong
        Thread.sleep(math.max(0L, dueNanos - System.nanoTime) / 1_000_000)
      0

  private object Pace:
    val OperationsPerCheck = 100
    val BytesPerSync: Long = 512L * 1024

  private def endAtTables(copy: Connection): Option[TablesPosition] =
    val position = positionIn(copy)
    position.foreach { found =>
      copy.setAutoCommit(false)
      Using.resource(EventBlockRepo(copy)) { log =>
        log.truncateAfter(found.anchor.seq)
        log.commit()
      }
      copy.setAutoCommit(true)
    }
    position

  private def anchorIn(connection: Connection): Either[Unusable, LogAnchor] =
    EventStoreFormat.of(connection) match
      case EventStoreFormat.Version =>
        positionIn(connection).map(_.anchor).toRight(Unusable.WithoutPosition)
      case other => Left(Unusable.OtherFormat(other))

  private def positionIn(connection: Connection): Option[TablesPosition] =
    EntityTableRepo.storedPosition(connection).flatMap { stored =>
      EventBlockRepo
        .seqOf(connection, stored.cursor)
        .map(seq => TablesPosition(LogAnchor(seq, stored.cursor), stored.stamp))
    }

  private def connect(path: Path): Resource[IO, Connection] =
    Resource.fromAutoCloseable(IO.blocking {
      val connection = DriverManager.getConnection(s"jdbc:sqlite:$path")
      Using.resource(connection.createStatement())(_.execute("PRAGMA busy_timeout=5000"): Unit)
      connection
    })
