package marcel.runtime.store

import marcel.core.EventId
import marcel.runtime.db.EntityTableRepo

import cats.effect.{IO, Resource}

import java.nio.channels.FileChannel
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}
import java.sql.{Connection, DriverManager}
import scala.util.Using

/** An event and its place in the log. */
private[marcel] final case class LogAnchor(seq: Long, eventId: EventId)

/** The event store's file as a whole, copied and replaced beside a store that may be open. */
private[marcel] object DatabaseFile:
  /** Where the entity tables of the closed store at `path` stand in its log, if it has both. */
  def anchorOf(path: Path): IO[Option[LogAnchor]] =
    IO.blocking(Files.exists(path)).flatMap {
      case false => IO.pure(None)
      case true => connection(path).use(open => IO.blocking(anchorIn(open)))
    }

  /** Copies the store at `source`, whose writers go on, to the new file `target`. The copy ends
    * where the tables stand, so it holds only events that S3 confirmed. None when the tables stand
    * nowhere in the log.
    */
  def copy(source: Path, target: Path): IO[Option[LogAnchor]] =
    connection(source).use(vacuumInto(_, target)) *>
      connection(target).use(open => IO.blocking(endAtTables(open)))

  /** Puts the closed file `replacement` in the place of the store at `path`. */
  def replace(path: Path, replacement: Path): IO[Unit] = IO.blocking {
    Using.resource(FileChannel.open(replacement, StandardOpenOption.WRITE))(_.force(true))
    CandidateEventStore.sqliteFiles(path).drop(1).foreach(Files.deleteIfExists(_): Unit)
    Files.move(
      replacement,
      path,
      StandardCopyOption.ATOMIC_MOVE,
      StandardCopyOption.REPLACE_EXISTING
    ): Unit
    CandidateEventStore.syncDirectoryOf(path)
  }

  /** A file beside `path` that exists only while in use, even if an earlier process left it. */
  def scratch(path: Path, suffix: String): Resource[IO, Path] =
    val file = path.resolveSibling(s"${path.getFileName}.$suffix")
    val delete =
      IO.blocking(CandidateEventStore.sqliteFiles(file).foreach(Files.deleteIfExists(_): Unit))
    Resource.make(delete.as(file))(_ => delete)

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

  private def endAtTables(copy: Connection): Option[LogAnchor] =
    val anchor = anchorIn(copy)
    anchor.foreach { found =>
      Using.resource(copy.createStatement()) { statement =>
        statement.executeUpdate(s"DELETE FROM events WHERE seq > ${found.seq}"): Unit
      }
    }
    anchor

  private def anchorIn(open: Connection): Option[LogAnchor] =
    Using.resource(open.createStatement()) { statement =>
      def firstText(sql: String): Option[String] =
        Using.resource(statement.executeQuery(sql))(rows =>
          Option.when(rows.next())(rows.getString(1))
        )
      val tables = List("events", EntityTableRepo.PositionTable)
      val hasBoth = tables.forall(name =>
        firstText(s"SELECT name FROM sqlite_schema WHERE name = '$name'").isDefined
      )
      Option
        .when(hasBoth)(firstText(s"SELECT cursor FROM ${EntityTableRepo.PositionTable}"))
        .flatten
        .map(EventId(_))
        .flatMap(id => EventStore.seqOf(open, id).map(LogAnchor(_, id)))
    }

  private def connection(path: Path): Resource[IO, Connection] =
    Resource.fromAutoCloseable(IO.blocking {
      val opened = DriverManager.getConnection(s"jdbc:sqlite:$path")
      Using.resource(opened.createStatement())(_.execute("PRAGMA busy_timeout=5000"): Unit)
      opened
    })
