package marcel.runtime.store

import marcel.runtime.db.{EventBlockRepo, StoredEvent}

import io.circe.parser.parse

import java.nio.file.Path
import java.sql.{Connection, ResultSet}
import scala.util.Using

/** The version of an event store's file, in its `PRAGMA user_version`. Bump it when the layout
  * changes or when an event is stored another way, and convert the last one in [[prepare]].
  */
private[marcel] object EventStoreFormat:
  val Version = 2

  // One row of `events` per event, as JSON text.
  private val JsonRows = 1

  /** The version that wrote this file, 0 for a new one. */
  def of(connection: Connection): Int =
    Using.resource(connection.createStatement())(
      _.executeQuery("PRAGMA user_version").getInt(1)
    )

  /** Leaves the file at `path` in this format. `connection` is its only one, in autocommit. */
  def prepare(connection: Connection, path: Path): Unit = of(connection) match
    case Version => ()
    case 0 =>
      EventBlockRepo.createTables(connection)
      execute(connection, s"PRAGMA user_version=$Version")
    case JsonRows => convertJsonRows(connection, path)
    case newer =>
      throw IllegalStateException(
        s"event store is at format version $newer but this build only supports up to " +
          s"$Version — upgrade the framework (the log is never auto-downgraded)"
      )

  /** Hands `read` the JSON of each event in the file, in log order, in any format up to this. */
  def eventLines[A](connection: Connection)(read: Iterator[String] => A): A =
    of(connection) match
      case 0 => read(Iterator.empty)
      case JsonRows => jsonRows(connection)(rows => read(rows.map((_, payload) => payload)))
      case Version =>
        Using.resource(EventBlockRepo(connection))(
          _.after(0L)(log => read(log.map(_.json.noSpaces)))
        )
      case newer => throw IllegalStateException(s"event store is at unknown format version $newer")

  // The file can be the only copy, so nothing goes before all is compared.
  private def convertJsonRows(connection: Connection, path: Path): Unit =
    println(s"[storage] converting the event log to format $Version path=$path")
    connection.setAutoCommit(false)
    try
      EventBlockRepo.createTables(connection)
      Using.resource(EventBlockRepo(connection))(log =>
        jsonRows(connection)(rows =>
          log.store(rows.map((seq, payload) => StoredEvent(seq, parsed(seq, payload))))
        )
      )
      val count = comparedCount(connection)
      execute(connection, "DROP TABLE events")
      execute(connection, s"PRAGMA user_version=$Version")
      connection.commit()
      println(s"[storage] converted the event log path=$path events=$count")
    catch
      case error: Throwable =>
        try connection.rollback()
        catch case failure: Throwable => error.addSuppressed(failure)
        throw error
    finally connection.setAutoCommit(true)
    // Without the free space it needs, the file only stays larger.
    try execute(connection, "VACUUM")
    catch case error: Exception => println(s"[storage] could not shrink path=$path: $error")

  private def comparedCount(connection: Connection): Long =
    Using.resource(EventBlockRepo(connection))(log =>
      log.after(0L) { converted =>
        jsonRows(connection) { rows =>
          val count = rows.foldLeft(0L) { case (count, (seq, payload)) =>
            val isSame = converted.nextOption().exists { event =>
              event.seq == seq && event.json.noSpaces == parsed(seq, payload).noSpaces
            }
            if !isSame then throw IllegalStateException(s"event $seq changed in the conversion")
            count + 1
          }
          if converted.hasNext then
            throw IllegalStateException("the conversion added events to the log")
          count
        }
      }
    )

  private def parsed(seq: Long, payload: String) =
    parse(payload).fold(
      error => throw IllegalStateException(s"event $seq is not JSON: $error"),
      identity
    )

  private def jsonRows[A](connection: Connection)(read: Iterator[(Long, String)] => A): A =
    Using.resource(connection.createStatement())(statement =>
      Using.resource(statement.executeQuery("SELECT seq, payload FROM events ORDER BY seq"))(rows =>
        read(
          Iterator
            .continually(rows)
            .takeWhile(_.next())
            .map((row: ResultSet) => row.getLong(1) -> row.getString(2))
        )
      )
    )

  private def execute(connection: Connection, sql: String): Unit =
    Using.resource(connection.createStatement())(_.execute(sql): Unit)
