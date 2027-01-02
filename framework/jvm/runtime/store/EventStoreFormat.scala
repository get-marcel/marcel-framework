package marcel.runtime.store

import marcel.runtime.MarcelLog
import marcel.runtime.db.{EventBlockRepo, StoredEvent, execute, select}

import io.circe.parser.parse

import java.nio.file.Path
import java.sql.Connection
import scala.util.Using

/** The version of an event store's file, in its `PRAGMA user_version`. Bump it when the layout
  * changes or when an event is stored another way, and convert the last one in [[prepare]].
  */
private[marcel] object EventStoreFormat:
  val Version = 3

  private val JsonRows = 1
  private val WithoutDeletionKeys = 2

  /** The version that wrote this file, 0 for a new one. */
  def of(connection: Connection): Int =
    Using.resource(connection.createStatement())(
      _.executeQuery("PRAGMA user_version").getInt(1)
    )

  /** Leaves the file at `path` in this format. `connection` is its only one, in autocommit. When it
    * raises, close the connection: that leaves the file as it was.
    */
  def prepare(connection: Connection, path: Path): Unit = of(connection) match
    case Version => ()
    case 0 =>
      EventBlockRepo.createTables(connection)
      execute(connection, s"PRAGMA user_version=$Version")
    case JsonRows => convertJsonRows(connection, path)
    case WithoutDeletionKeys => addKeys(connection, path)
    case newer =>
      throw IllegalStateException(
        s"event store is at format version $newer but this build only supports up to " +
          s"$Version — upgrade the framework (the log is never auto-downgraded)"
      )

  /** Hands `read` the JSON of each event in the file, in log order, in any format up to this.
    * Raises when the file holds no log.
    */
  def eventLines[A](connection: Connection)(read: Iterator[String] => A): A =
    of(connection) match
      case 0 => throw IllegalStateException("it holds no event log")
      case JsonRows => jsonRows(connection)(rows => read(rows.map((_, payload) => payload)))
      case WithoutDeletionKeys | Version =>
        Using.resource(EventBlockRepo(connection))(
          _.after(0L)(log => read(log.map(_.json.noSpaces)))
        )
      case newer => throw IllegalStateException(s"event store is at unknown format version $newer")

  // The file can be the only copy, so nothing goes before all is compared.
  private def convertJsonRows(connection: Connection, path: Path): Unit =
    MarcelLog.untaggedSync(s"[storage] converting the event log to format $Version path=$path")
    connection.setAutoCommit(false)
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
    connection.setAutoCommit(true)
    MarcelLog.untaggedSync(s"[storage] converted the event log path=$path events=$count")
    // Without the free space it needs, the file only stays larger.
    try execute(connection, "VACUUM")
    catch
      case error: Exception =>
        MarcelLog.untaggedSync(s"[storage] could not shrink path=$path: $error")

  private def addKeys(connection: Connection, path: Path): Unit =
    MarcelLog.untaggedSync(
      s"[storage] adding keys to the event log for format $Version path=$path"
    )
    connection.setAutoCommit(false)
    Using.resource(EventBlockRepo(connection))(_.addMissingKeys())
    execute(connection, s"PRAGMA user_version=$Version")
    connection.commit()
    connection.setAutoCommit(true)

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
    select(connection, "SELECT seq, payload FROM events ORDER BY seq")(rows =>
      read(rows.map(row => row.getLong(1) -> row.getString(2)))
    )
