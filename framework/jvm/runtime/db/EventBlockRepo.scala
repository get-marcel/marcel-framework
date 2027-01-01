package marcel.runtime.db

import marcel.core.EventId
import marcel.runtime.store.{EventCbor, EventNames}

import io.circe.Json

import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.sql.{Connection, PreparedStatement, ResultSet}
import java.util.zip.{Deflater, Inflater}
import scala.collection.mutable
import scala.util.Using

/** An event of the log and its place there. */
private[marcel] final case class StoredEvent(seq: Long, json: Json)

/** The log in an event store's file. A row of `event_blocks` holds consecutive events that were
  * added together, as deflated CBOR, under the seq of the last. `event_keys` finds the blocks that
  * concern a transaction, command, record or job, and `event_ids` the seq of an event.
  *
  * It blocks the calling thread and serves one thread at a time. Close it before its connection.
  */
private[marcel] final class EventBlockRepo(connection: Connection) extends AutoCloseable:
  import EventBlockRepo.*

  private val names = StoredNames(connection)
  private val cbor = EventCbor(names)
  private val deflater = Deflater(Deflater.DEFAULT_COMPRESSION, true)
  private val inflater = Inflater(true)

  def close(): Unit =
    deflater.end()
    inflater.end()

  def commit(): Unit = connection.commit()

  def rollback(): Unit =
    names.forget()
    connection.rollback()

  /** The seq of the last event, 0 for an empty log. */
  def lastSeq: Long =
    select("SELECT coalesce(max(last_seq), 0) FROM event_blocks")(_ => ())(_.next().getLong(1))

  def seqOf(id: EventId): Option[Long] = EventBlockRepo.seqOf(connection, id)

  /** Adds `events` at the end of the log, and raises when one has an id that the log holds. */
  def append(events: Iterable[Json]): Unit =
    val first = lastSeq + 1
    store(events.iterator.zipWithIndex.map((event, index) => StoredEvent(first + index, event)))

  /** Adds events that come after all others, each at its seq. */
  def store(events: Iterator[StoredEvent]): Unit =
    Using.Manager { use =>
      val block = use(connection.prepareStatement("INSERT INTO event_blocks VALUES (?, ?)"))
      val id = use(connection.prepareStatement("INSERT INTO event_ids VALUES (?, ?)"))
      val key = use(connection.prepareStatement("INSERT INTO event_keys VALUES (?, ?)"))
      blocksOf(events).foreach { stored =>
        val last = stored.last.seq
        block.setLong(1, last)
        block.setBytes(2, encoded(stored))
        block.executeUpdate(): Unit
        stored.foreach(event => execute(id, idOf(event), event.seq))
        stored.flatMap(event => keysOf(event.json)).distinct.foreach(execute(key, _, last))
      }
    }.get

  /** Removes the events after `seq`. */
  def truncateAfter(seq: Long): Unit =
    if seq <= 0L then
      // Without WHERE, SQLite drops the rows at once instead of one by one.
      Using.resource(connection.createStatement())(statement =>
        List("event_blocks", "event_ids", "event_keys").foreach(table =>
          statement.executeUpdate(s"DELETE FROM $table"): Unit
        )
      )
    else
      val blocks =
        select("SELECT last_seq FROM event_blocks WHERE last_seq > ?")(_.setLong(1, seq))(
          _.map(_.getLong(1)).toVector
        )
      Using.Manager { use =>
        val block = use(connection.prepareStatement("DELETE FROM event_blocks WHERE last_seq = ?"))
        val id = use(connection.prepareStatement("DELETE FROM event_ids WHERE id = ?"))
        val key =
          use(connection.prepareStatement("DELETE FROM event_keys WHERE key = ? AND last_seq = ?"))
        blocks.foreach { last =>
          val stored = blockOf(last)
          block.setLong(1, last)
          block.executeUpdate(): Unit
          stored.foreach { event =>
            setKey(id, idOf(event))
            id.executeUpdate(): Unit
          }
          stored.flatMap(event => keysOf(event.json)).distinct.foreach(execute(key, _, last))
          store(stored.iterator.takeWhile(_.seq <= seq))
        }
      }.get

  /** Hands `read` the events after `seq`, in log order, decoded as it asks for them. */
  def after[A](seq: Long)(read: Iterator[StoredEvent] => A): A =
    select("SELECT last_seq, body FROM event_blocks WHERE last_seq > ? ORDER BY last_seq")(
      _.setLong(1, seq)
    )(rows =>
      read(rows.flatMap(row => decoded(row.getLong(1), row.getBytes(2))).dropWhile(_.seq <= seq))
    )

  /** Hands `read` the events up to and including `seq`, the last one first. */
  def backFrom[A](seq: Long)(read: Iterator[StoredEvent] => A): A =
    select(BackFromSql)(_.setLong(1, seq))(rows =>
      read(
        rows
          .flatMap(row => decoded(row.getLong(1), row.getBytes(2)).reverseIterator)
          .dropWhile(_.seq > seq)
      )
    )

  /** Every event of the blocks that concern one of `keys` or hold an event with one of `ids`, in
    * log order. They hold other events too, so the caller filters.
    */
  def near(keys: Iterable[String], ids: Iterable[String] = Nil): Vector[StoredEvent] =
    def blocks(sql: String, wanted: Iterable[String]): Iterable[(Long, Array[Byte])] =
      wanted.flatMap(key =>
        select(sql)(setKey(_, key))(_.map(row => row.getLong(1) -> row.getBytes(2)).toVector)
      )
    (blocks(BlocksOfKeySql, keys) ++ blocks(BlockOfIdSql, ids)).toMap.toVector
      .sortBy(_._1)
      .flatMap(decoded)

  private def blockOf(last: Long): Vector[StoredEvent] =
    select("SELECT body FROM event_blocks WHERE last_seq = ?")(_.setLong(1, last))(rows =>
      decoded(last, rows.next().getBytes(1))
    )

  private def select[A](sql: String)(bind: PreparedStatement => Unit)(
      read: Iterator[ResultSet] => A
  ): A = EventBlockRepo.select(connection, sql)(bind)(read)

  private def encoded(events: Vector[StoredEvent]): Array[Byte] =
    val plain = ByteArrayOutputStream(EventSizeGuess * events.size)
    events.foreach(event => cbor.write(event.json, plain))
    deflater.reset()
    deflater.setInput(plain.toByteArray)
    deflater.finish()
    drained(deflater.finished, deflater.deflate)

  private def decoded(last: Long, body: Array[Byte]): Vector[StoredEvent] =
    inflater.reset()
    inflater.setInput(body)
    val plain = ByteBuffer.wrap(drained(inflater.finished, inflater.inflate))
    val events =
      Vector.unfold(plain)(rest => Option.when(rest.hasRemaining)(cbor.read(rest) -> rest))
    val first = last - events.size + 1
    events.zipWithIndex.map((event, index) => StoredEvent(first + index, event))

  private val buffer = new Array[Byte](8 * 1024)

  private def drained(isFinished: => Boolean, fill: Array[Byte] => Int): Array[Byte] =
    val out = ByteArrayOutputStream(buffer.length)
    while !isFinished do
      val size = fill(buffer)
      if size == 0 && !isFinished then
        throw IllegalStateException("a block of the event log is cut short")
      out.write(buffer, 0, size)
    out.toByteArray

private[marcel] object EventBlockRepo:
  /** A lookup decodes whole blocks, so this bounds what it pays for one event. */
  val MaxEventsPerBlock = 32

  private val EventSizeGuess = 256

  private[marcel] val BlocksOfKeySql =
    """SELECT last_seq, body FROM event_keys JOIN event_blocks USING (last_seq)
      |WHERE key = ?""".stripMargin

  private[marcel] val BlockOfIdSql =
    """SELECT last_seq, body FROM event_blocks
      |WHERE last_seq >= (SELECT seq FROM event_ids WHERE id = ?)
      |ORDER BY last_seq LIMIT 1""".stripMargin

  // The first block can also hold events after the seq.
  private val BackFromSql =
    """SELECT last_seq, body FROM event_blocks
      |WHERE last_seq <= coalesce((SELECT min(last_seq) FROM event_blocks WHERE last_seq >= ?1), ?1)
      |ORDER BY last_seq DESC""".stripMargin

  // An `ANY` column keeps a UUID's 16 bytes apart from equal text.
  private val Schema = List(
    """CREATE TABLE IF NOT EXISTS event_blocks (
      |  last_seq INTEGER PRIMARY KEY,
      |  body     BLOB NOT NULL
      |) STRICT""".stripMargin,
    """CREATE TABLE IF NOT EXISTS event_ids (
      |  id  ANY PRIMARY KEY,
      |  seq INTEGER NOT NULL
      |) STRICT, WITHOUT ROWID""".stripMargin,
    """CREATE TABLE IF NOT EXISTS event_keys (
      |  key      ANY     NOT NULL,
      |  last_seq INTEGER NOT NULL,
      |  PRIMARY KEY (key, last_seq)
      |) STRICT, WITHOUT ROWID""".stripMargin,
    """CREATE TABLE IF NOT EXISTS event_names (
      |  number INTEGER PRIMARY KEY,
      |  name   TEXT NOT NULL UNIQUE
      |) STRICT""".stripMargin
  )

  def createTables(connection: Connection): Unit =
    Using.resource(connection.createStatement())(statement =>
      Schema.foreach(statement.execute(_): Unit)
    )

  def seqOf(connection: Connection, id: EventId): Option[Long] =
    select(connection, "SELECT seq FROM event_ids WHERE id = ?")(setKey(_, id.value))(
      _.map(_.getLong(1)).nextOption()
    )

  private def blocksOf(events: Iterator[StoredEvent]): Iterator[Vector[StoredEvent]] =
    val rest = events.buffered
    Iterator.unfold(rest)(from =>
      from.nextOption().map { first =>
        val block = Vector.newBuilder[StoredEvent].addOne(first)
        var size = 1
        while size < MaxEventsPerBlock && from.headOption.exists(_.seq == first.seq + size) do
          block += from.next()
          size += 1
        block.result() -> from
      }
    )

  private def textOf(event: Json, field: String): Option[String] =
    event.asObject.flatMap(_(field)).flatMap(_.asString)

  private def idOf(event: StoredEvent): String =
    textOf(event.json, "id")
      .getOrElse(throw IllegalArgumentException(s"event ${event.seq} has no id"))

  private def keysOf(event: Json): List[String] =
    val requestedJob = Option
      .when(textOf(event, "kind").contains("job.requested"))(textOf(event, "trackedJobId"))
      .flatten
    List("txn", "ref", "userId", "clientReqId").flatMap(textOf(event, _)) ++ requestedJob

  private def setKey(statement: PreparedStatement, key: String): Unit =
    EventCbor.uuidBytes(key).fold(statement.setString(1, key))(statement.setBytes(1, _))

  private def execute(statement: PreparedStatement, key: String, seq: Long): Unit =
    setKey(statement, key)
    statement.setLong(2, seq)
    statement.executeUpdate(): Unit

  private def select[A](connection: Connection, sql: String)(bind: PreparedStatement => Unit)(
      read: Iterator[ResultSet] => A
  ): A =
    Using.resource(connection.prepareStatement(sql)) { statement =>
      bind(statement)
      Using.resource(statement.executeQuery())(rows =>
        read(Iterator.continually(rows).takeWhile(_.next()))
      )
    }

  /** The names in the file, which only gains new ones. */
  private final class StoredNames(connection: Connection) extends EventNames:
    private val names = mutable.ArrayBuffer.empty[String]
    private val numbers = mutable.HashMap.empty[String, Int]

    def numberOf(name: String): Option[Int] =
      numbers.get(name).orElse {
        load()
        numbers.get(name).orElse(Option.when(isStorable(name))(add(name)))
      }

    def nameOf(number: Int): String =
      if number >= names.size then load()
      names(number)

    def forget(): Unit =
      names.clear()
      numbers.clear()

    // App data could name fields too, and the names stay in memory.
    private def isStorable(name: String): Boolean =
      name.length <= StoredNames.MaxLength && names.size < StoredNames.MaxCount

    private def load(): Unit =
      select(connection, "SELECT name FROM event_names WHERE number >= ? ORDER BY number")(
        _.setInt(1, names.size)
      )(_.map(_.getString(1)).toVector).foreach(keep(_): Unit)

    private def add(name: String): Int =
      Using.resource(connection.prepareStatement("INSERT INTO event_names VALUES (?, ?)")) {
        insert =>
          insert.setInt(1, names.size)
          insert.setString(2, name)
          insert.executeUpdate(): Unit
      }
      keep(name)

    private def keep(name: String): Int =
      names += name
      numbers.put(name, names.size - 1): Unit
      names.size - 1

  private object StoredNames:
    val MaxLength = 100
    val MaxCount = 10_000
