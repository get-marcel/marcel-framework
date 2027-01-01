package marcel.runtime.db

import marcel.core.{ClientReqId, EntityName, EventId, Ref, RefTo, TxnId}
import marcel.jobs.TrackedJob
import marcel.read.HistoryLog

import io.circe.Json

import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}
import java.sql.{Connection, ResultSet}
import java.util.zip.{DataFormatException, Deflater, Inflater}
import scala.annotation.tailrec
import scala.collection.mutable
import scala.util.Using

private[marcel] final case class StoredEvent(seq: Long, json: Json)

/** What finds an event, beside its id. Its `kind`, which the file holds, keeps text that a client
  * chooses apart from ids of the framework.
  */
private[marcel] enum EventKey(val kind: Long, val text: String):
  case Transaction(txn: TxnId) extends EventKey(0, txn.value)
  case Record(ref: Ref) extends EventKey(1, ref.value)
  case ClientRequest(id: ClientReqId) extends EventKey(2, id.value)
  case RequestedJob(id: RefTo[TrackedJob]) extends EventKey(3, id.value)

  /** Of the event that created the `MigrationRecord` of `txn`. */
  case Migration(txn: TxnId) extends EventKey(4, txn.value)

  /** Of each event that deleted a record of `entity`. */
  case Deletion(entity: EntityName) extends EventKey(5, entity.value)

/** The log in an event store's file, in blocks of consecutive events that were added together.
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
  def lastSeq: Long = EventBlockRepo.lastSeq(connection)

  def seqOf(id: EventId): Option[Long] = EventBlockRepo.seqOf(connection, id)

  /** Adds `events` at the end of the log, and raises when one has an id that the log holds. */
  def append(events: Iterable[Json]): Unit =
    lockLog()
    val first = lastSeq + 1
    store(events.iterator.zipWithIndex.map((event, index) => StoredEvent(first + index, event)))

  /** Adds events that come after all others, each at its seq. */
  def store(events: Iterator[StoredEvent]): Unit =
    Using.Manager { use =>
      val insertBlock = use(connection.prepareStatement("INSERT INTO event_blocks VALUES (?, ?)"))
      val insertId = use(connection.prepareStatement("INSERT INTO event_ids VALUES (?, ?)"))
      val insertKey = use(connection.prepareStatement(InsertKeySql))
      blocksOf(events).foreach { stored =>
        val last = stored.last.seq
        execute(insertBlock, last, encoded(stored))
        stored.foreach(event => execute(insertId, storedKey(idOf(event)), event.seq))
        keysOf(stored).foreach(each => execute(insertKey, each.kind, storedKey(each.text), last))
      }
    }.get

  /** Adds the keys that an earlier format did not keep. */
  def addMissingKeys(): Unit =
    lockLog()
    Using.resource(connection.prepareStatement(InsertKeySql))(insertKey =>
      select(connection, "SELECT last_seq, body FROM event_blocks")(_.foreach { row =>
        val last = row.getLong(1)
        keysOf(decoded(row)).foreach(key => execute(insertKey, key.kind, storedKey(key.text), last))
      })
    )

  def truncateAfter(seq: Long): Unit =
    if seq <= 0L then
      // Without WHERE, SQLite drops the rows at once instead of one by one.
      Using.resource(connection.createStatement())(statement =>
        List("event_blocks", "event_ids", "event_keys").foreach(table =>
          statement.executeUpdate(s"DELETE FROM $table"): Unit
        )
      )
    else
      lockLog()
      val blocks =
        select(connection, "SELECT last_seq FROM event_blocks WHERE last_seq > ?", seq)(
          _.map(_.getLong(1)).toVector
        )
      Using.Manager { use =>
        val deleteBlock =
          use(connection.prepareStatement("DELETE FROM event_blocks WHERE last_seq = ?"))
        val deleteId = use(connection.prepareStatement("DELETE FROM event_ids WHERE id = ?"))
        val deleteKey = use(
          connection.prepareStatement(
            "DELETE FROM event_keys WHERE kind = ? AND key = ? AND last_seq = ?"
          )
        )
        blocks.foreach { last =>
          val stored = blockOf(last).map(_.event)
          execute(deleteBlock, last)
          stored.foreach(event => execute(deleteId, storedKey(idOf(event))))
          keysOf(stored).foreach(each => execute(deleteKey, each.kind, storedKey(each.text), last))
          store(stored.iterator.takeWhile(_.seq <= seq))
        }
      }.get

  // SQLite does not wait for the lock in a transaction that began by reading.
  private def lockLog(): Unit =
    Using.resource(connection.createStatement())(
      _.executeUpdate("DELETE FROM event_blocks WHERE FALSE"): Unit
    )

  /** Hands `read` the events after `seq`, in log order, decoded as it asks for them. */
  def after[A](seq: Long)(read: Iterator[StoredEvent] => A): A =
    select(
      connection,
      "SELECT last_seq, body FROM event_blocks WHERE last_seq > ? ORDER BY last_seq",
      seq
    )(rows => read(rows.flatMap(decoded).dropWhile(_.seq <= seq)))

  /** Hands `read` the events up to and including `seq`, the last one first. */
  def backFrom[A](seq: Long)(read: Iterator[StoredEvent] => A): A =
    select(connection, BackFromSql, seq)(rows =>
      read(rows.flatMap(decoded(_).reverseIterator).dropWhile(_.seq > seq))
    )

  /** Hands `read` the events with `key` after `seq`, in log order, as it asks. */
  def having[A](key: EventKey, seq: Long = 0L)(read: Iterator[StoredEvent] => A): A =
    select(connection, BlocksOfKeySql, key.kind, storedKey(key.text), seq)(rows =>
      read(rows.flatMap(packed).filter(_.seq > seq).filter(carries(key)).map(_.event))
    )

  /** At most `limit` distinct client requests, as the file orders them: those after `previous`, or
    * the first ones for None.
    */
  def clientRequestsAfter(previous: Option[ClientReqId], limit: Int): List[ClientReqId] =
    // SQLite orders a number before any text.
    val start = previous.fold[SqlValue](0L)(id => storedKey(id.value))
    select(connection, ClientRequestsSql, ClientRequestKind, start, limit.toLong)(
      _.map(row => ClientReqId(keyText(row.getObject(1)))).toList
    )

  /** Hands `read` the events that have one of `ids` or `keys`, in log order, decoded as it asks for
    * them.
    */
  def havingAny[A](ids: Iterable[EventId], keys: Iterable[EventKey])(
      read: Iterator[StoredEvent] => A
  ): A =
    val wantedById = ids.flatMap(id =>
      select(connection, PlaceOfIdSql, storedKey(id.value))(_.map { row =>
        val seq = row.getLong(1)
        row.getLong(2) -> ((event: PackedEvent) => event.seq == seq)
      }.toList)
    )
    val wantedByKey = keys.flatMap(key =>
      select(connection, SeqsOfKeySql, key.kind, storedKey(key.text))(
        _.map(_.getLong(1) -> carries(key)).toList
      )
    )
    val wanted = (wantedById ++ wantedByKey).groupMap(_._1)(_._2)
    read(
      wanted.toVector
        .sortBy(_._1)
        .iterator
        .flatMap((last, isWanted) => blockOf(last).filter(event => isWanted.exists(_(event))))
        .map(_.event)
    )

  private def carries(key: EventKey): PackedEvent => Boolean =
    val stored = storedKey(key.text) match
      case text: String => text.getBytes(UTF_8)
      case uuid: Array[Byte] => uuid
    val text = EventCbor.storedText(key.text)
    val part = String(stored, ISO_8859_1)
    // An event has the name of its entity by number.
    val isName = key match
      case EventKey.Deletion(_) => true
      case _ => false
    event =>
      (isName || event.contains(part)) &&
        keysOf(event.event.json).exists(own => own.kind == key.kind && own.text == text)

  private def blockOf(last: Long): Vector[PackedEvent] =
    select(connection, "SELECT last_seq, body FROM event_blocks WHERE last_seq = ?", last)(
      _.flatMap(packed).toVector
    )

  private def encoded(events: Vector[StoredEvent]): Array[Byte] =
    val plain = ByteArrayOutputStream(EventSizeGuess * events.size)
    events.foreach(event => cbor.write(event.json, plain))
    deflater.reset()
    deflater.setInput(plain.toByteArray)
    deflater.finish()
    drained(deflater.finished, deflater.deflate)

  private def decoded(row: ResultSet): Vector[StoredEvent] =
    eventsIn(row)(cbor.read).map(StoredEvent(_, _))

  private def packed(row: ResultSet): Vector[PackedEvent] =
    eventsIn(row)(EventCbor.takeEvent).map(PackedEvent(row.getLong(1), _, _))

  private def eventsIn[A](row: ResultSet)(next: ByteBuffer => A): Vector[(Long, A)] =
    val last = row.getLong(1)
    val events = orDamaged(last) {
      inflater.reset()
      inflater.setInput(row.getBytes(2))
      val block = ByteBuffer.wrap(drained(inflater.finished, inflater.inflate))
      Vector.unfold(block)(rest => Option.when(rest.hasRemaining)(next(rest) -> rest))
    }
    events.zipWithIndex.map((event, index) => (last - events.size + 1 + index, event))

  private def orDamaged[A](last: Long)(read: => A): A =
    try read
    catch
      case error: (DataFormatException | RuntimeException) =>
        throw IllegalStateException(
          s"the block of the event log that ends at seq $last is damaged: $error",
          error
        )

  // Reading an event takes much longer than a look at its bytes.
  private final class PackedEvent(last: Long, val seq: Long, bytes: ByteBuffer):
    lazy val event: StoredEvent =
      StoredEvent(seq, orDamaged(last)(cbor.read(bytes.duplicate())))

    /** `part` has a character for each byte. */
    def contains(part: String): Boolean =
      String(bytes.array, bytes.arrayOffset, bytes.capacity, ISO_8859_1).contains(part)

  // Used again for each block, since a log has a great many of them.
  private val buffer = new Array[Byte](8 * 1024)

  private def drained(isFinished: => Boolean, fill: Array[Byte] => Int): Array[Byte] =
    val out = ByteArrayOutputStream(buffer.length)
    while !isFinished do
      val size = fill(buffer)
      if size == 0 && !isFinished then throw IllegalStateException("it is cut short")
      out.write(buffer, 0, size)
    out.toByteArray

private[marcel] object EventBlockRepo:
  /** A lookup inflates whole blocks, so this bounds what it pays for one event. */
  val MaxEventsPerBlock = 32

  private val EventSizeGuess = 256

  // Two keys can become the same UTF-8.
  private val InsertKeySql = "INSERT OR IGNORE INTO event_keys VALUES (?, ?, ?)"

  private val BlocksOfKeySql =
    """SELECT last_seq, body FROM event_keys JOIN event_blocks USING (last_seq)
      |WHERE kind = ? AND key = ? AND last_seq > ? ORDER BY last_seq""".stripMargin

  private val SeqsOfKeySql = "SELECT last_seq FROM event_keys WHERE kind = ? AND key = ?"

  private val PlaceOfIdSql =
    """SELECT seq, (SELECT min(last_seq) FROM event_blocks WHERE last_seq >= seq)
      |FROM event_ids WHERE id = ?""".stripMargin

  private val ClientRequestKind = EventKey.ClientRequest(ClientReqId("")).kind

  private val ClientRequestsSql =
    "SELECT DISTINCT key FROM event_keys WHERE kind = ? AND key > ? ORDER BY key LIMIT ?"

  private[marcel] val LookupSqls =
    List(BlocksOfKeySql, SeqsOfKeySql, PlaceOfIdSql, ClientRequestsSql)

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
      |  kind     INTEGER NOT NULL,
      |  key      ANY     NOT NULL,
      |  last_seq INTEGER NOT NULL,
      |  PRIMARY KEY (kind, key, last_seq)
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

  def lastSeq(connection: Connection): Long =
    select(connection, "SELECT coalesce(max(last_seq), 0) FROM event_blocks")(
      _.next().getLong(1)
    )

  def seqOf(connection: Connection, id: EventId): Option[Long] =
    select(connection, "SELECT seq FROM event_ids WHERE id = ?", storedKey(id.value))(
      _.map(_.getLong(1)).nextOption()
    )

  private def blocksOf(events: Iterator[StoredEvent]): Iterator[Vector[StoredEvent]] =
    val rest = events.buffered
    @tailrec
    def filled(block: Vector[StoredEvent]): Vector[StoredEvent] =
      if block.size < MaxEventsPerBlock && rest.headOption.exists(_.seq == block.last.seq + 1) then
        filled(block :+ rest.next())
      else block
    rest.map(first => filled(Vector(first)))

  private def textOf(event: Json, field: String): Option[String] =
    event.asObject.flatMap(_(field)).flatMap(_.asString)

  private def idOf(event: StoredEvent): String =
    textOf(event.json, "id")
      .getOrElse(throw IllegalArgumentException(s"event ${event.seq} has no id"))

  private def keysOf(events: Vector[StoredEvent]): Vector[EventKey] =
    events.flatMap(event => keysOf(event.json)).distinct

  private def keysOf(event: Json): List[EventKey] =
    val txn = textOf(event, "txn").map(TxnId(_))
    val job = Option
      .when(textOf(event, "kind").contains("job.requested"))(textOf(event, "trackedJobId"))
      .flatten
    val isMigration = textOf(event, "kind").contains("entity.created") &&
      textOf(event, "entity").contains(HistoryLog.MigrationRecordDef.name.value)
    val deletedFrom = Option
      .when(textOf(event, "kind").contains("entity.deleted"))(textOf(event, "entity"))
      .flatten
    List(
      txn.map(EventKey.Transaction(_)),
      // A change of a user's scopes writes the user's record.
      textOf(event, "ref").orElse(textOf(event, "userId")).map(ref => EventKey.Record(Ref(ref))),
      textOf(event, "clientReqId").map(id => EventKey.ClientRequest(ClientReqId(id))),
      job.map(id => EventKey.RequestedJob(RefTo(id))),
      txn.filter(_ => isMigration).map(EventKey.Migration(_)),
      deletedFrom.map(entity => EventKey.Deletion(EntityName(entity)))
    ).flatten

  private def storedKey(key: String): String | Array[Byte] = EventCbor.uuidBytes(key).getOrElse(key)

  private def keyText(stored: Object): String = stored match
    case uuid: Array[Byte] => EventCbor.uuidText(uuid)
    case text: String => text

  // Blocks give names by number, so a stored name never goes.
  private final class StoredNames(connection: Connection) extends EventNames:
    // Each name of each event is looked up here.
    private val names = mutable.ArrayBuffer.empty[String]
    private val numbers = mutable.HashMap.empty[String, Int]

    def numberOf(name: String): Option[Int] =
      numbers.get(name).orElse {
        load()
        numbers.get(name).orElse(Option.when(isStorable(name))(add(name)))
      }

    def existingNumberOf(name: String): Option[Int] = numbers.get(name)

    def nameOf(number: Int): String =
      if number >= names.size then load()
      names(number)

    def forget(): Unit =
      names.clear()
      numbers.clear()

    // Names stay in memory, and each must read back as the same text.
    private def isStorable(name: String): Boolean =
      name.length <= StoredNames.MaxLength && names.size < StoredNames.MaxCount &&
        UTF_8.newEncoder().canEncode(name)

    private def load(): Unit =
      select(
        connection,
        "SELECT name FROM event_names WHERE number >= ? ORDER BY number",
        names.size.toLong
      )(_.map(_.getString(1)).toVector).foreach(keep(_): Unit)

    private def add(name: String): Int =
      Using.resource(connection.prepareStatement("INSERT INTO event_names VALUES (?, ?)")) {
        insert =>
          execute(insert, names.size.toLong, name)
      }
      keep(name)

    private def keep(name: String): Int =
      names += name
      numbers.put(name, names.size - 1): Unit
      names.size - 1

  private object StoredNames:
    val MaxLength = 100
    val MaxCount = 10_000
