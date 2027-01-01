package marcel.runtime.store

import marcel.runtime.*
import marcel.runtime.db.{EntityTableRepo, EntityTables, TableReads}

import cats.effect.std.{Dispatcher, Mutex}
import cats.effect.{IO, Outcome, Resource}
import cats.syntax.either.*
import fs2.{Chunk, Stream}
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.core.*
import marcel.evolution.*
import marcel.policy.RowKey
import marcel.read.*
import marcel.write.*
import marcel.codec.Codecs.given

import java.nio.file.{Files as JFiles, Path}
import java.sql.{Connection, DriverManager, PreparedStatement}
import scala.util.Using

/** Per-app event store backed by a single SQLite file (`data/app.db`).
  *
  * One `events` table: `seq` (rowid alias — physical commit order), `id` (envelope UUIDv7, unique),
  * `payload` (the circe-encoded Event JSON, unchanged from the JSONL era — storage stays JSON; only
  * the container changed from lines-in-a-file to rows-in-a-table).
  *
  * Durability: WAL + `synchronous=FULL` fsyncs the WAL on every commit — same fsync-per-transaction
  * guarantee the old JSONL writer enforced by hand, but torn-write recovery is now SQLite's
  * problem, not ours. A multi-event `append` is one SQLite transaction, so a batch is
  * all-or-nothing.
  *
  * Concurrency: writes are serialized, reads never wait on a write, and `readRecordHistory` never
  * waits on another kind of read.
  */
trait EventStore:
  /** Every event in commit order, all in memory at once: [[foldAll]] is the bounded way to read a
    * whole log.
    */
  def readAll: IO[List[Event]]

  /** Folds the log in commit order, with one page in memory at a time. */
  private[marcel] final def foldAll[S](initial: S)(step: (S, Event) => S): IO[S] =
    eventCount.flatMap(foldRange(0L, _, initial)(step))

  /** [[foldAll]] over the events after `afterSeq`, up to and including `lastSeq`. Raises when the
    * log ends before `lastSeq`.
    */
  private[marcel] final def foldRange[S](afterSeq: Long, lastSeq: Long, initial: S)(
      step: (S, Event) => S
  ): IO[S] =
    if afterSeq >= lastSeq then IO.pure(initial)
    else
      readPage(afterSeq, EventStore.ReplayPageSize).flatMap { page =>
        page.lastOption match
          case None =>
            IO.raiseError(
              new IllegalStateException(s"the log ends at seq $afterSeq, before seq $lastSeq")
            )
          case Some((pageEnd, _)) =>
            IO.blocking(
              page.takeWhile(_._1 <= lastSeq).foldLeft(initial) { case (state, (_, event)) =>
                step(state, event)
              }
            ).flatMap(foldRange(pageEnd, lastSeq, _)(step))
      }

  /** Append a batch atomically. Durable (fsynced) when the IO completes. Returns the contiguous
    * `seq` range assigned to the batch — `Some((firstSeq, lastSeq))` — or `None` for an empty
    * batch. The range is gap-free because the table is INSERT-only and a single writer holds the
    * write lock; the log in S3 holds the batch at the same seqs.
    */
  def append(events: List[Event]): IO[Option[(Long, Long)]]

  /** Events strictly after `cursor`, in commit order. `None` when the cursor is unknown to this
    * store (client of a recreated app, or the empty boot cursor) — callers fall back to a full
    * snapshot. Indexed range query: id → seq via the unique index, then a B-tree scan of the tail.
    */
  def eventsSince(cursor: EventId): IO[Option[List[Event]]]

  /** Exactly the events `EntityHistory.rows(entityDef, ref, log).selects` selects from the log up
    * to and including `cursor`, in log order: the input `EntityHistory.of` needs for the record.
    * Reads O(record events + their origins) rows through indexes and sees every local commit, so
    * `cursor` may be ahead of the canonical durable cursor. The empty cursor reads an empty log; a
    * cursor this store does not hold is corrupted state and raises.
    */
  private[marcel] def readRecordHistory[E](
      entityDef: EntityDef[E],
      ref: RefTo[E],
      cursor: EventId
  ): IO[List[Event]]

  /** The events of the transaction that accepted the command `id`, in log order. Reads through
    * indexes and sees every local commit, published or not.
    */
  private[marcel] def readCommand(id: ClientReqId): IO[Option[List[Event]]]

  /** The seq of the event `cursor`, 0 for the start of the log, or None for one it does not hold.
    */
  private[marcel] def positionOf(cursor: EventId): IO[Option[Long]]

  /** The events that wrote `row` after `afterSeq`, up to and including `lastSeq`, in log order. */
  private[marcel] def rowWrites(row: RowKey, afterSeq: Long, lastSeq: Long): IO[List[Event]]

  /** The transactions that accepted any of the commands `ids`. */
  private[marcel] def transactionsOf(ids: List[ClientReqId]): IO[Set[TxnId]]

  /** The writes, by seq, to the `limit` rows last deleted after `afterSeq`. */
  private[marcel] def writesToDeleted(
      entity: EntityName,
      afterSeq: Long,
      limit: Int
  ): IO[List[(Long, Event)]]

  private[marcel] def eventCount: IO[Long]

  /** The first `limit` events after `afterSeq`, in log order; empty past the end of the log. */
  private[marcel] def readPage(afterSeq: Long, limit: Int): IO[List[(Long, Event)]]

  /** Bounded operator read, clamped to the supplied durable cursor. Filtered reads are oldest
    * first; an unfiltered tail is newest first and honors `beforeSeq`.
    */
  private[marcel] def readAdminPage(
      durableCursor: EventId,
      query: Runtime.OperatorEventLogQuery
  ): IO[List[(Long, Event)]]

  /** Replaces what the store holds after `seq` with `events`, the canonical log from there on, in
    * one transaction that stays open while the stream runs. If the stream fails or is canceled, the
    * store keeps its old events. `seq` has no gaps, so the next append continues the global seq.
    */
  def replaceAfter(seq: Long, events: Stream[IO, Event]): IO[Unit]

  /** The tables of current state kept in this store's file, beside the log. */
  private[marcel] def entityTables(tables: EntityTables): EntityTableRepo

  private[marcel] def tableReads: TableReads

/** The store's log for positioned dbs. Blocks the calling thread. */
private[marcel] final class EventStoreLog(
    store: EventStore,
    migrations: MigrationRegistry,
    dispatcher: Dispatcher[IO]
) extends CommittedLog:
  def history[E](entityDef: EntityDef[E], ref: RefTo[E], cursor: EventId)(using
      HasHistory[E]
  ): Either[HistoryReadFailure, List[HistoryEntry[E]]] =
    // History folds with the same migration registry as replay.
    Either
      .catchNonFatal(dispatcher.unsafeRunSync(store.readRecordHistory(entityDef, ref, cursor)))
      .leftMap(HistoryReadFailure.Unreadable(_))
      .flatMap(
        EntityHistory.of(entityDef, ref, _, migrations).leftMap(HistoryReadFailure.Corrupted(_))
      )

object EventStore:

  /** Store-format version stamped into the SQLite header (`PRAGMA user_version`). Bump when the
    * layout changes (snapshot table, traces, generated columns) or when an event is encoded another
    * way, since queries find rows by JSON path, and migrate in [[open]].
    */
  private[marcel] val FormatVersion = 1

  private[marcel] val ReplayPageSize = 1_000

  def open(path: Path): Resource[IO, EventStore] =
    for
      writer <- connection(path, readOnly = false)
      _ <- Resource.eval(IO.blocking(initSchema(writer)))
      reader <- connection(path, readOnly = true)
      historyReader <- connection(path, readOnly = true)
      // Command lookups run under the runtime's writer lock.
      commandReader <- connection(path, readOnly = true)
      tableWriter <- connection(path, readOnly = false)
      _ <- Resource.eval(IO.blocking(prepareTableWriter(tableWriter)))
      pooledReads <- TableReads.pooled(() => openConnection(path, readOnly = true))
      writeMutex <- Resource.eval(Mutex[IO])
      readMutex <- Resource.eval(Mutex[IO])
      historyMutex <- Resource.eval(Mutex[IO])
      commandMutex <- Resource.eval(Mutex[IO])
    yield new EventStore:

      private[marcel] def tableReads: TableReads = pooledReads

      private[marcel] def entityTables(tables: EntityTables): EntityTableRepo =
        EntityTableRepo.over(tables, tableWriter, writeMutex)

      private[marcel] def positionOf(cursor: EventId): IO[Option[Long]] =
        if cursor == EventId.logStart then IO.pure(Some(0L))
        else readMutex.lock.surround(IO.blocking(seqOf(reader, cursor)))

      private[marcel] def rowWrites(
          row: RowKey,
          afterSeq: Long,
          lastSeq: Long
      ): IO[List[Event]] =
        historyMutex.lock.surround(
          IO.blocking(rowsOf(historyReader, row, afterSeq, lastSeq).sortBy(_.seq).map(_.event))
        )

      private[marcel] def transactionsOf(ids: List[ClientReqId]): IO[Set[TxnId]] =
        commandMutex.lock.surround(
          IO.blocking {
            Using.resource(commandReader.prepareStatement(TransactionsSql)) { statement =>
              statement.setString(1, ids.map(_.value).asJson.noSpaces)
              val rows = statement.executeQuery()
              Iterator.continually(rows).takeWhile(_.next()).map(_.getString(1)).map(TxnId(_)).toSet
            }
          }
        )

      private[marcel] def writesToDeleted(
          entity: EntityName,
          afterSeq: Long,
          limit: Int
      ): IO[List[(Long, Event)]] =
        historyMutex.lock.surround {
          IO.blocking {
            selectRows(historyReader, WritesToDeletedSql) { statement =>
              statement.setString(1, entity.value)
              statement.setLong(2, afterSeq)
              statement.setInt(3, limit)
            }.map(row => row.seq -> row.event)
          }
        }

      private[marcel] def eventCount: IO[Long] =
        readMutex.lock.surround(IO.blocking(EntityTableRepo.eventCount(reader)))

      def readAll: IO[List[Event]] =
        readMutex.lock
          .surround {
            IO.blocking {
              selectRows(reader, "SELECT seq, payload FROM events ORDER BY seq")(_ => ())
                .map(_.event)
            }
          }
          .flatTap(events => IO.println(s"[storage] readAll path=$path events=${events.size}"))

      def append(events: List[Event]): IO[Option[(Long, Long)]] =
        if events.isEmpty then IO.pure(Option.empty[(Long, Long)])
        else
          writeMutex.lock.surround {
            IO.println(s"[storage] append path=$path events=${events.size}") *>
              IO.blocking {
                // INSERT ... RETURNING seq per row: read each assigned rowid back from the insert
                // rather than deriving it from last_insert_rowid(), which is connection-scoped and
                // would race a second appender. The write lock + single writer connection serialize
                // appenders and the table is INSERT-only, so one batch's seqs are gap-free and
                // contiguous (firstSeq..lastSeq); a rolled-back batch consumes none.
                val st = writer.prepareStatement(
                  "INSERT INTO events (id, payload) VALUES (?, ?) RETURNING seq"
                )
                try
                  val seqs = List.newBuilder[Long]
                  events.foreach { ev =>
                    st.setString(1, ev.envelope.id.value)
                    st.setString(2, ev.asJson.noSpaces)
                    val rs = st.executeQuery()
                    try if rs.next() then seqs += rs.getLong(1)
                    finally rs.close()
                  }
                  writer.commit()
                  val assigned = seqs.result()
                  // RETURNING must yield exactly one seq per inserted row. A short or empty result
                  // (a JDBC driver not forwarding RETURNING, or a partial population) would
                  // otherwise crash on head/last or hand back wrong firstSeq/lastSeq bounds — fail
                  // loudly with an actionable message instead.
                  if assigned.size != events.size then
                    throw new IllegalStateException(
                      s"INSERT ... RETURNING seq returned ${assigned.size} seqs for a " +
                        s"${events.size}-event batch — the SQLite JDBC driver may not be " +
                        "forwarding RETURNING results"
                    )
                  Some((assigned.head, assigned.last))
                catch
                  case e: Throwable =>
                    // If rollback itself throws (connection invalidated, I/O error) the original
                    // `e` is the real cause — keep it as primary, attach the rollback failure.
                    try writer.rollback()
                    catch case re: Throwable => e.addSuppressed(re)
                    throw e
                finally st.close()
              }
          }

      def replaceAfter(seq: Long, events: Stream[IO, Event]): IO[Unit] =
        val replace =
          for
            _ <- IO.blocking(deleteRowsAfter(writer, seq))
            count <- events.chunks
              .evalMap(chunk => IO.blocking(insertRows(writer, chunk)).as(chunk.size.toLong))
              .compile
              .foldMonoid
            _ <- IO.blocking(writer.commit())
          yield count
        writeMutex.lock.surround {
          replace
            .guaranteeCase {
              case Outcome.Succeeded(_) => IO.unit
              case Outcome.Errored(_) | Outcome.Canceled() => IO.blocking(writer.rollback())
            }
            .flatMap(count =>
              IO.println(s"[storage] replaceAfter path=$path seq=$seq events=$count")
            )
        }

      def eventsSince(cursor: EventId): IO[Option[List[Event]]] =
        if cursor.value.isEmpty then IO.pure(None)
        else
          readMutex.lock.surround {
            IO.blocking {
              seqOf(reader, cursor).map { seq =>
                selectRows(reader, "SELECT seq, payload FROM events WHERE seq > ? ORDER BY seq")(
                  _.setLong(1, seq)
                ).map(_.event)
              }
            }
          }

      private[marcel] def readRecordHistory[E](
          entityDef: EntityDef[E],
          ref: RefTo[E],
          cursor: EventId
      ): IO[List[Event]] =
        if cursor.value.isEmpty then IO.pure(Nil)
        else
          historyMutex.lock.surround {
            IO.blocking {
              val cursorSeq = seqOf(historyReader, cursor).getOrElse(
                throw new IllegalStateException(
                  s"history cursor ${cursor.value} is not in the event store at $path"
                )
              )
              val record = RowKey(entityDef.name, ref.toRef)
              val recordRows = rowsOf(historyReader, record, afterSeq = 0L, cursorSeq)
              val selection = EntityHistory.rows(entityDef, ref, recordRows.map(_.event))
              val originRows = selectRows(historyReader, OriginRowsSql) { statement =>
                statement.setLong(1, cursorSeq)
                statement.setString(2, selection.causes.map(_.value).asJson.noSpaces)
                statement.setString(3, selection.migrationTxns.map(_.value).asJson.noSpaces)
              }
              (recordRows ++ originRows)
                .distinctBy(_.seq)
                .sortBy(_.seq)
                .map(_.event)
                .filter(selection.selects)
            }
          }

      private[marcel] def readCommand(id: ClientReqId): IO[Option[List[Event]]] =
        commandMutex.lock.surround {
          IO.blocking {
            val rows = selectRows(commandReader, CommandRowsSql)(_.setString(1, id.value))
            Option.when(rows.nonEmpty)(rows.map(_.event))
          }
        }

      private[marcel] def readPage(afterSeq: Long, limit: Int): IO[List[(Long, Event)]] =
        historyMutex.lock.surround {
          IO.blocking {
            selectRows(
              historyReader,
              "SELECT seq, payload FROM events WHERE seq > ? ORDER BY seq LIMIT ?"
            ) { statement =>
              statement.setLong(1, afterSeq)
              statement.setInt(2, limit)
            }.map(row => row.seq -> row.event)
          }
        }

      private[marcel] def readAdminPage(
          durableCursor: EventId,
          query: Runtime.OperatorEventLogQuery
      ): IO[List[(Long, Event)]] =
        if durableCursor.value.isEmpty then IO.pure(Nil)
        else
          readMutex.lock.surround {
            IO.blocking {
              val (filterSql, stringValues, seqValue, order) = query.filter match
                case Runtime.OperatorEventFilter.Transaction(value) =>
                  ("AND json_extract(payload, '$.txn') = ?", List(value), Option.empty[Long], "ASC")
                case Runtime.OperatorEventFilter.EntityInstance(entity, ref) =>
                  (
                    "AND json_extract(payload, '$.entity') = ? AND json_extract(payload, '$.ref') = ?",
                    List(entity, ref),
                    Option.empty[Long],
                    "ASC"
                  )
                case Runtime.OperatorEventFilter.NoMatches =>
                  ("AND 0", Nil, Option.empty[Long], "ASC")
                case Runtime.OperatorEventFilter.Tail(beforeSeq) =>
                  (beforeSeq.fold("")(_ => "AND seq < ?"), Nil, beforeSeq, "DESC")
              val sql = s"SELECT seq, payload FROM events WHERE seq <= " +
                "(SELECT seq FROM events WHERE id = ?) " +
                s"$filterSql ORDER BY seq $order LIMIT ?"
              selectRows(reader, sql) { statement =>
                statement.setString(1, durableCursor.value)
                stringValues.zipWithIndex.foreach { case (value, index) =>
                  statement.setString(index + 2, value)
                }
                seqValue.foreach(statement.setLong(stringValues.size + 2, _))
                val valueCount = stringValues.size + seqValue.size
                statement.setInt(valueCount + 2, query.limit)
              }.map(row => row.seq -> row.event)
            }
          }

  /** Test/tooling convenience: open, read everything, close. The runtime holds a long-lived store
    * instead — do not use this on a hot path.
    */
  def readAll(path: Path): IO[List[Event]] =
    open(path).use(_.readAll)

  /** Test/tooling convenience: open, append one batch, close. */
  def appendTo(path: Path)(events: List[Event]): IO[Unit] =
    open(path).use(_.append(events).void)

  /** Test/tooling convenience: the raw persisted JSON payloads, in commit order. Lets callers
    * assert on exactly what was stored without a decode/re-encode round trip. Opens a writer
    * connection and runs `initSchema` (idempotent) so a path never written returns an empty list
    * rather than a "no such table" error.
    */
  def readAllPayloads(path: Path): IO[List[String]] =
    connection(path, readOnly = false).use { conn =>
      IO.blocking {
        initSchema(conn)
        val st = conn.createStatement()
        try
          val rs = st.executeQuery(
            "SELECT payload FROM events ORDER BY seq"
          )
          val buf = List.newBuilder[String]
          while rs.next() do buf += rs.getString(1)
          buf.result()
        finally st.close()
      }
    }

  private final case class StoredRow(seq: Long, event: Event)

  private val RequestedJobRow = "json_extract(payload, '$.kind') = 'job.requested'"
  private val MigrationRecordRow =
    "json_extract(payload, '$.entity') = '" + HistoryLog.MigrationRecordDef.name.value + "'"

  private val DeletionRow = "json_extract(payload, '$.kind') = 'entity.deleted'"

  private[marcel] val WritesToDeletedSql =
    s"""SELECT seq, payload FROM events
      |WHERE json_extract(payload, '$$.entity') = ?1
      |  AND json_extract(payload, '$$.kind') IN ('entity.created', 'field.updated')
      |  AND json_extract(payload, '$$.ref') IN (
      |    SELECT json_extract(payload, '$$.ref') FROM events
      |    WHERE $DeletionRow AND json_extract(payload, '$$.entity') = ?1 AND seq > ?2
      |    ORDER BY seq DESC LIMIT ?3
      |  )""".stripMargin

  private[marcel] val RecordRowsSql =
    """SELECT seq, payload FROM events WHERE seq > ?1 AND seq <= ?2 AND (
      |  (json_extract(payload, '$.entity') = ?3 AND json_extract(payload, '$.ref') = ?4)
      |  OR json_extract(payload, '$.userId') = ?5
      |)""".stripMargin

  private def rowsOf(
      connection: Connection,
      row: RowKey,
      afterSeq: Long,
      lastSeq: Long
  ): List[StoredRow] =
    selectRows(connection, RecordRowsSql) { statement =>
      statement.setLong(1, afterSeq)
      statement.setLong(2, lastSeq)
      statement.setString(3, row.entity.value)
      statement.setString(4, row.ref.value)
      statement.setString(5, Option.when(row.entity == Projection.UserEntity)(row.ref.value).orNull)
    }

  // INDEXED BY: unhinted, SQLite looks migration rows up by entity alone.
  private[marcel] val OriginRowsSql =
    s"""SELECT seq, payload FROM events WHERE seq <= ?1 AND (
      |  id IN (SELECT value FROM json_each(?2))
      |  OR (
      |    $RequestedJobRow
      |    AND json_extract(payload, '$$.trackedJobId') IN (SELECT value FROM json_each(?2))
      |  )
      |)
      |UNION ALL
      |SELECT seq, payload FROM events INDEXED BY idx_events_migration_txn
      |WHERE seq <= ?1 AND $MigrationRecordRow
      |  AND json_extract(payload, '$$.txn') IN (SELECT value FROM json_each(?3))""".stripMargin

  private[marcel] val CommandRowsSql =
    """SELECT seq, payload FROM events WHERE json_extract(payload, '$.txn') = (
      |  SELECT json_extract(payload, '$.txn') FROM events
      |  WHERE json_extract(payload, '$.clientReqId') = ?1 ORDER BY seq DESC LIMIT 1
      |) ORDER BY seq""".stripMargin

  private[marcel] val TransactionsSql =
    """SELECT DISTINCT json_extract(payload, '$.txn') FROM events
      |WHERE json_extract(payload, '$.clientReqId') IN (SELECT value FROM json_each(?1))""".stripMargin

  private[store] def seqOf(connection: Connection, id: EventId): Option[Long] =
    val statement = connection.prepareStatement("SELECT seq FROM events WHERE id = ?")
    try
      statement.setString(1, id.value)
      val rows = statement.executeQuery()
      if rows.next() then Some(rows.getLong(1)) else None
    finally statement.close()

  private def selectRows(connection: Connection, sql: String)(
      bind: PreparedStatement => Unit
  ): List[StoredRow] =
    val statement = connection.prepareStatement(sql)
    try
      bind(statement)
      val rows = statement.executeQuery()
      val result = List.newBuilder[StoredRow]
      while rows.next() do result += StoredRow(rows.getLong(1), decodePayload(rows.getString(2)))
      result.result()
    finally statement.close()

  private def deleteRowsAfter(connection: Connection, seq: Long): Unit =
    val statement = connection.createStatement()
    // Without WHERE, SQLite drops the rows at once instead of one by one.
    val tail = if seq > 0L then s" WHERE seq > $seq" else ""
    try statement.executeUpdate(s"DELETE FROM events$tail"): Unit
    finally statement.close()

  private def insertRows(connection: Connection, events: Chunk[Event]): Unit =
    val insert = connection.prepareStatement("INSERT INTO events (id, payload) VALUES (?, ?)")
    try
      events.foreach { event =>
        insert.setString(1, event.envelope.id.value)
        insert.setString(2, event.asJson.noSpaces)
        insert.executeUpdate(): Unit
      }
    finally insert.close()

  private def decodePayload(payload: String): Event =
    decode[Event](payload) match
      case Right(ev) => ev
      // A row that does not decode is mid-store corruption (or a codec regression) — throw, don't
      // paper over. Same posture the JSONL reader took for newline-terminated lines.
      case Left(err) => throw new RuntimeException(s"corrupted event row: $err — $payload")

  private def connection(path: Path, readOnly: Boolean): Resource[IO, Connection] =
    Resource.make(
      IO.blocking {
        Option(path.getParent).foreach(JFiles.createDirectories(_))
        openConnection(path, readOnly)
      }
    )(conn => IO.blocking(conn.close()))

  private def openConnection(path: Path, readOnly: Boolean): Connection =
    val conn = DriverManager.getConnection(s"jdbc:sqlite:$path")
    val st = conn.createStatement()
    try
      // Set by each connection, so that none depends on which one opened first.
      st.execute("PRAGMA journal_mode=WAL")
      // A test helper may append while a runtime holds its own store open.
      st.execute("PRAGMA busy_timeout=5000")
      if readOnly then st.execute("PRAGMA query_only=ON")
      else
        // Each acknowledged transaction must survive a crash.
        st.execute("PRAGMA synchronous=FULL")
    finally st.close()
    conn

  // The log can rebuild the tables, so their commits skip the fsync.
  private def prepareTableWriter(connection: Connection): Unit =
    val statement = connection.createStatement()
    try statement.execute("PRAGMA synchronous=NORMAL"): Unit
    finally statement.close()
    connection.setAutoCommit(false)

  /** The [[FormatVersion]] that wrote this store, 0 for a new file. */
  private[store] def formatOf(connection: Connection): Int =
    Using.resource(connection.createStatement())(
      _.executeQuery("PRAGMA user_version").getInt(1)
    )

  private def initSchema(connection: Connection): Unit =
    val statement = connection.createStatement()
    try
      // Read the format stamp BEFORE touching anything, so we never silently overwrite a store
      // written by a different build. Fresh databases report 0.
      val currentVersion = formatOf(connection)
      if currentVersion > FormatVersion then
        throw new IllegalStateException(
          s"event store is at format version $currentVersion but this build only supports up to " +
            s"$FormatVersion — upgrade the framework (the log is never auto-downgraded)"
        )
      if currentVersion != 0 && currentVersion < FormatVersion then
        // Dormant today (FormatVersion == 1, so the only prior value is 0 = fresh). When the
        // layout changes, bump FormatVersion AND replace this throw with the actual in-place
        // migration from `currentVersion` to `FormatVersion` before the stamp below.
        throw new IllegalStateException(
          s"event store migration required: found version $currentVersion, need $FormatVersion " +
            "(no migration is implemented for this build)"
        )
      statement.execute(
        """CREATE TABLE IF NOT EXISTS events (
          |  seq     INTEGER PRIMARY KEY,
          |  id      TEXT    NOT NULL UNIQUE,
          |  payload TEXT    NOT NULL
          |) STRICT""".stripMargin
      )
      // Adding an index needs no FormatVersion bump.
      statement.execute(
        "CREATE INDEX IF NOT EXISTS idx_events_txn ON events(json_extract(payload, '$.txn'))"
      )
      statement.execute(
        "CREATE INDEX IF NOT EXISTS idx_events_entity_ref " +
          "ON events(json_extract(payload, '$.entity'), json_extract(payload, '$.ref'))"
      )
      statement.execute(
        "CREATE INDEX IF NOT EXISTS idx_events_user_id ON events(json_extract(payload, '$.userId')) " +
          "WHERE json_extract(payload, '$.userId') IS NOT NULL"
      )
      statement.execute(
        "CREATE INDEX IF NOT EXISTS idx_events_client_req_id " +
          "ON events(json_extract(payload, '$.clientReqId')) " +
          "WHERE json_extract(payload, '$.clientReqId') IS NOT NULL"
      )
      statement.execute(
        "CREATE INDEX IF NOT EXISTS idx_events_requested_job " +
          "ON events(json_extract(payload, '$.trackedJobId')) " +
          s"WHERE $RequestedJobRow"
      )
      statement.execute(
        "CREATE INDEX IF NOT EXISTS idx_events_migration_txn " +
          s"ON events(json_extract(payload, '$$.txn')) WHERE $MigrationRecordRow"
      )
      statement.execute(
        "CREATE INDEX IF NOT EXISTS idx_events_deleted_entity " +
          s"ON events(json_extract(payload, '$$.entity')) WHERE $DeletionRow"
      )
      // Stamp only a fresh DB; re-stamping an already-current store is a redundant write.
      if currentVersion == 0 then statement.execute(s"PRAGMA user_version=$FormatVersion"): Unit
    finally statement.close()
    // Schema DDL ran in autocommit; from here on the writer connection is transactional —
    // `append` commits explicitly, one transaction per batch.
    connection.setAutoCommit(false)
