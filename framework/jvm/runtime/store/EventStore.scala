package marcel.runtime.store

import marcel.runtime.*
import marcel.runtime.db.{
  EntityTableRepo,
  EntityTables,
  EventBlockRepo,
  EventCbor,
  EventKey,
  StoredEvent,
  TableReads
}

import cats.effect.std.{Dispatcher, Mutex}
import cats.effect.{IO, Outcome, Resource}
import cats.syntax.either.*
import fs2.Stream
import io.circe.syntax.*
import marcel.core.*
import marcel.evolution.*
import marcel.policy.RowKey
import marcel.read.*
import marcel.codec.Codecs.given
import marcel.codec.JsonNesting
import marcel.write.Projection

import java.nio.file.{Files as JFiles, Path}
import java.sql.{Connection, DriverManager}

/** Per-app event store backed by a single SQLite file (`data/app.db`).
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
    * batch. The range is gap-free because a single writer holds the write lock; the log in S3 holds
    * the batch at the same seqs.
    */
  def append(events: List[Event]): IO[Option[(Long, Long)]]

  /** Events strictly after `cursor`, in commit order. `None` when the cursor is unknown to this
    * store (client of a recreated app, or the empty boot cursor) — callers fall back to a full
    * snapshot.
    */
  def eventsSince(cursor: EventId): IO[Option[List[Event]]]

  /** Exactly the events `EntityHistory.rows(entityDef, ref, log).selects` selects from the log up
    * to and including `cursor`, in log order: the input `EntityHistory.of` needs for the record.
    * Reads O(record events + their origins) blocks through indexes and sees every local commit, so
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

  /** At most `limit` distinct ids of logged commands, in an order of the store's own: those after
    * `previous`, or the first ones for None. Reads no event.
    */
  private[marcel] def commandIdsAfter(
      previous: Option[ClientReqId],
      limit: Int
  ): IO[List[ClientReqId]]

  /** The seq of the event `cursor`, 0 for the start of the log, or None for one it does not hold.
    */
  private[marcel] def positionOf(cursor: EventId): IO[Option[Long]]

  /** What wrote `row` after `afterSeq` and up to `lastSeq`, in log order. */
  private[marcel] def rowWrites(row: RowKey, afterSeq: Long, lastSeq: Long): IO[List[Event]]

  /** The transaction of each of the commands `ids` that the log holds. */
  private[marcel] def transactionsOf(ids: List[ClientReqId]): IO[Map[ClientReqId, TxnId]]

  /** The writes, by seq, to the first `limit` rows deleted after `afterSeq`. */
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

  private[marcel] val ReplayPageSize = 1_000

  private[marcel] val MaxLevels = EventCbor.MaxLevels

  /** Whether [[EventStore.append]] can store `event`. It raises on one nested deeper than
    * `MaxLevels`.
    */
  private[marcel] def canHold(event: Event): Boolean =
    JsonNesting.isWithin(event.asJson, MaxLevels)

  def open(path: Path): Resource[IO, EventStore] =
    for
      writer <- connection(path, readOnly = false)
      _ <- Resource.eval(IO.blocking(prepareLog(writer, path)))
      logWriter <- blocksIn(writer)
      reader <- connection(path, readOnly = true).flatMap(blocksIn)
      historyReader <- connection(path, readOnly = true).flatMap(blocksIn)
      // Command lookups run under the runtime's writer lock.
      commandReader <- connection(path, readOnly = true).flatMap(blocksIn)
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
        else readMutex.lock.surround(IO.blocking(reader.seqOf(cursor)))

      private[marcel] def rowWrites(
          row: RowKey,
          afterSeq: Long,
          lastSeq: Long
      ): IO[List[Event]] =
        historyMutex.lock.surround {
          IO.blocking(
            historyReader.having(EventKey.Record(row.ref), afterSeq)(
              _.takeWhile(_.seq <= lastSeq).map(eventOf).filter(writes(row, _)).toList
            )
          )
        }

      private[marcel] def transactionsOf(ids: List[ClientReqId]): IO[Map[ClientReqId, TxnId]] =
        commandMutex.lock.surround {
          IO.blocking(
            commandReader.havingAny(ids = Nil, keys = ids.map(EventKey.ClientRequest(_)))(
              _.map(eventOf)
                .collect {
                  case event: Event.CommandInvoked => event.clientReqId -> event.envelope.txn
                  case event: Event.CommandRejected => event.clientReqId -> event.envelope.txn
                }
                .toMap
            )
          )
        }

      private[marcel] def writesToDeleted(
          entity: EntityName,
          afterSeq: Long,
          limit: Int
      ): IO[List[(Long, Event)]] =
        historyMutex.lock.surround {
          IO.blocking {
            val deleted = historyReader.having(EventKey.Deletion(entity), afterSeq)(
              _.take(limit).map(eventOf(_).refOf).toSet
            )
            historyReader.havingAny(ids = Nil, keys = deleted.map(EventKey.Record(_)))(
              _.map(placedEvent)
                .filter {
                  case (_, _: Event.EntityDeleted) => false
                  case (_, event) => entityOf(event).contains(entity)
                }
                .toList
            )
          }
        }

      private[marcel] def eventCount: IO[Long] =
        readMutex.lock.surround(IO.blocking(reader.lastSeq))

      def readAll: IO[List[Event]] =
        readMutex.lock
          .surround {
            IO.blocking(reader.after(0L)(_.map(eventOf).toList))
          }
          .flatTap(events =>
            MarcelLog.untagged(s"[storage] readAll path=$path events=${events.size}")
          )

      def append(events: List[Event]): IO[Option[(Long, Long)]] =
        if events.isEmpty then IO.pure(Option.empty[(Long, Long)])
        else
          writeMutex.lock.surround {
            MarcelLog.untagged(s"[storage] append path=$path events=${events.size}") *>
              IO.blocking {
                try
                  logWriter.append(events.map(_.asJson))
                  val last = logWriter.lastSeq
                  logWriter.commit()
                  Some((last - events.size + 1, last))
                catch
                  case e: Throwable =>
                    // If rollback itself throws (connection invalidated, I/O error) the original
                    // `e` is the real cause — keep it as primary, attach the rollback failure.
                    try logWriter.rollback()
                    catch case re: Throwable => e.addSuppressed(re)
                    throw e
              }
          }

      def replaceAfter(seq: Long, events: Stream[IO, Event]): IO[Unit] =
        val replace =
          for
            _ <- IO.blocking(logWriter.truncateAfter(seq))
            count <- events.chunks
              .evalMap(chunk =>
                IO.blocking(logWriter.append(chunk.map(_.asJson).toList)).as(chunk.size.toLong)
              )
              .compile
              .foldMonoid
            _ <- IO.blocking(logWriter.commit())
          yield count
        writeMutex.lock.surround {
          replace
            .guaranteeCase {
              case Outcome.Succeeded(_) => IO.unit
              case Outcome.Errored(_) | Outcome.Canceled() => IO.blocking(logWriter.rollback())
            }
            .flatMap(count =>
              MarcelLog.untagged(s"[storage] replaceAfter path=$path seq=$seq events=$count")
            )
        }

      def eventsSince(cursor: EventId): IO[Option[List[Event]]] =
        if cursor.value.isEmpty then IO.pure(None)
        else
          readMutex.lock.surround {
            IO.blocking {
              reader.seqOf(cursor).map(reader.after(_)(_.map(eventOf).toList))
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
              val cursorSeq = historyReader
                .seqOf(cursor)
                .getOrElse(
                  throw new IllegalStateException(
                    s"history cursor ${cursor.value} is not in the event store at $path"
                  )
                )
              def upToCursor(events: Iterator[StoredEvent]): Vector[(Long, Event)] =
                events.takeWhile(_.seq <= cursorSeq).map(placedEvent).toVector
              val own = historyReader.having(EventKey.Record(ref.toRef))(upToCursor)
              val selection = EntityHistory.rows(entityDef, ref, own.map(_._2).toList)
              val origins = historyReader.havingAny(
                ids = selection.causes.map(cause => EventId(cause.value)),
                keys = selection.causes.map(cause => EventKey.RequestedJob(RefTo(cause.value))) ++
                  selection.migrationTxns.map(EventKey.Migration(_))
              )(upToCursor)
              (own ++ origins)
                .distinctBy(_._1)
                .sortBy(_._1)
                .map(_._2)
                .filter(selection.selects)
                .toList
            }
          }

      private[marcel] def readCommand(id: ClientReqId): IO[Option[List[Event]]] =
        commandMutex.lock.surround {
          IO.blocking {
            commandReader
              .having(EventKey.ClientRequest(id))(_.map(eventOf).toVector.lastOption)
              .map(accepted =>
                commandReader
                  .having(EventKey.Transaction(accepted.envelope.txn))(_.map(eventOf).toList)
              )
          }
        }

      private[marcel] def commandIdsAfter(
          previous: Option[ClientReqId],
          limit: Int
      ): IO[List[ClientReqId]] =
        commandMutex.lock.surround {
          IO.blocking(commandReader.clientRequestsAfter(previous, limit))
        }

      private[marcel] def readPage(afterSeq: Long, limit: Int): IO[List[(Long, Event)]] =
        historyMutex.lock.surround {
          IO.blocking(historyReader.after(afterSeq)(_.take(limit).map(placedEvent).toList))
        }

      private[marcel] def readAdminPage(
          durableCursor: EventId,
          query: Runtime.OperatorEventLogQuery
      ): IO[List[(Long, Event)]] =
        if durableCursor.value.isEmpty then IO.pure(Nil)
        else
          readMutex.lock.surround {
            IO.blocking {
              val lastSeq = reader.seqOf(durableCursor).getOrElse(0L)
              def oldestFirst(key: EventKey)(isMatch: Event => Boolean): List[(Long, Event)] =
                reader.having(key)(
                  _.takeWhile(_.seq <= lastSeq)
                    .map(placedEvent)
                    .filter((_, event) => isMatch(event))
                    .take(query.limit)
                    .toList
                )
              query.filter match
                case Runtime.OperatorEventFilter.Transaction(txn) =>
                  oldestFirst(EventKey.Transaction(TxnId(txn)))(_ => true)
                case Runtime.OperatorEventFilter.EntityInstance(entity, ref) =>
                  oldestFirst(EventKey.Record(Ref(ref)))(entityOf(_).exists(_.value == entity))
                case Runtime.OperatorEventFilter.NoMatches => Nil
                case Runtime.OperatorEventFilter.Tail(beforeSeq) =>
                  val newest = beforeSeq.fold(lastSeq)(before => lastSeq.min(before - 1))
                  reader.backFrom(newest)(_.take(query.limit).map(placedEvent).toList)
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

  /** Test/tooling convenience: the stored events as JSON, in commit order. Prepares the file first,
    * so a path never written gives an empty list.
    */
  def readAllPayloads(path: Path): IO[List[String]] =
    connection(path, readOnly = false)
      .evalTap(conn => IO.blocking(prepareLog(conn, path)))
      .flatMap(blocksIn)
      .use(log => IO.blocking(log.after(0L)(_.map(_.json.noSpaces).toList)))

  private def entityOf(event: Event): Option[EntityName] = event match
    case Event.EntityCreated(_, entity, _, _, _) => Some(entity)
    case Event.FieldUpdated(_, entity, _, _, _, _) => Some(entity)
    case Event.EntityDeleted(_, entity, _, _) => Some(entity)
    case _ => None

  // The log changes a user's scopes outside the entity events.
  private def writes(row: RowKey, event: Event): Boolean =
    entityOf(event).fold(row.entity == Projection.UserEntity)(_ == row.entity)

  private def placedEvent(stored: StoredEvent): (Long, Event) = stored.seq -> eventOf(stored)

  private def eventOf(stored: StoredEvent): Event =
    stored.json.as[Event] match
      case Right(event) => event
      // A corrupt log or a codec regression: stop, never skip the event.
      case Left(error) =>
        throw new RuntimeException(s"corrupted event row: $error — ${stored.json.noSpaces}")

  private def blocksIn(connection: Connection): Resource[IO, EventBlockRepo] =
    Resource.fromAutoCloseable(IO(EventBlockRepo(connection)))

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

  // DDL runs in autocommit; from here on each batch commits explicitly.
  private def prepareLog(connection: Connection, path: Path): Unit =
    EventStoreFormat.prepare(connection, path)
    connection.setAutoCommit(false)
