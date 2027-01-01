package marcel.test

import marcel.core.*
import marcel.runtime.Runtime
import marcel.runtime.db.{EntityTableRepo, EntityTables, TableReads}
import marcel.runtime.store.EventStore

import cats.effect.IO
import fs2.Stream

/** `store`, for a test that overrides some of it. */
private[test] open class DelegatingEventStore(store: EventStore) extends EventStore:
  def readAll: IO[List[Event]] = store.readAll
  def append(events: List[Event]): IO[Option[(Long, Long)]] = store.append(events)
  def eventsSince(cursor: EventId): IO[Option[List[Event]]] = store.eventsSince(cursor)
  private[marcel] def readRecordHistory[E](
      entityDef: EntityDef[E],
      ref: RefTo[E],
      cursor: EventId
  ): IO[List[Event]] = store.readRecordHistory(entityDef, ref, cursor)
  private[marcel] def readCommand(id: ClientReqId): IO[Option[List[Event]]] = store.readCommand(id)
  private[marcel] def commandIdsAfter(
      previous: Option[ClientReqId],
      limit: Int
  ): IO[List[ClientReqId]] = store.commandIdsAfter(previous, limit)
  private[marcel] def positionOf(cursor: EventId): IO[Option[Long]] = store.positionOf(cursor)
  private[marcel] def eventCount: IO[Long] = store.eventCount
  private[marcel] def readPage(afterSeq: Long, limit: Int): IO[List[(Long, Event)]] =
    store.readPage(afterSeq, limit)
  private[marcel] def readAdminPage(
      durableCursor: EventId,
      query: Runtime.OperatorEventLogQuery
  ): IO[List[(Long, Event)]] = store.readAdminPage(durableCursor, query)
  def replaceAfter(seq: Long, events: Stream[IO, Event]): IO[Unit] =
    store.replaceAfter(seq, events)
  private[marcel] def entityTables(tables: EntityTables): EntityTableRepo =
    store.entityTables(tables)
  private[marcel] def tableReads: TableReads = store.tableReads
