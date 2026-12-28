package marcel.runtime

import marcel.core.*
import marcel.evolution.MigrationRegistry
import marcel.policy.RowKey
import marcel.read.CommittedState
import marcel.runtime.db.{EntityTableRepo, StoredEntities}
import marcel.runtime.store.EventStore
import marcel.write.Projection

import cats.effect.IO

/** The state after the whole log, and how the tables that hold it got there. */
private[marcel] final case class ReplayedLog(
    state: CommittedState,
    eventCount: Long,
    start: ReplayedLog.Start
)

private[marcel] object ReplayedLog:
  enum Start:
    case AtTables(cursor: EventId)

    /** `refusal` is why the tables could not follow the log, when they were tried. */
    case AtLogStart(refusal: Option[Throwable])

  /** Brings the tables to the end of the log. It holds one page of events, and the rows of entities
    * without a table of their own, in memory.
    */
  def intoTables(
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry,
      store: EventStore,
      tables: EntityTableRepo,
      entities: StoredEntities
  ): IO[ReplayedLog] =
    def followFrom(cursor: EventId): IO[CommittedState] =
      for
        position <- store.positionOf(cursor)
        seq <- IO.fromOption(position)(
          IllegalStateException(s"event '${cursor.value}' disappeared from the log")
        )
        rows <- IO.blocking(entities.open())
        state <- followPages(seq, CommittedState(rows, cursor, None))
        _ <- tables.addIndexes
      yield state

    def followPages(seq: Long, state: CommittedState): IO[CommittedState] =
      store.readPage(seq, EventStore.ReplayPageSize).flatMap { page =>
        page.lastOption match
          case None => IO.pure(state)
          case Some((lastSeq, _)) =>
            val events = page.map(_._2)
            IO.blocking(Projection.projectFrom(state.rows, events, defs, migrations))
              .flatMap(rows => save(state, state.advance(rows, events), events, tables, entities))
              .flatMap(followPages(lastSeq, _))
      }

    def restart(refusal: Option[Throwable]): IO[(CommittedState, Start)] =
      followFrom(EventId.logStart).map(_ -> Start.AtLogStart(refusal))

    for
      cursor <- tables.open
      (state, start) <-
        if cursor == EventId.logStart then restart(None)
        else
          followFrom(cursor)
            .map(_ -> Start.AtTables(cursor))
            .handleErrorWith(error => tables.empty *> restart(Some(error)))
      eventCount <- store.eventCount
    yield ReplayedLog(state, eventCount, start)

  /** Moves the tables from `base` to `state`, `events` later, and reads its rows from there. */
  def save(
      base: CommittedState,
      state: CommittedState,
      events: List[Event],
      tables: EntityTableRepo,
      entities: StoredEntities
  ): IO[CommittedState] =
    val changed: Set[RowKey] = events.flatMap(Projection.changedRows).toSet
    tables
      .save(base.cursor, state, changed)
      .as(state.copy(rows = entities.reopen(state.rows)))

  /** The state at `cursor`, though the log may go on, with every row in memory. */
  def inMemoryAt(
      cursor: EventId,
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry,
      store: EventStore
  ): IO[CommittedState] =
    store.foldAll(CommittedState.start(None))((state, event) =>
      if state.cursor == cursor then state
      else state.advance(Projection.applyEvent(state.rows, event, defs, migrations), List(event))
    )
