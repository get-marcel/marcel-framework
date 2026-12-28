package marcel.runtime

import marcel.core.*
import marcel.evolution.MigrationRegistry
import marcel.policy.RowKey
import marcel.read.CommittedState
import marcel.runtime.db.{EntityTableRepo, StoredEntities}
import marcel.runtime.store.EventStore
import marcel.write.{Projection, UntranslatableLegacyEvent}

import cats.effect.IO
import cats.syntax.all.*

/** The state after the whole log, and where the replay into the tables began. */
private[marcel] final case class ReplayedLog(
    state: CommittedState,
    eventCount: Long,
    start: ReplayedLog.Start
)

private[marcel] object ReplayedLog:
  enum Start:
    case AtTables(cursor: EventId)
    case AtLogStart(reason: RebuildReason)

  /** Why the rows that the tables held were of no use. */
  enum RebuildReason:
    case Unusable(reason: EntityTableRepo.Unusable)
    case NotInLog(cursor: EventId)

    /** The tables failed to follow the log. */
    case Refused(error: Throwable)

  /** Brings the tables to the end of the log, with one page of events in memory at a time. Rows
    * that [[StoredEntities]] does not read from tables stay in memory.
    */
  def intoTables(
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry,
      store: EventStore,
      tables: EntityTableRepo,
      entities: StoredEntities
  ): IO[ReplayedLog] =
    def startOver(reason: RebuildReason): IO[(CommittedState, Start)] =
      tables.clear *>
        follow(0L, EventId.logStart).rethrow.map(_ -> Start.AtLogStart(reason))

    def goOnFrom(cursor: EventId): IO[(CommittedState, Start)] =
      store.positionOf(cursor).flatMap {
        case None => startOver(RebuildReason.NotInLog(cursor))
        case Some(seq) =>
          follow(seq, cursor).flatMap {
            case Left(error) => startOver(RebuildReason.Refused(error))
            case Right(state) => IO.pure(state -> Start.AtTables(cursor))
          }
      }

    // Left when the tables fail. A log that cannot be read raises.
    def follow(seq: Long, cursor: EventId): IO[Either[Throwable, CommittedState]] =
      (tables.rowsWithoutTable, IO.blocking(entities.open()))
        .mapN((inMemory, stored) => CommittedState(inMemory ++ stored, cursor, None))
        .attempt
        .flatMap(_.flatTraverse(followPages(seq, _)))
        .flatMap(_.flatTraverse(state => tables.addIndexes.as(state).attempt))

    def followPages(seq: Long, state: CommittedState): IO[Either[Throwable, CommittedState]] =
      store.readPage(seq, EventStore.ReplayPageSize).flatMap { page =>
        page.lastOption match
          case None => IO.pure(Right(state))
          case Some((lastSeq, _)) =>
            val events = page.map(_._2)
            IO.blocking(Projection.projectFrom(state.rows, events, defs, migrations))
              .flatMap(rows => save(state, state.advance(rows, events), events, tables, entities))
              .attempt
              .flatMap {
                case Left(corrupt: UntranslatableLegacyEvent) => IO.raiseError(corrupt)
                case saved => saved.flatTraverse(followPages(lastSeq, _))
              }
      }

    for
      position <- tables.position
      (state, start) <- position.fold(
        reason => startOver(RebuildReason.Unusable(reason)),
        goOnFrom
      )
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
