package marcel.runtime

import marcel.core.*
import marcel.evolution.MigrationRegistry
import marcel.policy.RowKey
import marcel.read.CommittedState
import marcel.runtime.db.{EntityTableRepo, StoredEntities, TablesUpdate, UnreadableTable}
import marcel.runtime.store.EventStore
import marcel.write.Projection

import cats.effect.IO
import cats.syntax.all.*

/** `eventCount` leaves out the events that boot itself appends after the replay. */
private[marcel] final case class ReplayedLog(
    state: CommittedState,
    eventCount: Long,
    start: ReplayedLog.Start
)

private[marcel] object ReplayedLog:
  /** How many changed rows wait in memory to be saved together. A page may exceed it. */
  val RowsPerSave = 5_000

  enum Start:
    case AtTables(cursor: EventId)

    /** At tables of other code, once the rows of the `changed` entities were gone through. */
    case AtAdoptedTables(cursor: EventId, changed: List[EntityName])
    case AtLogStart(reason: RebuildReason)

  enum RebuildReason:
    case Unusable(reason: EntityTableRepo.Unusable)
    case NotInLog(cursor: EventId)

    /** The tables failed to follow the log. */
    case Refused(error: Throwable)

  /** A state whose rows are those of the tables at `savedAt`, but for the `changed` ones. */
  final case class Unsaved(savedAt: EventId, state: CommittedState, changed: Set[RowKey]):
    private[ReplayedLog] def after(
        events: List[Event],
        defs: Map[EntityName, EntityDef[?]],
        migrations: MigrationRegistry
    ): Unsaved =
      val rows = Projection.projectFrom(state.rows, events, defs, migrations)
      Unsaved(
        savedAt,
        state.advance(rows, events),
        changed ++ events.flatMap(Projection.changedRows)
      )

  private def saved(state: CommittedState): Unsaved = Unsaved(state.cursor, state, Set.empty)

  /** Brings the tables to the end of the log. In memory are one page of events, about
    * [[RowsPerSave]] changed rows, and all rows that [[StoredEntities]] does not read from tables.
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

    def adopt(adoption: EntityTableRepo.Adoption, seq: Long): IO[(CommittedState, Start)] =
      val EntityTableRepo.Adoption(cursor, update) = adoption
      store.entityPast(update.newestVersions, seq).flatMap {
        case Some(entity) =>
          val obstacle = TablesUpdate.Obstacle.LaterEvents(entity)
          startOver(RebuildReason.Unusable(EntityTableRepo.Unusable.CannotAdopt(obstacle)))
        case None =>
          tables.adopt(adoption).flatMap {
            case Left(reason) => startOver(RebuildReason.Unusable(reason))
            case Right(()) =>
              goOn(seq, cursor, Start.AtAdoptedTables(cursor, update.changed.map(_.table.entity)))
          }
      }

    def whereLogHolds(cursor: EventId)(
        goOnFrom: Long => IO[(CommittedState, Start)]
    ): IO[(CommittedState, Start)] =
      store
        .positionOf(cursor)
        .flatMap(_.fold(startOver(RebuildReason.NotInLog(cursor)))(goOnFrom))

    def goOn(seq: Long, cursor: EventId, start: Start): IO[(CommittedState, Start)] =
      follow(seq, cursor).flatMap {
        case Left(error) => startOver(RebuildReason.Refused(error))
        case Right(state) => IO.pure(state -> start)
      }

    // Left when the tables fail. A log that cannot be read or projected raises.
    def follow(seq: Long, cursor: EventId): IO[Either[Throwable, CommittedState]] =
      (tables.rowsWithoutTable, IO.blocking(entities.open()))
        .mapN((inMemory, stored) => CommittedState(inMemory ++ stored, cursor, None))
        .attempt
        .flatMap(_.flatTraverse(state => followPages(seq, saved(state))))
        .flatMap(_.flatTraverse(state => tables.addIndexes.as(state).attempt))

    def followPages(seq: Long, unsaved: Unsaved): IO[Either[Throwable, CommittedState]] =
      store.readPage(seq, EventStore.ReplayPageSize).flatMap { page =>
        page.lastOption match
          case None => save(unsaved, tables, entities).attempt
          case Some((lastSeq, _)) =>
            followPage(unsaved, page.map(_._2))
              .flatMap(_.flatTraverse(followPages(lastSeq, _)))
      }

    def followPage(unsaved: Unsaved, events: List[Event]): IO[Either[Throwable, Unsaved]] =
      IO.blocking(unsaved.after(events, defs, migrations))
        .redeemWith(
          {
            case unreadable: UnreadableTable => IO.pure(Left(unreadable))
            case error => IO.raiseError(error)
          },
          next =>
            if next.changed.sizeIs < RowsPerSave then IO.pure(Right(next))
            else save(next, tables, entities).map(saved).attempt
        )

    for
      position <- tables.position
      (state, start) <- position match
        case Right(cursor) => whereLogHolds(cursor)(goOn(_, cursor, Start.AtTables(cursor)))
        case Left(EntityTableRepo.Unusable.FromOtherCode) =>
          tables.adoption.flatMap {
            case Left(reason) => startOver(RebuildReason.Unusable(reason))
            case Right(adoption) => whereLogHolds(adoption.cursor)(adopt(adoption, _))
          }
        case Left(reason) => startOver(RebuildReason.Unusable(reason))
      eventCount <- store.eventCount
    yield ReplayedLog(state, eventCount, start)

  /** Moves the tables to the state of `unsaved`, whose rows are then read from there. */
  def save(
      unsaved: Unsaved,
      tables: EntityTableRepo,
      entities: StoredEntities
  ): IO[CommittedState] =
    tables
      .save(unsaved.savedAt, unsaved.state, unsaved.changed)
      .as(unsaved.state.copy(rows = entities.reopen(unsaved.state.rows)))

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
