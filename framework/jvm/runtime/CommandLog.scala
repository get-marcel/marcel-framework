package marcel.runtime

import marcel.core.*
import marcel.evolution.MigrationRegistry
import marcel.policy.RowKey
import marcel.read.CommittedState
import marcel.runtime.store.EventStore
import marcel.write.Projection

import cats.data.NonEmptyList
import cats.effect.std.Mutex
import cats.effect.{IO, Ref}
import cats.syntax.all.*

/** Appends to the event log, finds accepted commands in it and rebuilds their commits. */
private[marcel] final class CommandLog private (
    store: EventStore,
    defs: Map[EntityName, EntityDef[?]],
    migrations: MigrationRegistry,
    rebuildMutex: Mutex[IO],
    maybeLoggedIds: CommandIdFilter,
    areLoggedIdsLoaded: Ref[IO, Boolean]
):
  import CommandLog.*

  private val ephemeral: Set[EntityName] = defs.values.filter(_.ephemeral).map(_.name).toSet

  /** Appends as [[EventStore.append]] does. Once this log exists, append only through it, or
    * [[find]] may miss a command.
    */
  def append(events: NonEmptyList[Event]): IO[Option[(Long, Long)]] =
    // First the ids: a resend of a logged id not held here would run again.
    IO(events.toList.flatMap(commandIdOf).foreach(maybeLoggedIds.add)) *>
      store.append(events.toList)

  /** The events of the transaction that accepted `id`, in log order, even if not yet published. */
  def find(id: ClientReqId): IO[Option[List[Event]]] =
    areLoggedIdsLoaded.get.flatMap { areLoaded =>
      if areLoaded && !maybeLoggedIds.mayHold(id) then IO.none else store.readCommand(id)
    }

  /** Reads the ids in the log. Once it succeeds, [[find]] answers for most new ids from memory. */
  def loadIds: IO[Unit] =
    def loadAfter(previous: Option[ClientReqId]): IO[Unit] =
      store.commandIdsAfter(previous, IdPageSize).flatMap { ids =>
        IO(ids.foreach(maybeLoggedIds.add)) *>
          ids.lastOption.traverse_(last => loadAfter(Some(last)))
      }
    loadAfter(None) *> areLoggedIdsLoaded.set(true)

  /** Each command's commit, with the whole state before and after it, in no particular order.
    * `current` is a published state that includes them all.
    *
    * Time grows with the log. Memory grows with the rows changed since the earliest command and the
    * jobs of the effects among them. Rebuilds run one at a time.
    */
  def rebuild(commands: List[List[Event]], current: CommittedState): IO[List[Commit]] =
    val byFirstEvent = commands.flatMap(events => events.headOption.map(_.envelope.id -> events))
    NonEmptyList.fromList(byFirstEvent).fold(IO.pure(List.empty[Commit])) { wanted =>
      rebuildMutex.lock.surround(
        for
          positions <- wanted.traverse((id, _) => positionOf(id))
          beforeFirst = positions.minimum - 1
          logEnd <- store.eventCount
          changed <- store.foldRange(beforeFirst, logEnd, Set.empty[RowKey])((rows, event) =>
            rows ++ Projection.changedRows(event)
          )
          start <- stateAt(beforeFirst, changed, current)
          replay = Replay(start, byFirstEvent.toMap, Nil)
          replayed <- store.foldRange(beforeFirst, positions.maximum, replay)(step)
        yield replayed.rebuilt
      )
    }

  private def positionOf(id: EventId): IO[Long] =
    store
      .positionOf(id)
      .flatMap(
        IO.fromOption(_)(
          new IllegalStateException(s"a command is not in the event store: ${id.value}")
        )
      )

  // `current` may differ only in `changed` rows and those of ephemeral entities.
  private def stateAt(
      seq: Long,
      changed: Set[RowKey],
      current: CommittedState
  ): IO[CommittedState] =
    store
      .foldRange(0L, seq, PartialReplay(Map.empty, changed, EventId.logStart))(partialStep)
      .flatMap(past =>
        IO.blocking {
          val seed = current.rows -- ephemeral ++ past.rows.view.filterKeys(ephemeral)
          val rows = changed.foldLeft(seed) { (rows, key) =>
            val entityRows = rows.getOrElse(key.entity, Map.empty)
            val rewound = past.rows
              .get(key.entity)
              .flatMap(_.get(key.ref))
              .fold(entityRows.removed(key.ref))(entityRows.updated(key.ref, _))
            rows.updated(key.entity, rewound)
          }
          CommittedState(rows, past.cursor, current.log)
        }
      )

  private def partialStep(progress: PartialReplay, event: Event): PartialReplay =
    val cursor = event.envelope.id
    val isKept = Projection
      .changedRows(event)
      .exists(row => progress.kept(row) || ephemeral(row.entity))
    if isKept then
      PartialReplay(
        Projection.applyEvent(progress.rows, event, defs, migrations),
        progress.kept ++ Projection.rowsReadByOthers(event),
        cursor
      )
    else progress.copy(cursor = cursor)

  private def step(progress: Replay, event: Event): Replay =
    val id = event.envelope.id
    val found = progress.missing.get(id).map { events =>
      Commit.between(events, progress.state, advance(progress.state, events))
    }
    Replay(
      advance(progress.state, List(event)),
      progress.missing - id,
      found.toList ++ progress.rebuilt
    )

  private def advance(state: CommittedState, events: List[Event]): CommittedState =
    state.advance(Projection.projectFrom(state.rows, events, defs, migrations), events)

private[marcel] object CommandLog:
  private val IdPageSize = 1_000

  /** The id of the request that `event` accepted or rejected. */
  def commandIdOf(event: Event): Option[ClientReqId] = event match
    case invoked: Event.CommandInvoked => Some(invoked.clientReqId)
    case rejected: Event.CommandRejected => Some(rejected.clientReqId)
    case _ => None

  /** `missing` commands by the id of their first event. */
  private final case class Replay(
      state: CommittedState,
      missing: Map[EventId, List[Event]],
      rebuilt: List[Commit]
  )

  // Only the rows of `kept` and of ephemeral entities are right.
  private final case class PartialReplay(rows: RawDb, kept: Set[RowKey], cursor: EventId)

  def create(
      store: EventStore,
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry
  ): IO[CommandLog] =
    (Mutex[IO], Ref.of[IO, Boolean](false)).mapN(
      new CommandLog(store, defs, migrations, _, CommandIdFilter(), _)
    )
