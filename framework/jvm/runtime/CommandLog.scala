package marcel.runtime

import marcel.core.*
import marcel.evolution.MigrationRegistry
import marcel.policy.RowKey
import marcel.read.CommittedState
import marcel.runtime.store.EventStore
import marcel.write.Projection

import cats.data.NonEmptyList
import cats.effect.IO
import cats.effect.std.Mutex
import cats.syntax.all.*

/** Finds accepted commands in the event log and rebuilds their commits. */
private[marcel] final class CommandLog private (
    store: EventStore,
    defs: Map[EntityName, EntityDef[?]],
    migrations: MigrationRegistry,
    rebuildMutex: Mutex[IO]
):
  import CommandLog.*

  /** The events of the transaction that accepted `id`, in log order, even if not yet published. */
  def find(id: ClientReqId): IO[Option[List[Event]]] = store.readCommand(id)

  /** Each command's commit, with the whole state before and after it, in no particular order.
    * `current` is a published state that includes them all.
    *
    * Reads the log once and the part after the earliest command twice. In memory it holds only the
    * rows that changed since that command, next to `current`. Rebuilds run one at a time.
    */
  def rebuild(commands: List[List[Event]], current: CommittedState): IO[List[Commit]] =
    val byFirstEvent = commands.flatMap(events => events.headOption.map(_.envelope.id -> events))
    NonEmptyList.fromList(byFirstEvent).fold(IO.pure(List.empty[Commit])) { wanted =>
      rebuildMutex.lock.surround(
        for
          positions <- wanted.traverse((id, _) => positionOf(id))
          beforeFirst = positions.minimum - 1
          changed <- foldAfter(beforeFirst, Set.empty[RowKey])(_ => false)((keys, event) =>
            keys ++ Projection.changedRows(event)
          )
          start <- stateAt(beforeFirst, changed, current)
          replayed <- foldAfter(beforeFirst, Replay(start, byFirstEvent.toMap, Nil))(
            _.missing.isEmpty
          )(step)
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

  /** The state after the event at `seq`. `current` must agree with it on every row but `changed`
    * and those of `@ephemeral` entities.
    */
  private def stateAt(
      seq: Long,
      changed: Set[RowKey],
      current: CommittedState
  ): IO[CommittedState] =
    val ephemeral = defs.values.filter(_.ephemeral).map(_.name).toSet
    foldAfter(0L, Rewind(0L, CommittedState.start(current.log), changed))(_.seq == seq) {
      (rewind, event) => rewind.after(event, ephemeral, advance)
    }.flatMap(rewind =>
      IO.blocking {
        val past = rewind.state.rows
        val rows = changed.foldLeft(current.rows -- ephemeral ++ past.view.filterKeys(ephemeral)) {
          (rows, key) =>
            if ephemeral(key.entity) then rows
            else
              val before = rows.getOrElse(key.entity, Map.empty)
              val rewound = past
                .get(key.entity)
                .flatMap(_.get(key.ref))
                .fold(before.removed(key.ref))(before.updated(key.ref, _))
              rows.updated(key.entity, rewound)
        }
        rewind.state.copy(rows = rows)
      }
    )

  private def foldAfter[S](afterSeq: Long, state: S)(isDone: S => Boolean)(
      step: (S, Event) => S
  ): IO[S] =
    if isDone(state) then IO.pure(state)
    else
      store.readPage(afterSeq, PageSize).flatMap { page =>
        page.lastOption match
          case None => IO.pure(state)
          case Some((lastSeq, _)) =>
            IO.blocking(page.foldLeft(state) { case (current, (_, event)) =>
              if isDone(current) then current else step(current, event)
            }).flatMap(foldAfter(lastSeq, _)(isDone)(step))
      }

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
  private val PageSize = 1_000

  /** `missing` commands by the id of their first event. */
  private final case class Replay(
      state: CommittedState,
      missing: Map[EventId, List[Event]],
      rebuilt: List[Commit]
  )

  /** The log up to `seq`, projected only for the `kept` rows and the entities kept whole. */
  private final case class Rewind(seq: Long, state: CommittedState, kept: Set[RowKey]):
    def after(
        event: Event,
        keptWhole: Set[EntityName],
        advance: (CommittedState, List[Event]) => CommittedState
    ): Rewind =
      val touched = Projection.changedRows(event)
      if touched.exists(key => kept.contains(key) || keptWhole.contains(key.entity)) then
        // A refire computes its effect's row from the jobs requested for it.
        val jobs = touched.filter(_.entity == Projection.TrackedJobEntity)
        Rewind(seq + 1, advance(state, List(event)), kept ++ jobs)
      else Rewind(seq + 1, state.advance(state.rows, List(event)), kept)

  def create(
      store: EventStore,
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry
  ): IO[CommandLog] =
    Mutex[IO].map(new CommandLog(store, defs, migrations, _))
