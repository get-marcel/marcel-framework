package marcel.runtime

import marcel.core.*
import marcel.evolution.MigrationRegistry
import marcel.read.{CommittedLog, CommittedState}
import marcel.runtime.store.EventStore
import marcel.write.Projection

import cats.effect.IO
import cats.effect.std.Mutex

/** Finds accepted commands in the event log and rebuilds their commits. */
private[marcel] final class CommandLog private (
    store: EventStore,
    defs: Map[EntityName, EntityDef[?]],
    migrations: MigrationRegistry,
    log: Option[CommittedLog],
    rebuildMutex: Mutex[IO]
):
  /** The events of the transaction that accepted `id`, in log order, even if not yet published. */
  def find(id: ClientReqId): IO[Option[List[Event]]] = store.readCommand(id)

  /** Each command's commit, with the whole state before and after it, in no particular order.
    *
    * Replays the log up to the latest command once, so it costs O(history) time and a second copy
    * of the state; rebuilds run one at a time.
    */
  def rebuild(commands: List[List[Event]]): IO[List[Commit]] =
    val byFirstEvent = commands.flatMap(events => events.headOption.map(_.envelope.id -> events))
    if byFirstEvent.isEmpty then IO.pure(Nil)
    else
      rebuildMutex.lock.surround(
        replay(0L, CommandLog.Replay(CommittedState.start(log), byFirstEvent.toMap, Nil))
      )

  private def replay(afterSeq: Long, progress: CommandLog.Replay): IO[List[Commit]] =
    if progress.missing.isEmpty then IO.pure(progress.rebuilt)
    else
      store.readPage(afterSeq, CommandLog.PageSize).flatMap { page =>
        page.lastOption match
          case None =>
            IO.raiseError(
              new IllegalStateException(
                s"commands are not in the event store: ${progress.missing.keys.mkString(", ")}"
              )
            )
          case Some((lastSeq, _)) =>
            IO(page.foldLeft(progress) { case (current, (_, event)) => step(current, event) })
              .flatMap(replay(lastSeq, _))
      }

  private def step(progress: CommandLog.Replay, event: Event): CommandLog.Replay =
    if progress.missing.isEmpty then progress
    else
      val id = event.envelope.id
      val found = progress.missing.get(id).map { events =>
        Commit.between(events, progress.state, advance(progress.state, events))
      }
      CommandLog.Replay(
        advance(progress.state, List(event)),
        progress.missing - id,
        found.toList ++ progress.rebuilt
      )

  private def advance(state: CommittedState, events: List[Event]): CommittedState =
    state.advance(
      events.foldLeft(state.rows)(Projection.applyEvent(_, _, defs, migrations)),
      events
    )

private[marcel] object CommandLog:
  private val PageSize = 1_000

  /** `missing` commands by the id of their first event. */
  private final case class Replay(
      state: CommittedState,
      missing: Map[EventId, List[Event]],
      rebuilt: List[Commit]
  )

  def create(
      store: EventStore,
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry,
      log: Option[CommittedLog]
  ): IO[CommandLog] =
    Mutex[IO].map(new CommandLog(store, defs, migrations, log, _))
