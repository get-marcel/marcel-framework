package marcel.runtime

import marcel.core.*
import marcel.entity.User

import cats.effect.{Deferred, IO}

import scala.collection.immutable.Queue

/** An accepted command that a resend of its `clientReqId` replays instead of running again. */
private[marcel] enum AcceptedCommand:

  /** Committed locally; its saved outcome waits for the original ordered publication. */
  case Pending(
      done: Deferred[IO, Either[Throwable, PublishedCommit]],
      owner: Option[RefTo[User]]
  )
  case Settled(commit: Commit)

  /** Published, and read back from the log: the events of its transaction, in log order. */
  case Logged(events: List[Event])

/** The commands held in memory: every pending one, and the last `capacity` settled ones.
  *
  * A settled [[Commit]] pins the state before and after its command, so holding all of them grows
  * the heap with the app's history. The log answers for older commands (see [[CommandLog]]). A
  * command that wrote only ephemeral rows never reaches the log, so it is forgotten once evicted,
  * as it is by a restart.
  */
private[marcel] final class RecentCommands private (
    capacity: Int,
    pending: Map[ClientReqId, AcceptedCommand.Pending],
    settled: Map[ClientReqId, Commit],
    settledOldestFirst: Queue[ClientReqId]
):
  def get(id: ClientReqId): Option[AcceptedCommand.Pending | AcceptedCommand.Settled] =
    pending.get(id).orElse(settled.get(id).map(new AcceptedCommand.Settled(_)))

  def register(id: ClientReqId, command: AcceptedCommand.Pending): RecentCommands =
    new RecentCommands(capacity, pending.updated(id, command), settled, settledOldestFirst)

  /** Settles a pending command, evicting the oldest settled one when full. */
  def settle(id: ClientReqId, commit: Commit): RecentCommands =
    if !pending.contains(id) then this
    else
      val (evicted, kept) =
        settledOldestFirst.enqueue(id).splitAt(settledOldestFirst.size + 1 - capacity)
      new RecentCommands(capacity, pending - id, settled.updated(id, commit) -- evicted, kept)

private[marcel] object RecentCommands:
  val DefaultCapacity: Int = 1_000

  def empty(capacity: Int): RecentCommands =
    require(capacity >= 0, s"recent command capacity must not be negative, got $capacity")
    new RecentCommands(capacity, Map.empty, Map.empty, Queue.empty)
