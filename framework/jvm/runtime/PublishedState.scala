package marcel.runtime

import marcel.core.*
import marcel.entity.User
import marcel.read.*
import marcel.sync.*

private[marcel] final case class PublishedState(state: CommittedState, position: PublishedPosition):
  def rows: RawDb = state.rows
  def cursor: EventId = state.cursor
  def db: TypedDb[Any] = state.db

  def includes(commit: Commit): Boolean =
    commit.cursor.value <= cursor.value && commit.publication.forall(span =>
      PublishedPosition.compare(span.position, position).exists(_ <= 0)
    )

private[marcel] final case class PublishedCommit(
    basePosition: PublishedPosition,
    position: PublishedPosition,
    commit: Commit
)

private[marcel] enum CommandRecoveryDecision:
  case Applied(commit: Commit)
  case Rejected(errors: List[OperationError])
  case AwaitingPublication

private[marcel] object CommandRecoveryDecision:
  def ownedBy(commit: Commit, actor: RefTo[User]): Option[CommandRecoveryDecision] =
    commit.events.headOption.collect {
      case invocation: Event.CommandInvoked if invocation.actor.contains(actor) => Applied(commit)
      case rejection: Event.CommandRejected if rejection.actor.contains(actor) =>
        Rejected(rejection.errors)
    }
