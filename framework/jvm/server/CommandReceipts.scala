package marcel.server

import cats.effect.std.Queue
import cats.effect.{IO, Resource}
import cats.syntax.traverse.*
import fs2.Stream
import marcel.core.*
import marcel.effects.*
import marcel.entity.User
import marcel.i18n.Messages
import marcel.runtime.*
import marcel.sync.*

import java.time.Instant
import scala.concurrent.duration.*

private[marcel] object CommandReceipts:
  final case class AwaitedEffect(
      id: RefTo[TrackedEffect],
      effectType: String,
      timeout: FiniteDuration,
      requestedAt: Instant
  )

  private[marcel] enum EffectAwaitOutcome:
    case Sent
    case Skipped(reason: String)
    case LocalCompletionFailed(reason: String)
    case Failed(error: String)
    case NeedsManualReconciliation(reason: String)

  def awaitedEffectsOf(commit: Commit): List[AwaitedEffect] =
    commit.events.collect { case e: Event.EffectRequested =>
      e.awaitedForMs.map(timeout =>
        AwaitedEffect(e.trackedEffectId, e.effectType, timeout.millis, e.envelope.t)
      )
    }.flatten

  private[marcel] final case class EffectAwaitProgress(
      deadlines: Map[RefTo[TrackedEffect], FiniteDuration],
      expired: Set[RefTo[TrackedEffect]],
      outcomes: Map[RefTo[TrackedEffect], EffectAwaitOutcome],
      causalEvents: Vector[Event]
  ):
    def remaining: Set[RefTo[TrackedEffect]] = deadlines.keySet -- expired -- outcomes.keySet

    /** Requires every event from one complete published transaction. */
    def absorb(transaction: List[Event]): EffectAwaitProgress =
      val resolved = transaction.foldLeft(outcomes) {
        case (outcomesById, event: EffectLifecycleEvent)
            if deadlines.contains(event.trackedEffectId) =>
          val id = event.trackedEffectId
          awaitChange(event, outcomesById.get(id)) match
            case AwaitChange.Answer(outcome) => outcomesById.updated(id, outcome)
            case AwaitChange.Retract => outcomesById - id
            case AwaitChange.Unchanged => outcomesById
        case (outcomesById, _) => outcomesById
      }
      copy(outcomes = resolved, causalEvents = causalEvents ++ transaction)

    private def awaitChange(
        event: EffectLifecycleEvent,
        previous: Option[EffectAwaitOutcome]
    ): AwaitChange = event match
      case _: Event.EffectAttemptSucceeded => AwaitChange.Answer(EffectAwaitOutcome.Sent)
      case rejected: Event.EffectLocalCompletionRejected =>
        previous
          .collect { case EffectAwaitOutcome.Sent =>
            AwaitChange.Answer(EffectAwaitOutcome.LocalCompletionFailed(rejected.reason))
          }
          .getOrElse(AwaitChange.Unchanged)
      case failed: Event.EffectAttemptFailed if failed.retryAt.isEmpty =>
        AwaitChange.Answer(EffectAwaitOutcome.Failed(failed.error))
      case failed: Event.EffectDispatchFailed =>
        AwaitChange.Answer(EffectAwaitOutcome.Failed(failed.reason))
      case skipped: Event.EffectSkipped =>
        AwaitChange.Answer(EffectAwaitOutcome.Skipped(skipped.reason))
      case parked: Event.EffectNeedsManualReconciliation =>
        AwaitChange.Answer(EffectAwaitOutcome.NeedsManualReconciliation(parked.reason))
      case _: Event.EffectAutoReconciliationStarted => AwaitChange.Retract
      case reconciled: Event.EffectReconciled =>
        reconciled.finding match
          case ReconciliationFinding.ProviderSucceeded |
              ReconciliationFinding.OperatorConfirmedUnverified =>
            AwaitChange.Answer(EffectAwaitOutcome.Sent)
          case ReconciliationFinding.ProviderFailed(error, _) =>
            AwaitChange.Answer(EffectAwaitOutcome.Failed(error))
      case _: Event.EffectAttemptFailed | _: Event.EffectMaterialized | _: Event.EffectAttempted |
          _: Event.EffectReconciliationResolved =>
        AwaitChange.Unchanged

    def expire(elapsed: FiniteDuration): EffectAwaitProgress =
      copy(expired = expired ++ deadlines.collect {
        case (id, deadline) if deadline <= elapsed => id
      })

  private enum AwaitChange:
    case Answer(outcome: EffectAwaitOutcome)

    /** The effect awaits its automatic lookup again. */
    case Retract
    case Unchanged

  private def touchesAwaited(transaction: List[Event], ids: Set[RefTo[TrackedEffect]]): Boolean =
    transaction.exists {
      case event: EffectLifecycleEvent =>
        val isAwaitProgress = event match
          case _: Event.EffectAttempted | _: Event.EffectAttemptSucceeded |
              _: Event.EffectLocalCompletionRejected | _: Event.EffectAttemptFailed |
              _: Event.EffectDispatchFailed | _: Event.EffectSkipped |
              _: Event.EffectNeedsManualReconciliation | _: Event.EffectAutoReconciliationStarted |
              _: Event.EffectReconciled =>
            true
          case _: Event.EffectMaterialized | _: Event.EffectReconciliationResolved => false
        isAwaitProgress && ids.contains(event.trackedEffectId)
      case _ => false
    }

  private def transactions(events: List[Event]): List[List[Event]] =
    events.foldRight(List.empty[List[Event]]) {
      case (event, (transaction @ (next :: _)) :: earlier)
          if next.envelope.txn == event.envelope.txn =>
        (event :: transaction) :: earlier
      case (event, grouped) => List(event) :: grouped
    }

  private def initialProgress(awaited: List[AwaitedEffect]): EffectAwaitProgress =
    val deadlines = awaited.map(effect => effect.id -> effect.timeout).toMap
    EffectAwaitProgress(deadlines, Set.empty, Map.empty, Vector.empty)

  private def expireAt(
      progress: EffectAwaitProgress,
      awaited: List[AwaitedEffect],
      at: Instant
  ): EffectAwaitProgress =
    progress.copy(expired = progress.expired ++ awaited.collect {
      case effect if !at.isBefore(effect.requestedAt.plusMillis(effect.timeout.toMillis)) =>
        effect.id
    })

  private def publishedTransactions(
      runtime: Runtime[IO, ?, ?, ?],
      afterCursor: EventId,
      cutoff: PublishedState
  ): IO[List[List[Event]]] =
    if cutoff.cursor.value <= afterCursor.value then IO.pure(Nil)
    else
      runtime
        .eventsSince(afterCursor)
        .flatMap(
          IO.fromOption(_)(
            new IllegalStateException(s"command cursor ${afterCursor.value} is not in the log")
          )
        )
        .map(events => transactions(events.takeWhile(_.envelope.id.value <= cutoff.cursor.value)))

  private def replayPublished(
      awaited: List[AwaitedEffect],
      published: List[List[Event]]
  ): EffectAwaitProgress =
    val ids = awaited.map(_.id).toSet
    published.filter(touchesAwaited(_, ids)).foldLeft(initialProgress(awaited))(_.absorb(_))

  private def recoveryTransactions(
      decisions: Map[ClientReqId, CommandRecoveryDecision],
      baseline: PublishedState,
      runtime: Runtime[IO, ?, ?, ?]
  ): IO[Option[List[List[Event]]]] =
    val earliest = decisions.valuesIterator
      .collect {
        case CommandRecoveryDecision.Applied(commit) if awaitedEffectsOf(commit).nonEmpty =>
          commit.cursor
      }
      .minByOption(_.value)
    earliest
      .traverse(cursor => publishedTransactions(runtime, cursor, baseline))
      .attempt
      .map(_.toOption.flatten)

  def recover[A](
      ids: Set[ClientReqId],
      baseline: AuthorizedBaseline[A],
      observedAt: Instant,
      messages: Messages,
      runtime: Runtime[IO, ?, ?, ?],
      projection: AuthorizedProjection[A]
  ): IO[List[RecoveredCommand]] =
    if ids.isEmpty then IO.pure(Nil)
    else
      baseline.viewer.actor match
        case None => IO.pure(ids.toList.map(RecoveredCommand.Unknown(_)))
        case Some(actor) =>
          for
            decisions <- runtime.commandRecovery(ids, actor.id, baseline.published)
            published <- recoveryTransactions(decisions, baseline.published, runtime)
            outcomes <- ids.toList.traverse { id =>
              decisions.get(id) match
                case None => IO.pure(RecoveredCommand.Unknown(id))
                case Some(CommandRecoveryDecision.AwaitingPublication) =>
                  IO.pure(RecoveredCommand.Waiting(id))
                case Some(CommandRecoveryDecision.Rejected(errors)) =>
                  IO.pure(RecoveredCommand.Rejected(id, errors))
                case Some(CommandRecoveryDecision.Applied(command)) =>
                  recoverApplied(
                    command,
                    id,
                    actor.id,
                    baseline,
                    observedAt,
                    published,
                    messages,
                    runtime,
                    projection
                  ).handleErrorWith { error =>
                    MarcelLog
                      .line(
                        runtime.name,
                        s"Could not recover command ${id.value}: ${error.getMessage}"
                      )
                      .as(RecoveredCommand.Waiting(id))
                  }
            }
          yield outcomes

  private def recoverApplied[A](
      command: Commit,
      id: ClientReqId,
      actor: RefTo[User],
      baseline: AuthorizedBaseline[A],
      now: Instant,
      sharedTransactions: Option[List[List[Event]]],
      messages: Messages,
      runtime: Runtime[IO, ?, ?, ?],
      projection: AuthorizedProjection[A]
  ): IO[RecoveredCommand] =
    val awaited = awaitedEffectsOf(command)
    val published =
      if awaited.isEmpty then IO.pure(Nil)
      else
        sharedTransactions match
          case Some(all) =>
            IO.pure(all.dropWhile(_.last.envelope.id.value <= command.cursor.value))
          case None => publishedTransactions(runtime, command.cursor, baseline.published)
    published.map { transactions =>
      val progress = expireAt(replayPublished(awaited, transactions), awaited, now)
      if progress.remaining.nonEmpty then RecoveredCommand.Waiting(id)
      else
        val (causal, effects) = effectReceipt(runtime, command, awaited, messages, progress)
        projection.recoveredReceipt(baseline, actor, causal, id, effects)
    }

  /** Waits for `awaited`, requested by the published `command`, until each settles or times out. */
  def awaitTrackedEffects(
      runtime: Runtime[IO, ?, ?, ?],
      command: Commit,
      awaited: List[AwaitedEffect],
      messages: Messages
  ): IO[(Commit, List[AwaitedEffectReceipt])] =
    val awaitedIds = awaited.map(_.id).toSet
    def expiries(now: Instant): Stream[IO, Either[FiniteDuration, List[Event]]] =
      awaited
        .map { effect =>
          val sinceRequest = (now.toEpochMilli - effect.requestedAt.toEpochMilli).millis
            .max(Duration.Zero)
            .min(effect.timeout)
          Stream.sleep_[IO](effect.timeout - sinceRequest) ++ Stream.emit(Left(effect.timeout))
        }
        .foldLeft(Stream.empty.covaryAll[IO, Either[FiniteDuration, List[Event]]])(_ merge _)
    MarcelLog.line(
      runtime.name,
      s"cmd.awaitEffects pending=${awaited.size} " +
        s"timeouts=${awaited.map(_.timeout.toMillis).mkString(",")}ms"
    ) *>
      laterPublications(runtime).use { commits =>
        for
          // Read after subscribing, so that no publication falls between the two.
          cutoff <- runtime.publishedState
          published <- publishedTransactions(runtime, command.cursor, cutoff)
          replayed = replayPublished(awaited, published)
          now <- runtime.currentTransactionTime
          progress <-
            if replayed.remaining.isEmpty then IO.pure(replayed)
            else
              commits
                .dropWhile(publication =>
                  PublishedPosition.compare(publication.position, cutoff.position).exists(_ <= 0)
                )
                .map(_.commit.events)
                .filter(touchesAwaited(_, awaitedIds))
                .map(Right(_))
                .merge(expiries(now))
                .scan(replayed) {
                  case (current, Right(transaction)) => current.absorb(transaction)
                  case (current, Left(elapsed)) => current.expire(elapsed)
                }
                .takeThrough(_.remaining.nonEmpty)
                .compile
                .lastOrError
        yield effectReceipt(runtime, command, awaited, messages, progress)
      }

  /** What `runtime` publishes from now on, buffered so that a slow reader never delays it. */
  private def laterPublications(
      runtime: Runtime[IO, ?, ?, ?]
  ): Resource[IO, Stream[IO, PublishedCommit]] =
    for
      publications <- runtime.subscribePublished(maxQueued = 256)
      buffer <- Resource.eval(Queue.unbounded[IO, Option[PublishedCommit]])
      _ <- publications.enqueueNoneTerminated(buffer).compile.drain.background
    yield Stream.fromQueueNoneTerminated(buffer)

  private def effectReceipt(
      runtime: Runtime[IO, ?, ?, ?],
      cmdCommit: Commit,
      awaited: List[AwaitedEffect],
      messages: Messages,
      st: EffectAwaitProgress
  ): (Commit, List[AwaitedEffectReceipt]) =
    val combined =
      if st.causalEvents.isEmpty then cmdCommit
      else
        val events = cmdCommit.events ++ st.causalEvents
        Commit(
          events = events,
          before = cmdCommit.before,
          after = runtime.project(cmdCommit.before, events),
          baseCursor = cmdCommit.baseCursor,
          cursor = st.causalEvents.last.envelope.id,
          log = cmdCommit.log
        )
    val effects = awaited.map { awaited =>
      val (status, error) = st.outcomes.get(awaited.id) match
        case Some(EffectAwaitOutcome.Sent) => (AwaitedEffectStatus.Sent, None)
        case Some(EffectAwaitOutcome.Skipped(reason)) =>
          (AwaitedEffectStatus.Skipped, Some(reason))
        case Some(EffectAwaitOutcome.LocalCompletionFailed(_)) =>
          (
            AwaitedEffectStatus.LocalCompletionFailed,
            Some(messages(OperationError.defectMessage))
          )
        case Some(EffectAwaitOutcome.Failed(reason)) =>
          (AwaitedEffectStatus.Failed, Some(reason))
        case Some(EffectAwaitOutcome.NeedsManualReconciliation(reason)) =>
          (AwaitedEffectStatus.NeedsManualReconciliation, Some(reason))
        case None => (AwaitedEffectStatus.Pending, None)
      AwaitedEffectReceipt(awaited.id, awaited.effectType, status, error)
    }
    (combined, effects)
