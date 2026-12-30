package marcel.jobs

import java.time.Instant

import scala.math.Ordering.Implicits.infixOrderingOps

import cats.effect.IO
import io.circe.Json
import marcel.async.*
import marcel.core.*
import marcel.effects.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.files.StoredFileUploads
import marcel.runtime.files.StoredFileUploads.{LockedRound, Refusal}

/** A tracked effect's status, execution link and carrier activity as settlement saw them; it holds
  * while a fresh read has the same three.
  */
private[marcel] final case class ExpectedEffect(
    effect: RefTo[TrackedEffect],
    status: EffectStatus,
    execution: ExecutionLink,
    isCarrierActive: Boolean
):
  def holdsIn(raw: RawDb): Boolean =
    Carrier.effectRow(raw, effect).exists(ExpectedEffect.of(raw, _) == this)

private[marcel] object ExpectedEffect:
  def of(raw: RawDb, row: TrackedEffect): ExpectedEffect =
    ExpectedEffect(row.id, row.status, row.execution, Carrier.activeOf(raw, row).isDefined)

/** A change to one tracked effect that settlement appends while its [[ExpectedEffect]] holds. */
private[marcel] sealed trait EffectTransition:
  def effect: RefTo[TrackedEffect]

  def at: Instant

  def repairTarget: Option[RepairTarget]

  def repairMark(reason: String, at: Instant): Option[EventDraft.EffectLocalCompletionRejected] =
    repairTarget.map(target =>
      EventDraft.EffectLocalCompletionRejected(target.effect, target.attemptNumber, reason, at)
    )

/** A settled provider attempt a repair mark may name, no earlier than `settledAt`. */
private[marcel] final case class RepairTarget(
    effect: RefTo[TrackedEffect],
    attemptNumber: Int,
    settledAt: Instant
)

private[marcel] object RepairTarget:
  def of(closing: EffectAttemptClosingDraft): RepairTarget =
    val settledAt = closing match
      case success: EventDraft.EffectAttemptSucceeded => success.finishedAt
      case failed: EventDraft.EffectAttemptFailed => failed.finishedAt
      case parked: EventDraft.EffectNeedsManualReconciliation => parked.detectedAt
      case started: EventDraft.EffectAutoReconciliationStarted => started.startedAt
      case reconciled: EventDraft.EffectReconciled => reconciled.reconciledAt
    RepairTarget(closing.trackedEffectId, closing.attemptNumber, settledAt)

private[marcel] sealed trait EffectOutcome extends EffectTransition:
  def attempt: EffectAttemptClosingDraft

  /** The carrier attempt that observed the provider answer or decided the outcome, whatever the
    * caller's lease or the effect's link.
    */
  def producer: CarrierAttempt

  final def answer: ProducerAnswer = AttemptEnd.of(attempt).answer

  /** A failure that retries keeps its carrier, so its drafts name no `close`. */
  def drafts(close: CarrierClose): List[EventDraft]

  /** Whether settling runs an app hook, whose skip a repair mark records. */
  def runsHook: Boolean

  /** This outcome settling `effect`'s provider attempt `attemptNumber`. Only a success settles an
    * attempt other than its own: the provider-idempotent call a same-key retry reopened.
    */
  def settling(effect: TrackedEffect, attemptNumber: Int): Option[EffectOutcome]

private[marcel] object EffectOutcome:
  final case class Succeeded(
      effect: RefTo[TrackedEffect],
      attemptNumber: Int,
      at: Instant,
      producer: CarrierAttempt,
      isParkRepairSuperseded: Boolean = false
  ) extends EffectOutcome:
    def attempt: EffectAttemptClosingDraft = success(None)
    def drafts(close: CarrierClose): List[EventDraft] = List(success(Some(close)))
    def repairTarget: Option[RepairTarget] = Some(RepairTarget.of(attempt))
    def runsHook: Boolean = true
    def settling(effect: TrackedEffect, attemptNumber: Int): Option[EffectOutcome] =
      Some(copy(attemptNumber = attemptNumber, isParkRepairSuperseded = effect.hasParkRepairMark))

    private def success(close: Option[CarrierClose]): EventDraft.EffectAttemptSucceeded =
      EventDraft.EffectAttemptSucceeded(effect, attemptNumber, at, close, isParkRepairSuperseded)

  final case class Reconciled(
      effect: RefTo[TrackedEffect],
      attemptNumber: Int,
      finding: ReconciliationFinding.ProviderSucceeded.type |
        ReconciliationFinding.OperatorConfirmedUnverified.type,
      at: Instant,
      producer: CarrierAttempt
  ) extends EffectOutcome:
    def attempt: EffectAttemptClosingDraft = reconciled(None)
    def drafts(close: CarrierClose): List[EventDraft] = List(reconciled(Some(close)))
    def repairTarget: Option[RepairTarget] = Some(RepairTarget.of(attempt))
    def runsHook: Boolean = true
    def settling(effect: TrackedEffect, attemptNumber: Int): Option[EffectOutcome] =
      Option.when(attemptNumber == this.attemptNumber)(this)

    private def reconciled(close: Option[CarrierClose]): EventDraft.EffectReconciled =
      EventDraft.EffectReconciled(effect, attemptNumber, finding, at, close)

  /** `bookkeepingFailure` explains why failure bookkeeping fell back to its mandatory drafts. */
  final class Failed private (
      val closing: Failed.Closing,
      val error: String,
      val at: Instant,
      val bookkeepingFailure: Option[String],
      val producer: CarrierAttempt
  ) extends EffectOutcome:
    def effect: RefTo[TrackedEffect] = attempt.trackedEffectId

    def attempt: EffectAttemptClosingDraft = closing match
      case Failed.Closing.Retry(attempt, _) => attempt
      case Failed.Closing.Terminal(attempt, _) => attempt
      case Failed.Closing.Park(attempt, parked) => attempt.getOrElse(parked)
      case Failed.Closing.Reconcile(attempt, started) => attempt.getOrElse(started)
      case found: Failed.Closing.Found => found.reconciled(None)

    def drafts(close: CarrierClose): List[EventDraft] = closing.drafts(close)

    def repairTarget: Option[RepairTarget] =
      Option.when(runsHook)(RepairTarget.of(closing.settledDraft))

    def runsHook: Boolean = closing.runsHook

    def retryAt: Option[Instant] = closing match
      case Failed.Closing.Retry(_, retryAt) => Some(retryAt)
      case _: Failed.Closing.Terminal | _: Failed.Closing.Park | _: Failed.Closing.Reconcile |
          _: Failed.Closing.Found =>
        None

    def settling(effect: TrackedEffect, attemptNumber: Int): Option[EffectOutcome] =
      Option.when(attemptNumber == attempt.attemptNumber)(this)

  object Failed:
    enum Closing:
      case Retry(attempt: EventDraft.EffectAttemptFailed, retryAt: Instant)

      /** `onTerminalFailure` receives `failure`; a framework effect whose outcome is unknown fails
        * without it.
        */
      case Terminal(
          attempt: EventDraft.EffectAttemptFailed,
          failure: Option[TerminalFailure[Json]]
      )

      /** `attempt` is the failure that ended the effect before an earlier unknown outcome parked
        * it.
        */
      case Park(
          attempt: Option[EventDraft.EffectAttemptFailed],
          parked: EventDraft.EffectNeedsManualReconciliation
      )

      /** `started` names the earlier unknown attempt when `attempt` failed definitely. */
      case Reconcile(
          attempt: Option[EventDraft.EffectAttemptFailed],
          started: EventDraft.EffectAutoReconciliationStarted
      )

      case Found(
          effect: RefTo[TrackedEffect],
          attemptNumber: Int,
          failed: ReconciliationFinding.ProviderFailed,
          reconciledAt: Instant
      )

      def drafts(close: CarrierClose): List[EventDraft] = this match
        case Retry(attempt, _) => List(attempt)
        case Terminal(attempt, _) => List(attempt.copy(carrierClose = Some(close)))
        case Park(Some(attempt), parked) => List(attempt.copy(carrierClose = Some(close)), parked)
        case Park(None, parked) => List(parked.copy(carrierClose = Some(close)))
        case Reconcile(Some(attempt), started) =>
          List(attempt.copy(carrierClose = Some(close)), started)
        case Reconcile(None, started) => List(started.copy(carrierClose = Some(close)))
        case found: Found => List(found.reconciled(Some(close)))

      /** The hook settling `effect` this way runs, if any. */
      def hook(effect: TrackedEffect): Option[OutcomeHook] = this match
        case _: Retry | _: Reconcile => None
        case Terminal(_, failure) => failure.map(OutcomeHook.OnTerminalFailure(_))
        case Park(_, parked) => Some(OutcomeHook.parked(effect, parked.parkReason, parked.reason))
        case Found(_, _, failed, _) =>
          Some(
            OutcomeHook.OnTerminalFailure(
              TerminalFailure.Known(failed.knownError)(effect.attempts.size)
            )
          )

      def runsHook: Boolean = this match
        case _: Retry | _: Reconcile => false
        case Terminal(_, failure) => failure.isDefined
        case _: Park | _: Found => true

      private[EffectOutcome] def settledDraft: EffectAttemptClosingDraft = this match
        case Retry(attempt, _) => attempt
        case Terminal(attempt, _) => attempt
        case Park(_, parked) => parked
        case Reconcile(attempt, started) => attempt.getOrElse(started)
        case found: Found => found.reconciled(None)

      private[EffectOutcome] def namedCloses: List[Option[CarrierClose]] = this match
        case Retry(attempt, _) => List(attempt.carrierClose)
        case Terminal(attempt, _) => List(attempt.carrierClose)
        case Park(attempt, parked) => attempt.map(_.carrierClose).toList :+ parked.carrierClose
        case Reconcile(attempt, started) =>
          attempt.map(_.carrierClose).toList :+ started.carrierClose
        case _: Found => Nil

    object Closing:
      extension (found: Found)
        private[EffectOutcome] def reconciled(
            close: Option[CarrierClose]
        ): EventDraft.EffectReconciled =
          EventDraft.EffectReconciled(
            found.effect,
            found.attemptNumber,
            found.failed,
            found.reconciledAt,
            close
          )

    /** Throws `IllegalArgumentException` when `closing`'s drafts disagree on the attempt, the
      * effect or the retry, or already name a carrier close that `producer` must decide.
      */
    def apply(
        closing: Closing,
        error: String,
        at: Instant,
        bookkeepingFailure: Option[String],
        producer: CarrierAttempt
    ): Failed =
      val isConsistent = closing match
        case Closing.Retry(attempt, retryAt) => attempt.retryAt.contains(retryAt)
        case Closing.Terminal(attempt, _) => attempt.retryAt.isEmpty
        case Closing.Park(None, _) | Closing.Reconcile(None, _) | _: Closing.Found => true
        case Closing.Park(Some(attempt), parked) =>
          attempt.retryAt.isEmpty && attempt.trackedEffectId == parked.trackedEffectId &&
          attempt.attemptNumber == parked.attemptNumber
        case Closing.Reconcile(Some(attempt), started) =>
          attempt.retryAt.isEmpty && attempt.trackedEffectId == started.trackedEffectId
      if !isConsistent || closing.namedCloses.exists(_.isDefined) then
        throw new IllegalArgumentException(s"inconsistent effect failure closing: $closing")
      new Failed(closing, error, at, bookkeepingFailure, producer)

private[marcel] enum OperatorDecision extends EffectTransition:
  /** Settlement sets `resolved.isParkRepairSuperseded` from the effect row it commits against. */
  case Resolved(resolved: EventDraft.EffectReconciliationResolved, repairAttemptNumber: Option[Int])
  case Reconciling(started: EventDraft.EffectAutoReconciliationStarted)

  def effect: RefTo[TrackedEffect] = this match
    case Resolved(resolved, _) => resolved.trackedEffectId
    case Reconciling(started) => started.trackedEffectId

  def at: Instant = this match
    case Resolved(resolved, _) => resolved.resolvedAt
    case Reconciling(started) => started.startedAt

  def drafts(current: TrackedEffect): List[EventDraft] = this match
    case Resolved(resolved, _) =>
      List(resolved.copy(isParkRepairSuperseded = current.hasParkRepairMark))
    case Reconciling(started) => List(started)

  def repairTarget: Option[RepairTarget] = this match
    case Resolved(resolved, repairAttemptNumber) =>
      repairAttemptNumber.map(RepairTarget(resolved.trackedEffectId, _, resolved.resolvedAt))
    case Reconciling(_) => None

/** The claim of a carrier attempt that stops before its handler runs, and the job event ending it
  * when no outcome names the attempt its producer. `admits` runs under the writer lock.
  */
private[marcel] final case class UninvokedStart(
    claim: EventDraft.JobAttempted,
    jobEnd: EventDraft.JobFailed,
    admits: (TypedDb[Any], Instant) => IO[Boolean]
)

private[marcel] enum DecisionHook:
  /** Only a completion may declare file uploads. */
  case Completion(drafts: TypedDb[Any] => List[EventDraft])
  case Compensation(drafts: TypedDb[Any] => Either[JobError, List[EventDraft]])
  case Unrunnable(reason: String)

  case NoHook

private[marcel] final case class LocalFailure(reason: String, at: Instant)

private[marcel] enum Settlement:
  /** The outcome is durable. `localFailure` is the local problem for the caller to report; a
    * persisted repair mark, if any, can name another reason.
    */
  case Settled(localFailure: Option[LocalFailure])

  /** The expected effect, the settled attempt or the owner's lease no longer held; nothing
    * committed.
    */
  case Unsettled

  /** What the decision read changed before it committed; nothing committed. */
  case Stale

  /** The writer rejected the outcome; nothing committed. */
  case Refused(localFailure: LocalFailure, rejection: CommandRejectedError)

  /** An outcome append raised and may have committed; append no other outcome. */
  case Ambiguous(localFailure: LocalFailure, cause: Throwable)

/** Settles a tracked effect's provider outcome with its hook's drafts in one batch. Never calls the
  * provider; each call is independent.
  *
  * An outcome settles only the attempt [[Carrier.settledAttempt]] names, while the
  * [[ExpectedEffect]] holds. An [[EffectSettlement.Owner]] is the caller's own carrier attempt when
  * it is the producer; only an owner settles a failure that retries or a decision that needs a live
  * claim. A change to what the owner read to decide leaves the decision `Stale`; a change to the
  * hook's own reads reruns the hook on fresh state. A hook that cannot run, because its principal
  * cannot act or it fails, leaves the outcome settled alone with a repair mark. When the expected
  * effect or the owner's lease stops holding, only a provider success still settles, alone with a
  * repair mark; anything else ends `Unsettled`.
  *
  * Every method raises `IllegalArgumentException` before writing when the outcome and the expected
  * effect name different effects, when an owner is not the outcome's producer or not the effect's
  * carrier, or when a non-owner settles a retry.
  */
private[marcel] final class EffectSettlement(
    runtime: Runtime[IO, ?, ?, ?],
    append: InternalAppend,
    now: IO[Instant],
    seams: EffectSettlement.Seams = EffectSettlement.Seams()
):
  import EffectSettlement.*

  /** Commits `success`, a provider success or a reconciliation's finding, with `completion`'s
    * drafts. When `principal` raises, `completion` throws or is refused, or the writer rejects the
    * drafts, it tries to settle the success alone with a repair mark naming why. When an owner's
    * lease or expected effect stops holding while the effect still awaits its late success, it
    * settles that success with `completion` against the effect as it is now.
    */
  def settleSucceeded(
      success: EffectOutcome.Succeeded | EffectOutcome.Reconciled,
      completion: TypedDb[Any] => List[EventDraft],
      expected: ExpectedEffect,
      owner: Option[Owner],
      principal: IO[JobPrincipal]
  ): IO[Settlement] =
    val claim = Claim(expected, Some(success), owner)
    requireClaim(success, expected, owner) *> principal.attempt.flatMap {
      case Left(thrown) => settleCompletionFailure(success, preparationFailed(thrown), claim)
      case Right(principal) =>
        withCompletion(success, completion, claim, principal).flatMap {
          case Settlement.Unsettled if owner.isDefined =>
            lateSuccess(success, completion, principal, round = 1).flatMap {
              case Settlement.Unsettled =>
                settleCompletionFailure(success, OwnershipLostAfterSuccess, claim)
              case settled => IO.pure(settled)
            }
          case settled => IO.pure(settled)
        }
    }

  /** Commits `decision` with `hook`'s drafts while `expected` holds. A hook that cannot run, fails,
    * or drafts the writer rejects leave the decision alone with a repair mark naming why.
    */
  def settleDecision(
      decision: OperatorDecision,
      hook: DecisionHook,
      expected: ExpectedEffect,
      principal: JobPrincipal
  ): IO[Settlement] =
    val markedAt = decision.at
    val claim = Claim(expected, None, None)
    // A tracked read, so a concurrent repair mark retries the round.
    def decisionDrafts(raw: RawDb): List[EventDraft] =
      Carrier
        .effectRow(raw, decision.effect)
        .fold(throw new IllegalStateException(s"the claim admitted a missing ${decision.effect}"))(
          decision.drafts
        )
    requireDecision(decision, expected) *> withLedger { uploads =>
      def decisionBatch(db: TypedDb[Any]): IO[Either[Nothing, (List[EventDraft], Compensated)]] =
        hookDrafts(uploads, hook, principal, db).map { result =>
          val batch = Compensated(app = result.getOrElse(Nil), problem = result.left.toOption)
          val mark = batch.problem.flatMap(decision.repairMark(_, markedAt))
          Right((decisionDrafts(db.rawDb) ++ mark.toList ++ batch.app) -> batch)
        }
      guardedRounds(uploads, decisionBatch, claim, principal, seams.beforeAppend.map(Right(_)))
        .flatMap {
          case Left(DecisionStale) => IO.pure(Settlement.Stale)
          case Right(GuardedAppend.Appended(batch)) =>
            IO.pure(Settlement.Settled(batch.problem.map(LocalFailure(_, markedAt))))
          case Right(GuardedAppend.Rejected(batch, rejection)) =>
            val reason = JobError.rejectionReason(rejection)
            val mark = batch.markReason(reason).flatMap(decision.repairMark(_, markedAt))
            settledAlone(
              LocalFailure(batch.problem.getOrElse(reason), markedAt),
              batch.problem.map(LocalFailure(_, markedAt))
            )(appendKeepingMark(claim, raw => decisionDrafts(raw) ++ mark.toList))
          case Right(GuardedAppend.GuardLost) => IO.pure(Settlement.Unsettled)
          case Right(GuardedAppend.NotPrepared(never)) => never
        }
    }

  /** Commits `failure` with `always` and, when its closing runs a hook, `compensation`'s drafts,
    * while `owner` holds its carrier attempt. A compensation that throws or is refused leaves
    * `always` in the batch, and its reason joins the repair mark. When the writer rejects the
    * batch, it tries to settle the failure alone.
    */
  def settleFailed(
      failure: EffectOutcome.Failed,
      compensation: TypedDb[Any] => IO[Either[JobError, List[EventDraft]]],
      always: List[EventDraft],
      expected: ExpectedEffect,
      owner: Owner,
      principal: JobPrincipal
  ): IO[Settlement] =
    val markedAt = repairMarkFloor(failure)
    val claim = Claim(expected, Some(failure), Some(owner))
    def failureBatch(db: TypedDb[Any]): IO[Either[Nothing, (List[EventDraft], Compensated)]] =
      val appDrafts: IO[Either[(String, List[EventDraft]), List[EventDraft]]] =
        if !failure.closing.runsHook then IO.pure(Right(always))
        else
          JobError.terminalHookResult(IO.defer(compensation(db))).map {
            case Right(drafts) => Right(drafts ++ always)
            case Left(problem) => Left(problem -> always)
          }
      val admittedDrafts =
        if failure.closing.runsHook || always.nonEmpty then
          Runtime
            .asyncActorValidation(principal, db)
            .fold(rejected => IO.pure(Left(hookSkipped(rejected) -> Nil)), _ => appDrafts)
        else appDrafts
      admittedDrafts.map { result =>
        val problem = joined(failure.bookkeepingFailure.toList ++ result.left.toOption.map(_._1))
        val batch = Compensated(app = result.fold(_._2, identity), problem = problem)
        Right((settledDrafts(failure, claim, problem, markedAt, db.rawDb) ++ batch.app) -> batch)
      }
    requireClaim(failure, expected, Some(owner)) *> withLedger { uploads =>
      guardedRounds(uploads, failureBatch, claim, principal, seams.beforeAppend.map(Right(_)))
        .flatMap {
          case Left(DecisionStale) => IO.pure(Settlement.Stale)
          case Right(GuardedAppend.Appended(batch)) =>
            IO.pure(Settlement.Settled(batch.problem.map(LocalFailure(_, markedAt))))
          case Right(GuardedAppend.Rejected(batch, rejection)) =>
            val reason = JobError.rejectionReason(rejection)
            settledAlone(
              LocalFailure(batch.problem.getOrElse(reason), markedAt),
              batch.problem.map(LocalFailure(_, markedAt))
            )(appendOutcomeOnly(failure, batch.markReason(reason), markedAt, claim))
          case Right(GuardedAppend.GuardLost) => IO.pure(Settlement.Unsettled)
          case Right(GuardedAppend.NotPrepared(never)) => never
        }
    }

  /** Tries to append `outcome` alone, with a repair mark for `reason` unless the effect will retry.
    */
  def settleOutcomeOnly(
      outcome: EffectOutcome,
      reason: String,
      expected: ExpectedEffect,
      owner: Option[Owner]
  ): IO[Settlement] =
    val markedAt = repairMarkFloor(outcome)
    val localFailure = LocalFailure(reason, markedAt)
    val claim = Claim(expected, Some(outcome), owner)
    requireClaim(outcome, expected, owner) *> settledAlone(localFailure, Some(localFailure))(
      appendOutcomeOnly(outcome, Some(reason), markedAt, claim)
    )

  /** Commits `outcome` of a carrier attempt that stopped before its handler ran, together with
    * `start`'s claim of that attempt, while `expected` holds and `start` admits the claim;
    * `Unsettled` otherwise. No hook runs: an outcome that runs one gets a repair mark naming
    * `skippedHookReason`.
    */
  def settleUninvoked(
      outcome: EffectOutcome,
      skippedHookReason: String,
      expected: ExpectedEffect,
      start: UninvokedStart
  ): IO[Settlement] =
    val markedAt = repairMarkFloor(outcome)
    val localFailure = LocalFailure(skippedHookReason, markedAt)
    val mark = outcome.repairMark(skippedHookReason, markedAt)
    val drafts = start.claim :: Carrier.closingJob(
      outcome.drafts(CarrierClose.ProducedBy(outcome.producer)) ++ mark.toList,
      start.claim.trackedJobId,
      start.jobEnd
    )
    requireClaim(outcome, expected, None) *> settledAlone(
      localFailure,
      mark.map(_ => localFailure)
    )(
      append
        .when[Unit, Unit](
          (db, now) =>
            start
              .admits(db, now)
              .map(isAdmitted =>
                Either.cond(isAdmitted && expected.holdsIn(db.rawDb), drafts -> (), ())
              ),
          causation = Some(CausationId(start.claim.trackedJobId.value)),
          principal = JobPrincipal.unprivilegedSystem
        )
        .map(outcomeOnly)
    )

  private def withCompletion(
      success: EffectOutcome,
      completion: TypedDb[Any] => List[EventDraft],
      claim: Claim,
      principal: JobPrincipal
  ): IO[Settlement] =
    withLedger { uploads =>
      def successBatch(db: TypedDb[Any]): IO[Either[String, (List[EventDraft], Unit)]] =
        admitted(principal, db)(completionDrafts(uploads, completion, db)).map(
          _.map(app => (settledDrafts(success, claim, None, success.at, db.rawDb) ++ app) -> ())
        )
      val beforeAppend = seams.beforeAppend.attempt.map(_.left.map(preparationFailed))
      guardedRounds(uploads, successBatch, claim, principal, beforeAppend)
        .flatMap {
          case Left(DecisionStale) => IO.pure(Settlement.Stale)
          case Right(GuardedAppend.Appended(_)) => IO.pure(Settlement.Settled(None))
          case Right(GuardedAppend.NotPrepared(reason)) =>
            settleCompletionFailure(success, reason, claim)
          case Right(GuardedAppend.Rejected(_, rejection)) =>
            settleCompletionFailure(success, JobError.rejectionReason(rejection), claim)
          case Right(GuardedAppend.GuardLost) => IO.pure(Settlement.Unsettled)
        }
    }

  private def lateSuccess(
      success: EffectOutcome,
      completion: TypedDb[Any] => List[EventDraft],
      principal: JobPrincipal,
      round: Int
  ): IO[Settlement] =
    runtime.settledDb.flatMap { current =>
      val raw = current.rawDb
      val late = for
        effect <- Carrier.effectRow(raw, success.effect)
        settled <- settledOutcome(success, isClaimLive = false, raw)
        if settled.close == CarrierClose.ProducedAfterCarrierEnd(success.producer)
      yield Claim(ExpectedEffect.of(raw, effect), Some(success), None)
      late.fold(IO.pure(Settlement.Unsettled))(fresh =>
        withCompletion(success, completion, fresh, principal).flatMap {
          case Settlement.Unsettled if round < Runtime.MaxOptimisticRounds =>
            lateSuccess(success, completion, principal, round + 1)
          case settled => IO.pure(settled)
        }
      )
    }

  private final case class Compensated(app: List[EventDraft], problem: Option[String]):
    def markReason(rejection: String): Option[String] =
      problem.orElse(Option.when(app.nonEmpty)(rejection))

  private final case class Claim(
      expected: ExpectedEffect,
      outcome: Option[EffectOutcome],
      owner: Option[Owner]
  ):
    def effect: RefTo[TrackedEffect] = expected.effect

    def holdsIn(raw: RawDb): Boolean =
      expected.holdsIn(raw) &&
        outcome.forall(settledOutcome(_, isClaimLive = owner.isDefined, raw).isDefined)

  private def settledDrafts(
      outcome: EffectOutcome,
      claim: Claim,
      markReason: Option[String],
      markedAt: Instant,
      raw: RawDb
  ): List[EventDraft] =
    settledOutcome(outcome, isClaimLive = claim.owner.isDefined, raw)
      .getOrElse(
        throw new IllegalStateException(s"the claim admitted $outcome, which settles no attempt")
      )
      .drafts(claim.owner.map(_.attempt), markReason, markedAt)

  private def withLedger[A](use: StoredFileUploads.Ledger => IO[A]): IO[A] =
    StoredFileUploads.Ledger.scoped(runtime.uploadsInFlight, runtime.fileFields)(use)

  private def requireClaim(
      outcome: EffectOutcome,
      expected: ExpectedEffect,
      owner: Option[Owner]
  ): IO[Unit] =
    val mismatch =
      if outcome.effect != expected.effect then
        Some(s"settlement expected effect ${expected.effect.value}, not ${outcome.effect.value}")
      else
        owner.map(_.attempt) match
          case Some(attempt) if outcome.producer != attempt.carrierAttempt =>
            Some(s"producer ${outcome.producer} is not the owner ${attempt.carrierAttempt}")
          case Some(attempt) =>
            Carrier.carriedBy(attempt.job) match
              case None => Some(s"job ${attempt.job.id.value} is not an effect execution")
              case Some(carried) if carried != expected.effect =>
                Some(
                  s"carrier of effect ${carried.value} cannot settle effect ${outcome.effect.value}"
                )
              case Some(_) if expected.execution.linkedCarrier.exists(_ != attempt.job.id) =>
                Some(s"job ${attempt.job.id.value} is not the carrier of ${expected.execution}")
              case Some(_) => None
          case None =>
            outcome match
              case failure: EffectOutcome.Failed if failure.retryAt.isDefined =>
                Some("only the effect's carrier settles a failure that retries")
              case _: EffectOutcome.Failed | _: EffectOutcome.Succeeded |
                  _: EffectOutcome.Reconciled =>
                None
    mismatch.fold(IO.unit)(problem => IO.raiseError(new IllegalArgumentException(problem)))

  private def requireDecision(decision: OperatorDecision, expected: ExpectedEffect): IO[Unit] =
    IO.raiseWhen(decision.effect != expected.effect)(
      new IllegalArgumentException(
        s"settlement expected effect ${expected.effect.value}, not ${decision.effect.value}"
      )
    )

  private def completionDrafts(
      uploads: StoredFileUploads.Ledger,
      completion: TypedDb[Any] => List[EventDraft],
      db: TypedDb[Any]
  ): IO[Either[String, List[EventDraft]]] =
    blockingAppCode(uploads.evaluate(completion(db))(identity)).attempt.map {
      case Left(thrown) =>
        Left(
          s"provider succeeded, but its local completion threw: ${JobError.formatThrown(thrown)}"
        )
      case Right(Left(refusal)) =>
        Left(
          "provider succeeded, but its local completion was refused: " +
            JobError.rejectionReason(refusal.toRejection)
        )
      case Right(Right(drafts)) => Right(drafts)
    }

  private def hookDrafts(
      uploads: StoredFileUploads.Ledger,
      hook: DecisionHook,
      principal: JobPrincipal,
      db: TypedDb[Any]
  ): IO[Either[String, List[EventDraft]]] =
    hook match
      case DecisionHook.NoHook => IO.pure(Right(Nil))
      case DecisionHook.Unrunnable(reason) => IO.pure(Left(reason))
      case DecisionHook.Completion(drafts) =>
        admitted(principal, db)(completionDrafts(uploads, drafts, db))
      case DecisionHook.Compensation(drafts) =>
        admitted(principal, db)(JobError.terminalHookResult(blockingAppCode(drafts(db))))

  private def admitted(principal: JobPrincipal, db: TypedDb[Any])(
      run: => IO[Either[String, List[EventDraft]]]
  ): IO[Either[String, List[EventDraft]]] =
    Runtime
      .asyncActorValidation(principal, db)
      .fold(rejected => IO.pure(Left(hookSkipped(rejected))), _ => run)

  private def settleCompletionFailure(
      success: EffectOutcome,
      reason: String,
      claim: Claim
  ): IO[Settlement] =
    now.map(_ max repairMarkFloor(success)).flatMap { markedAt =>
      val localFailure = LocalFailure(reason, markedAt)
      seams.beforeKnownSuccessFallback.attempt.flatMap {
        case Left(seamError) =>
          appendLastResort(success, reason, markedAt, claim).flatMap {
            case OutcomeOnly.Appended => IO.pure(Settlement.Settled(Some(localFailure)))
            case OutcomeOnly.ClaimLost | OutcomeOnly.Stale | _: OutcomeOnly.Refused =>
              IO.raiseError(seamError)
          }
        case Right(_) =>
          settledAlone(localFailure, Some(localFailure))(
            appendOutcomeOnly(success, Some(reason), markedAt, claim)
          )
      }
    }

  private def settledAlone(localFailure: LocalFailure, reported: Option[LocalFailure])(
      appended: IO[OutcomeOnly]
  ): IO[Settlement] =
    appended.attempt.map {
      case Right(OutcomeOnly.Appended) => Settlement.Settled(reported)
      case Right(OutcomeOnly.ClaimLost) => Settlement.Unsettled
      case Right(OutcomeOnly.Stale) => Settlement.Stale
      case Right(OutcomeOnly.Refused(rejection)) => Settlement.Refused(localFailure, rejection)
      case Left(cause) => Settlement.Ambiguous(localFailure, cause)
    }

  private def guardedRounds[U, B](
      uploads: StoredFileUploads.Ledger,
      prepare: TypedDb[Any] => IO[Either[U, (List[EventDraft], B)]],
      claim: Claim,
      principal: JobPrincipal,
      beforeAppend: IO[Either[U, Unit]]
  ): IO[Either[DecisionStale.type, GuardedAppend[U, B]]] =
    def rejectUpload(batch: B)(refusal: Refusal): IO[GuardedAppend[U, B]] =
      IO.pure(GuardedAppend.Rejected(batch, refusal.toRejection))
    type Locked = Either[DecisionStale.type, GuardedAppend[U, B]]
    val lockedAttempt: IO[LockedRound[Locked]] =
      appendLocked[LockedPrepare[U, B], B](claim, principal, decisionStale = LockedPrepare.Stale)(
        db =>
          prepare(db).map {
            case Left(reason) => Left(LockedPrepare.Unprepared(reason))
            case Right((drafts, batch)) =>
              uploads
                .committable(drafts)
                .map(_ -> batch)
                .toRight(LockedPrepare.NeedsUpload(drafts, batch))
          }
      ).map {
        case GuardedAppend.NotPrepared(LockedPrepare.NeedsUpload(drafts, batch)) =>
          LockedRound.Unwritten(drafts, refusal => rejectUpload(batch)(refusal).map(Right(_)))
        case GuardedAppend.NotPrepared(LockedPrepare.Stale) =>
          LockedRound.Done(Left(DecisionStale))
        case GuardedAppend.NotPrepared(LockedPrepare.Unprepared(reason)) =>
          LockedRound.Done(Right(GuardedAppend.NotPrepared(reason)))
        case GuardedAppend.Appended(batch) => LockedRound.Done(Right(GuardedAppend.Appended(batch)))
        case GuardedAppend.Rejected(batch, rejection) =>
          LockedRound.Done(Right(GuardedAppend.Rejected(batch, rejection)))
        case GuardedAppend.GuardLost => LockedRound.Done(Right(GuardedAppend.GuardLost))
      }
    val lockedRound: IO[Locked] = beforeAppend.flatMap {
      case Left(reason) => IO.pure(Right(GuardedAppend.NotPrepared(reason)))
      case Right(_) => uploads.converge(runtime.fileStorage)(lockedAttempt)
    }
    def optimisticRound(
        round: Int,
        snapshot: IO[TrackingDb]
    ): IO[Either[DecisionStale.type, GuardedAppend[U, B]]] =
      snapshot.flatMap { tracking =>
        if !claim.holdsIn(TrackingDb.untracked(tracking.rawDb)) then
          IO.pure(Right(GuardedAppend.GuardLost))
        else
          prepare(tracking.db).flatMap {
            case Left(reason) => IO.pure(Right(GuardedAppend.NotPrepared(reason)))
            case Right((drafts, batch)) =>
              uploads.perform(drafts, runtime.fileStorage).flatMap {
                case Left(refusal) => rejectUpload(batch)(refusal).map(Right(_))
                case Right(rest) => fencedRound(round, rest, batch, tracking)
              }
          }
      }
    def fencedRound(
        round: Int,
        drafts: List[EventDraft],
        batch: B,
        tracking: TrackingDb
    ): IO[Either[DecisionStale.type, GuardedAppend[U, B]]] =
      beforeAppend.flatMap {
        case Left(reason) => IO.pure(Right(GuardedAppend.NotPrepared(reason)))
        case Right(_) =>
          appendFenced(claim, principal)(drafts, batch, tracking).flatMap {
            case GuardedAppend.NotPrepared(DecisionStale) => IO.pure(Left(DecisionStale))
            case GuardedAppend.NotPrepared(ReadConflict) =>
              if round < Runtime.MaxOptimisticRounds then optimisticRound(round + 1, freshSnapshot)
              else lockedRound
            case GuardedAppend.Appended(appended) =>
              IO.pure(Right(GuardedAppend.Appended(appended)))
            case GuardedAppend.Rejected(rejected, rejection) =>
              IO.pure(Right(GuardedAppend.Rejected(rejected, rejection)))
            case GuardedAppend.GuardLost => IO.pure(Right(GuardedAppend.GuardLost))
          }
      }
    optimisticRound(1, freshSnapshot)

  private def freshSnapshot: IO[TrackingDb] = runtime.settledDb.map(new TrackingDb(_))

  private def appendLocked[U, B](claim: Claim, principal: JobPrincipal, decisionStale: U)(
      prepare: TypedDb[Any] => IO[Either[U, (List[EventDraft], B)]]
  ): IO[GuardedAppend[U, B]] = claim.owner match
    case Some(owner) =>
      owner.attempt.appendOwned[U, B](
        (db, leaseUntil) =>
          if owner.isDecisionStale(leaseUntil, db.rawDb) then IO.pure(Left(decisionStale))
          else prepare(db),
        principal,
        claim.holdsIn
      )
    case None =>
      appendWhileClaimHolds[U, B](claim, principal)(db =>
        prepare(db).map(_.left.map(GuardedAppend.NotPrepared(_)))
      )

  private def appendFenced[B](claim: Claim, principal: JobPrincipal)(
      drafts: List[EventDraft],
      batch: B,
      fence: TrackingDb
  ): IO[GuardedAppend[ReadConflict.type | DecisionStale.type, B]] = claim.owner match
    case Some(owner) =>
      owner.attempt.appendOwned[ReadConflict.type | DecisionStale.type, B](
        (db, leaseUntil) =>
          IO.pure(
            if owner.isDecisionStale(leaseUntil, db.rawDb) then Left(DecisionStale)
            else if !owner.attempt.isFenceCurrent(fence, leaseUntil)(db.rawDb) then
              Left(ReadConflict)
            else Right(drafts -> batch)
          ),
        principal,
        claim.holdsIn
      )
    case None =>
      appendWhileClaimHolds[ReadConflict.type, B](claim, principal)(db =>
        IO.pure(
          Either.cond(
            !fence.isStaleAgainst(db.rawDb),
            drafts -> batch,
            GuardedAppend.NotPrepared(ReadConflict)
          )
        )
      )

  private def appendWhileClaimHolds[U, B](claim: Claim, principal: JobPrincipal)(
      prepare: TypedDb[Any] => IO[Either[GuardedAppend[U, Nothing], (List[EventDraft], B)]]
  ): IO[GuardedAppend[U, B]] =
    append
      .when[GuardedAppend[U, Nothing], B](
        (db, _) =>
          if claim.holdsIn(db.rawDb) then prepare(db)
          else IO.pure(Left(GuardedAppend.GuardLost)),
        causation = Some(CausationId(claim.effect.value)),
        principal = principal
      )
      .map {
        case Left(notAppended) => notAppended
        case Right(PreparedAppend(batch, Right(_))) => GuardedAppend.Appended(batch)
        case Right(PreparedAppend(batch, Left(rejection))) =>
          GuardedAppend.Rejected(batch, rejection)
      }

  private def appendOutcomeOnly(
      outcome: EffectOutcome,
      markReason: Option[String],
      markedAt: Instant,
      claim: Claim
  ): IO[OutcomeOnly] = claim.owner match
    case Some(owner) =>
      owner.attempt
        .appendOwned[DecisionStale.type, Unit](
          (db, leaseUntil) =>
            IO.pure(
              Either.cond(
                !owner.isDecisionStale(leaseUntil, db.rawDb),
                settledDrafts(outcome, claim, markReason, markedAt, db.rawDb) -> (),
                DecisionStale
              )
            ),
          JobPrincipal.unprivilegedSystem,
          claim.holdsIn
        )
        .flatMap {
          case GuardedAppend.Appended(_) => IO.pure(OutcomeOnly.Appended)
          case GuardedAppend.Rejected(_, rejection) => IO.pure(OutcomeOnly.Refused(rejection))
          case GuardedAppend.NotPrepared(DecisionStale) => IO.pure(OutcomeOnly.Stale)
          case GuardedAppend.GuardLost =>
            appendExactOutcome(owner.attempt, outcome, markReason, markedAt)
        }
    case None =>
      appendKeepingMark(claim, settledDrafts(outcome, claim, markReason, markedAt, _))

  private def appendLastResort(
      outcome: EffectOutcome,
      markReason: String,
      markedAt: Instant,
      claim: Claim
  ): IO[OutcomeOnly] = claim.owner match
    case Some(owner) => appendExactOutcome(owner.attempt, outcome, Some(markReason), markedAt)
    case None =>
      appendKeepingMark(claim, settledDrafts(outcome, claim, Some(markReason), markedAt, _))

  private def appendKeepingMark(claim: Claim, drafts: RawDb => List[EventDraft]): IO[OutcomeOnly] =
    append
      .when[Unit, Unit](
        (db, _) => IO.pure(Either.cond(claim.holdsIn(db.rawDb), drafts(db.rawDb) -> (), ())),
        causation = Some(CausationId(claim.effect.value)),
        principal = JobPrincipal.unprivilegedSystem
      )
      .map(outcomeOnly)

  private def appendExactOutcome(
      owner: OwnedJobAttempt,
      outcome: EffectOutcome,
      markReason: Option[String],
      markedAt: Instant
  ): IO[OutcomeOnly] =
    append
      .when[Unit, Unit](
        (db, _) =>
          IO.pure(
            settledOutcome(outcome, isClaimLive = false, db.rawDb)
              .map(_.drafts(Some(owner), markReason, markedAt) -> ())
              .toRight(())
          ),
        causation = Some(CausationId(owner.job.id.value)),
        principal = JobPrincipal.unprivilegedSystem
      )
      .map(outcomeOnly)

private[marcel] object EffectSettlement:
  /** Test hooks: `beforeAppend` runs before each append of a prepared batch, and
    * `beforeKnownSuccessFallback` before a success settles alone.
    */
  final case class Seams(
      beforeAppend: IO[Unit] = IO.unit,
      beforeKnownSuccessFallback: IO[Unit] = IO.unit
  )

  /** The caller's own carrier attempt, and what it read to decide when the decision rests on reads;
    * a change to those reads leaves the decision `Stale`.
    */
  final case class Owner(attempt: OwnedJobAttempt, decidedFrom: Option[TrackingDb] = None):
    private[EffectSettlement] def isDecisionStale(leaseUntil: Instant, raw: RawDb): Boolean =
      decidedFrom.exists(read => !attempt.isFenceCurrent(read, leaseUntil)(raw))

  private case object DecisionStale

  private enum LockedPrepare[+U, +B]:
    case NeedsUpload(drafts: List[EventDraft], batch: B)
    case Stale
    case Unprepared(reason: U)

  private enum OutcomeOnly:
    case Appended, ClaimLost, Stale
    case Refused(rejection: CommandRejectedError)

  private def outcomeOnly(appended: Either[Unit, PreparedAppend[Unit]]): OutcomeOnly =
    appended match
      case Left(_) => OutcomeOnly.ClaimLost
      case Right(PreparedAppend(_, Right(_))) => OutcomeOnly.Appended
      case Right(PreparedAppend(_, Left(rejection))) => OutcomeOnly.Refused(rejection)

  private val OwnershipLostAfterSuccess =
    "provider succeeded after carrier ownership was lost; local completion requires repair"
  private val AnsweredDuringReconciliation =
    "the provider answered while the effect's reconciliation job was looking up the outcome"

  private def preparationFailed(thrown: Throwable): String =
    s"provider succeeded but local completion preparation failed: ${JobError.formatThrown(thrown)}"

  private def hookSkipped(rejected: String): String =
    s"the hook did not run because its principal cannot act: $rejected"

  private def joined(reasons: List[String]): Option[String] =
    Option.when(reasons.nonEmpty)(reasons.mkString("; "))

  private final case class SettledOutcome(
      outcome: EffectOutcome,
      close: CarrierClose,
      superseded: Option[EventDraft]
  ):
    def drafts(
        owner: Option[OwnedJobAttempt],
        markReason: Option[String],
        markedAt: Instant
    ): List[EventDraft] =
      owner.flatMap(retryOf(_, outcome)).toList ++ outcome.drafts(close) ++ superseded.toList ++
        markReason.flatMap(outcome.repairMark(_, markedAt)).toList

  // Untracked: the claim already guards the effect and its carrier.
  private def settledOutcome(
      outcome: EffectOutcome,
      isClaimLive: Boolean,
      raw: RawDb
  ): Option[SettledOutcome] =
    val untracked = TrackingDb.untracked(raw)
    for
      effect <- Carrier.effectRow(untracked, outcome.effect)
      settled <- Carrier
        .settledAttempt(untracked, effect, outcome.producer, outcome.answer)
        .toOption
      if isClaimLive || settled.authority == SettleAuthority.ProviderAnswer
      exact <- outcome.settling(effect, settled.attemptNumber)
    yield SettledOutcome(
      exact,
      settled.close,
      supersededReconciliation(untracked, effect, settled.close, exact.at)
    )

  private def supersededReconciliation(
      raw: RawDb,
      effect: TrackedEffect,
      close: CarrierClose,
      at: Instant
  ): Option[EventDraft] =
    (effect.execution, close) match
      case (ExecutionLink.Reconciling(job), _: CarrierClose.ProducedAfterCarrierEnd)
          if Carrier.isActive(raw, job, effect.id) =>
        Some(EventDraft.JobCancelled(job, AnsweredDuringReconciliation, at))
      case _ => None

  private def retryOf(owner: OwnedJobAttempt, outcome: EffectOutcome): Option[EventDraft] =
    outcome match
      case failure: EffectOutcome.Failed =>
        failure.retryAt.map(retryAt =>
          EventDraft.JobFailed(
            owner.job.id,
            owner.attemptNumber,
            failure.error,
            failure.at,
            Some(retryAt)
          )
        )
      case _: EffectOutcome.Succeeded | _: EffectOutcome.Reconciled => None

  // The writer rejects a mark earlier than the recorded outcome of its attempt.
  private def repairMarkFloor(transition: EffectTransition): Instant =
    transition.repairTarget.fold(transition.at)(_.settledAt)
