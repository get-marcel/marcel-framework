package marcel.jobs

import java.time.Instant

import io.circe.Json
import marcel.async.*
import marcel.core.*
import marcel.effects.*
import marcel.i18n.I18nCatalogs
import marcel.read.*
import marcel.runtime.*

private[marcel] enum ReconciliationStep:
  case Found(success: EffectOutcome.Reconciled, completion: TypedDb[Any] => List[EventDraft])
  case Close(failure: EffectOutcome.Failed, incident: String)

  // Settling without a hook requires a repair mark.
  case SettleAlone(outcome: EffectOutcome, reason: String)
  case LookAgain(detail: String, retryAt: Instant)

/** Each carrier attempt looks the call up at most once, within the handler's policy, and never
  * resends it. A person's confirmed success gets one lookup.
  */
final class EffectReconciliationJobHandler[Ports](
    effectHandlers: EffectHandlerRegistry[Ports],
    i18n: I18nCatalogs
) extends JobHandler[Any, Ports, EffectExecution](BuiltInJobTypes.EffectReconciliation):

  override def retryPolicy: RetryPolicy = RetryPolicy.none

  override private[marcel] def systemWriteScopeFromJson(
      payload: Json,
      db: TypedDb[Any]
  ): AsyncWriteScope =
    EffectExecution
      .decodePayload(payload)
      .toOption
      .flatMap(job => reconciling(job.trackedEffectId, db.rawDb))
      .flatMap(effect => effectHandlers.handlerFor(effect.effectType))
      .fold(AsyncWriteScope.none)(_.systemWriteScope)

  override private[marcel] def uninvokedSettlement(
      job: EffectExecution,
      ctx: JobCtx,
      failure: PreInvocationFailure,
      failedAt: Instant
  )(using db: TypedDb[Any]): UninvokedSettlement =
    reconciliationOf(job, ctx, db.rawDb).fold(UninvokedSettlement.Bookkeeping(Nil)) {
      reconciliation =>
        UninvokedSettlement.Outcome(reconciliation.trigger match
          case AutoReconciliationTrigger.UnknownOutcome(cause) =>
            reconciliation.parked(cause, failure.blockedLookup, failedAt)
          case _: AutoReconciliationTrigger.OperatorConfirmedSuccess =>
            reconciliation.confirmed(failedAt))
    }

  override private[marcel] def handleTrackedFromJson(
      job: TrackedJob,
      ctx: JobCtx,
      ports: Ports,
      db: TypedDb[Any]
  )(using IdempotentWriteEffect): JobRun =
    EffectExecution
      .decodePayload(job.payload)
      .toOption
      .flatMap(reconciliationOf(_, ctx, db.rawDb)) match
      case None =>
        JobRun.WholeJob(Left(JobError.Permanent("the effect no longer awaits this reconciliation")))
      case Some(reconciliation) =>
        def gaveUp(why: GaveUp, detail: String) =
          JobRun.Reconciliation(at => givenUp(reconciliation, why, detail, at))
        val noLongerAutomatic = gaveUp(
          GaveUp.NoLongerAutomatic,
          "the effect's handler no longer declares automatic reconciliation"
        )
        effectHandlers.boundHandlerFor(reconciliation.effect.effectType, ports) match
          case None => noLongerAutomatic
          case Some(bound) =>
            bound.reconciliationMode(reconciliation.effect) match
              case ReconciliationMode.Manual => noLongerAutomatic
              case ReconciliationMode.Unrunnable(detail) => gaveUp(GaveUp.CannotRunLookup, detail)
              case ReconciliationMode.Automatic(policy, _)
                  if !reconciliation.hasLookupLeft(policy) =>
                gaveUp(GaveUp.PolicyEnded, "every lookup the policy allows ran")
              case ReconciliationMode.Automatic(policy, lookup) =>
                val answer = lookup(reconciliation.effectCtx, bound.ports, db)
                JobRun.Reconciliation(at => step(reconciliation, policy, answer, at))

  override private[marcel] def closingHookFromJson(
      payload: Json,
      ctx: JobCtx,
      closing: EffectOutcome.Failed.Closing,
      db: TypedDb[Any]
  ): Either[JobError, List[EventDraft]] =
    EffectExecution
      .decodePayload(payload)
      .left
      .map(error => JobError.Permanent(s"payload decode failed for $jobType: ${error.getMessage}"))
      .flatMap(job =>
        (for
          effect <- reconciling(job.trackedEffectId, db.rawDb)
          attempt <- effect.unknownAttempt
          hook <- closing.hook(effect)
        yield hook.drafts(
          effect,
          EffectCtx.forAttempt(effect, attempt, i18n),
          effectHandlers.handlerFor(effect.effectType),
          db
        )).getOrElse(Right(Nil))
      )

  private def step(
      reconciliation: PendingReconciliation,
      policy: RetryPolicy,
      answer: LookupAnswer,
      at: Instant
  ): ReconciliationStep =
    def notFound(detail: String) =
      reconciliation.nextLookupAt(policy) match
        case Some(retryAt) => ReconciliationStep.LookAgain(detail, retryAt)
        case None => givenUp(reconciliation, GaveUp.PolicyEnded, detail, at)
    answer match
      case LookupAnswer.Succeeded(completion) =>
        ReconciliationStep.Found(
          reconciliation.reconciled(ReconciliationFinding.ProviderSucceeded, at),
          completion.drafts
        )
      case LookupAnswer.Failed(error) =>
        ReconciliationStep.Close(
          reconciliation.found(error, at),
          s"reconciliation found that the provider call failed: ${error.description}"
        )
      case LookupAnswer.NoRecord => notFound("the provider has no record of the call")
      case LookupAnswer.Unanswered(failure) => notFound(s"the lookup failed: $failure")
      case LookupAnswer.Threw(thrown) =>
        notFound(s"the lookup threw: ${JobError.formatThrown(thrown)}")

  private def givenUp(
      reconciliation: PendingReconciliation,
      why: GaveUp,
      detail: String,
      at: Instant
  ): ReconciliationStep =
    reconciliation.trigger match
      case AutoReconciliationTrigger.UnknownOutcome(cause) =>
        ReconciliationStep.Close(
          reconciliation.parked(cause, why, at),
          s"automatic reconciliation gave up ($why): $detail"
        )
      case _: AutoReconciliationTrigger.OperatorConfirmedSuccess =>
        ReconciliationStep.SettleAlone(
          reconciliation.confirmed(at),
          OperatorResolution.ConfirmedResultUnknown
        )

  // Untracked: carrier bookkeeping must not join the app read set.
  private def reconciling(id: RefTo[TrackedEffect], raw: RawDb): Option[TrackedEffect] =
    Carrier.effectRow(TrackingDb.untracked(raw), id)

  private def reconciliationOf(
      job: EffectExecution,
      ctx: JobCtx,
      raw: RawDb
  ): Option[PendingReconciliation] =
    for
      effect <- reconciling(job.trackedEffectId, raw)
      if effect.execution == ExecutionLink.Reconciling(ctx.trackedJobId)
      trigger <- effect.status match
        case EffectStatus.AutoReconciling(trigger, _) => Some(trigger)
        case _ => None
      attempt <- effect.unknownAttempt
    yield PendingReconciliation(
      effect,
      attempt,
      trigger,
      CarrierAttempt(ctx.trackedJobId, ctx.attemptNumber),
      ctx.startedAt,
      EffectCtx.forAttempt(effect, attempt, i18n)
    )

private final case class PendingReconciliation(
    effect: TrackedEffect,
    attempt: EffectAttempt,
    trigger: AutoReconciliationTrigger,
    producer: CarrierAttempt,
    lookupStartedAt: Instant,
    effectCtx: EffectCtx
):
  def reconciled(
      finding: ReconciliationFinding.ProviderSucceeded.type |
        ReconciliationFinding.OperatorConfirmedUnverified.type,
      at: Instant
  ): EffectOutcome.Reconciled =
    EffectOutcome.Reconciled(effect.id, attempt.attemptNumber, finding, at, producer)

  def confirmed(at: Instant): EffectOutcome.Reconciled =
    reconciled(ReconciliationFinding.OperatorConfirmedUnverified, at)

  def found(error: EncodedKnownError, at: Instant): EffectOutcome.Failed =
    EffectOutcome.Failed(
      EffectOutcome.Failed.Closing.Found(
        effect.id,
        attempt.attemptNumber,
        ReconciliationFinding.ProviderFailed(error.description, error.json),
        at
      ),
      error.description,
      at,
      None,
      producer
    )

  // The park reason reaches app users; keep lookup diagnostics in incidents.
  def parked(cause: ParkCause, why: GaveUp, at: Instant): EffectOutcome.Failed =
    val reason = s"automatic reconciliation gave up: ${PendingReconciliation.describe(why)}"
    EffectOutcome.Failed(
      EffectOutcome.Failed.Closing.Park(
        None,
        EventDraft.EffectNeedsManualReconciliation(
          trackedEffectId = effect.id,
          attemptNumber = attempt.attemptNumber,
          parkReason = ManualParkReason.AutomaticGaveUp(cause, why),
          reason = reason,
          detectedAt = at
        )
      ),
      reason,
      at,
      None,
      producer
    )

  def hasLookupLeft(policy: RetryPolicy): Boolean =
    trigger match
      case _: AutoReconciliationTrigger.UnknownOutcome =>
        producer.attemptNumber <= policy.maxAttempts
      case _: AutoReconciliationTrigger.OperatorConfirmedSuccess => producer.attemptNumber == 1

  def nextLookupAt(policy: RetryPolicy): Option[Instant] =
    trigger match
      case _: AutoReconciliationTrigger.UnknownOutcome =>
        policy.nextRetryAt(producer.attemptNumber, lookupStartedAt)
      case _: AutoReconciliationTrigger.OperatorConfirmedSuccess => None

private object PendingReconciliation:
  def describe(why: GaveUp): String = why match
    case GaveUp.PolicyEnded => "the provider had no answer by the last lookup"
    case GaveUp.PrincipalGone => "the account the effect runs as can no longer act"
    case GaveUp.NoLongerAutomatic => "the handler no longer looks outcomes up"
    case GaveUp.CannotRunLookup => "the lookup cannot run"
