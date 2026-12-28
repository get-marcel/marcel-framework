package marcel.jobs

import java.time.Instant

import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.MarcelEntity
import marcel.policy.RowKey

/** One attempt of a tracked effect's carrier, the effect job that runs the effect or reconciles its
  * unknown outcome. The attempt number is the job's, which can differ from the effect attempt's.
  */
final case class CarrierAttempt(carrier: RefTo[TrackedJob], attemptNumber: Int) derives MarcelCodec

enum CarrierClose derives MarcelCodec:
  /** `attempt` decided the outcome while its carrier still carried the effect. The event ends that
    * carrier, records the outcome on `attempt` and supersedes the carrier's other open attempts.
    */
  case ProducedBy(attempt: CarrierAttempt)

  /** `attempt` made the at-most-once call whose outcome a recovery declared unknown, and its
    * provider answered success after its carrier had ended.
    */
  case ProducedAfterCarrierEnd(attempt: CarrierAttempt)

  /** `attempt` held the provider-idempotent attempt, but its carrier ended before the outcome was
    * known.
    */
  case Lost(attempt: CarrierAttempt)

  /** `attempt` decided the outcome, and a later job event ended its carrier. Only logs written
    * before 116.0.0 hold it.
    */
  case LegacyDecidedBy(attempt: CarrierAttempt)

private[marcel] enum AttemptEnd:
  case Succeeded
  case Failed(isOutcomeUnknown: Boolean, hasRetry: Boolean)
  case Parked
  case AutoReconciliationStarted
  case Reconciled

  def isRetry: Boolean = this match
    case Failed(_, hasRetry) => hasRetry
    case Succeeded | Parked | AutoReconciliationStarted | Reconciled => false

  def answer: ProducerAnswer = this match
    case Succeeded => ProducerAnswer.Success
    case Failed(false, _) => ProducerAnswer.DefiniteFailure
    case Failed(true, _) | Parked | AutoReconciliationStarted => ProducerAnswer.Undecided
    case Reconciled => ProducerAnswer.Finding

private[marcel] object AttemptEnd:
  def of(closing: EffectAttemptClosingDraft): AttemptEnd = closing match
    case _: EventDraft.EffectAttemptSucceeded => Succeeded
    case failed: EventDraft.EffectAttemptFailed =>
      Failed(failed.outcomeUnknown, hasRetry = failed.retryAt.isDefined)
    case _: EventDraft.EffectNeedsManualReconciliation => Parked
    case _: EventDraft.EffectAutoReconciliationStarted => AutoReconciliationStarted
    case _: EventDraft.EffectReconciled => Reconciled

private[marcel] enum ProducerAnswer:
  case Success
  case DefiniteFailure
  case Undecided
  case Finding

private[marcel] final case class SettledAttempt(
    attemptNumber: Int,
    close: CarrierClose,
    authority: SettleAuthority
)

private[marcel] enum SettleAuthority:
  /** The provider's success on the call the producer made, which stands after its lease lapses. */
  case ProviderAnswer

  /** A decision that holds only while the producer's claim on its carrier attempt is live. */
  case LiveClaim

private[marcel] enum CarrierEnd:
  case Succeeded(at: Instant)
  case Failed(reason: String, at: Instant)

  def status: JobStatus = this match
    case Succeeded(at) => JobStatus.Succeeded(at)
    case Failed(reason, at) => JobStatus.Failed(reason, at)

  def attemptOutcome: JobAttemptOutcome = this match
    case Succeeded(at) => JobAttemptOutcome.Succeeded(at)
    case Failed(reason, at) => JobAttemptOutcome.FailedAttempt(reason, at)

private[marcel] final case class CarrierClosing(producer: CarrierAttempt, end: CarrierEnd):
  /** Leaves outcomes that `job` already recorded untouched. */
  def closedJob(job: TrackedJob, closedAt: Instant): TrackedJob =
    job.copy(
      status = end.status,
      attempts = job.attempts.map(attempt =>
        if attempt.outcome.isDefined then attempt
        else if attempt.attemptNumber == producer.attemptNumber then
          attempt.copy(outcome = Some(end.attemptOutcome))
        else attempt.copy(outcome = Some(JobAttemptOutcome.Superseded(closedAt)))
      )
    )

/** A tracked effect has at most one active carrier, the effect job its [[ExecutionLink]] names; a
  * closed effect has none, since running one could repeat an external effect that already settled.
  */
object Carrier:

  /** None for a terminal job, any other job type, or an undecodable payload. */
  private[marcel] def carriedBy(job: TrackedJob): Option[RefTo[TrackedEffect]] =
    Option.when(!job.status.isTerminal)(job).flatMap(EffectJob.of).map(_.effect)

  private[marcel] def requestedFor(request: Event.JobRequested): Option[EffectJob] =
    EffectJob.of(request.jobType, request.payload)

  private[marcel] def isActive(
      raw: RawDb,
      job: RefTo[TrackedJob],
      effect: RefTo[TrackedEffect]
  ): Boolean =
    jobRow(raw, job).flatMap(carriedBy).contains(effect)

  private[marcel] def activeOf(raw: RawDb, effect: TrackedEffect): Option[RefTo[TrackedJob]] =
    effect.execution.linkedCarrier.filter(isActive(raw, _, effect.id))

  /** The carrier attempt that made `effect`'s open provider attempt, when the carrier linked to
    * decide that attempt is no longer active.
    */
  private[marcel] def lostAttempt(raw: RawDb, effect: TrackedEffect): Option[CarrierAttempt] =
    effect.execution.openAttemptMaker.filter(_ => activeOf(raw, effect).isEmpty)

  private[marcel] def requestedLink(
      raw: RawDb,
      effect: TrackedEffect,
      job: EffectJob,
      jobId: RefTo[TrackedJob]
  ): Option[ExecutionLink] =
    job match
      case _: EffectJob.Reconciliation =>
        Option.when(effect.status.isAutoReconciling && activeOf(raw, effect).isEmpty)(
          ExecutionLink.Reconciling(jobId)
        )
      case _: EffectJob.Execution if effect.status.isTerminal || effect.status.isAutoReconciling =>
        None
      case _: EffectJob.Execution =>
        (lostAttempt(raw, effect), effect.execution) match
          case (Some(lost), _) =>
            Option.when(effect.deliveryMode == EffectDeliveryMode.AtMostOnce)(
              ExecutionLink.Recovering(lost, jobId)
            )
          case (None, ExecutionLink.Idle | _: ExecutionLink.Queued) =>
            Some(ExecutionLink.Queued(jobId))
          case (
                None,
                _: ExecutionLink.Attempting | _: ExecutionLink.Recovering |
                _: ExecutionLink.Reconciling
              ) =>
            None

  private[marcel] def requestError(
      raw: RawDb,
      effect: TrackedEffect,
      job: EffectJob
  ): Option[String] =
    activeOf(raw, effect) match
      case Some(active) => Some(s"cannot request a carrier while carrier ${active.value} is active")
      case None =>
        job match
          case _: EffectJob.Reconciliation =>
            Option.unless(effect.status.isAutoReconciling)(
              s"only an AutoReconciling effect gets a reconciliation job, not ${effect.status}"
            )
          case _: EffectJob.Execution if effect.status.isAutoReconciling =>
            Some("an AutoReconciling effect never calls its provider again")
          case _: EffectJob.Execution =>
            lostAttempt(raw, effect)
              .filter(_ => effect.deliveryMode == EffectDeliveryMode.ProviderIdempotent)
              .map(lost =>
                s"close the lost provider-idempotent attempt $lost before requesting its replacement"
              )

  /** Every job in `raw` that actively carries `effect`, linked or not. */
  private[marcel] def activeCarriers(raw: RawDb, effect: RefTo[TrackedEffect]): List[TrackedJob] =
    val keys = EffectJob.jobTypes.toList.map(jobType =>
      TrackedJobKey.PendingAnd(TrackedJobKey.OfType(jobType))
    )
    TrackedJobKey.jobsIn(raw, keys*).flatMap(_._2.toOption).filter(carriedBy(_).contains(effect))

  private[marcel] def isOpenAttempt(raw: RawDb, attempt: CarrierAttempt): Boolean =
    jobRow(raw, attempt.carrier).exists(
      _.attempts.exists(open => open.attemptNumber == attempt.attemptNumber && open.outcome.isEmpty)
    )

  private[marcel] def producerOf(draft: EventDraft): Option[CarrierAttempt] = draft match
    case succeeded: EventDraft.EffectAttemptSucceeded => produced(succeeded.carrierClose)
    case failed: EventDraft.EffectAttemptFailed => produced(failed.carrierClose)
    case parked: EventDraft.EffectNeedsManualReconciliation => produced(parked.carrierClose)
    case started: EventDraft.EffectAutoReconciliationStarted => produced(started.carrierClose)
    case reconciled: EventDraft.EffectReconciled => produced(reconciled.carrierClose)
    case _ => None

  /** `job` closes once: by a draft naming it the producer, else by `close`. */
  private[marcel] def closingJob(
      drafts: List[EventDraft],
      job: RefTo[TrackedJob],
      close: EventDraft
  ): List[EventDraft] =
    if drafts.exists(producerOf(_).exists(_.carrier == job)) then drafts else drafts :+ close

  private[marcel] def closedBy(event: Event): Option[CarrierClosing] = event match
    case succeeded: Event.EffectAttemptSucceeded =>
      produced(succeeded.carrierClose).map(
        CarrierClosing(_, CarrierEnd.Succeeded(succeeded.finishedAt))
      )
    case failed: Event.EffectAttemptFailed =>
      produced(failed.carrierClose).map(
        CarrierClosing(_, CarrierEnd.Failed(failed.error, failed.finishedAt))
      )
    case parked: Event.EffectNeedsManualReconciliation =>
      produced(parked.carrierClose).map(
        CarrierClosing(_, CarrierEnd.Failed(parked.reason, parked.detectedAt))
      )
    case started: Event.EffectAutoReconciliationStarted =>
      produced(started.carrierClose).map(
        CarrierClosing(_, CarrierEnd.Failed(started.reason, started.startedAt))
      )
    case reconciled: Event.EffectReconciled =>
      produced(reconciled.carrierClose).map(
        CarrierClosing(_, CarrierEnd.Succeeded(reconciled.reconciledAt))
      )
    case _ => None

  /** Why `close` cannot accompany `end` of `effect`'s provider attempt `attemptNumber` in `raw`. */
  private[marcel] def closeErrors(
      raw: RawDb,
      effect: TrackedEffect,
      attemptNumber: Int,
      close: Option[CarrierClose],
      end: AttemptEnd
  ): List[String] =
    lostAttempt(raw, effect) match
      case Some(lost) => lostErrors(effect, lost, close, end)
      case None =>
        close match
          case None => unnamedErrors(raw, effect, end)
          case Some(CarrierClose.ProducedBy(producer)) =>
            namedErrors(raw, effect, attemptNumber, producer, close, end)
          case Some(CarrierClose.ProducedAfterCarrierEnd(producer)) =>
            namedErrors(raw, effect, attemptNumber, producer, close, end)
          case Some(lost: CarrierClose.Lost) => List(s"this effect lost no carrier for $lost")
          case Some(legacy: CarrierClose.LegacyDecidedBy) =>
            List(s"only logs written before 116.0.0 name $legacy")

  private def unnamedErrors(raw: RawDb, effect: TrackedEffect, end: AttemptEnd): List[String] =
    effect.execution match
      case _: ExecutionLink.Recovering =>
        List(s"only a park by its recovering carrier decides ${effect.execution}")
      case _: ExecutionLink.Reconciling =>
        List(s"only its reconciliation job or a late provider answer decides ${effect.execution}")
      case ExecutionLink.Idle | _: ExecutionLink.Queued | _: ExecutionLink.Attempting =>
        activeOf(raw, effect)
          .filterNot(_ => end.isRetry)
          .map(job => s"closing this effect must name a producing attempt of carrier ${job.value}")
          .toList

  private def namedErrors(
      raw: RawDb,
      effect: TrackedEffect,
      attemptNumber: Int,
      producer: CarrierAttempt,
      close: Option[CarrierClose],
      end: AttemptEnd
  ): List[String] =
    val retry = Option.when(end.isRetry)(
      s"a retry keeps its active carrier and must not name $producer"
    )
    val decision = settledAttempt(raw, effect, producer, end.answer) match
      case Left(why) => List(why)
      case Right(settled) =>
        List(
          Option.unless(close.contains(settled.close))(
            s"$producer must be named ${settled.close}, not ${close.mkString}"
          ),
          Option.unless(settled.attemptNumber == attemptNumber)(
            s"$producer settles attempt ${settled.attemptNumber}, not $attemptNumber"
          )
        ).flatten
    retry.toList ++ decision

  private def lostErrors(
      effect: TrackedEffect,
      lost: CarrierAttempt,
      close: Option[CarrierClose],
      end: AttemptEnd
  ): List[String] =
    effect.deliveryMode match
      case EffectDeliveryMode.ProviderIdempotent =>
        List(
          Option.unless(close.contains(CarrierClose.Lost(lost)))(
            s"the carrier of $lost ended while it held the provider attempt; the event must " +
              s"name that attempt lost, not $close"
          ),
          Option.unless(end == AttemptEnd.Failed(isOutcomeUnknown = true, hasRetry = true))(
            s"a lost provider-idempotent attempt ends only as an outcome-unknown failure that " +
              s"retries, not $end"
          )
        ).flatten
      case EffectDeliveryMode.AtMostOnce =>
        List(
          s"the carrier deciding $lost ended; only a recovering carrier requested for it " +
            "decides a lost at-most-once attempt"
        )

  /** The provider attempt of `effect` that `producer`'s `answer` settles in `raw` and the authority
    * that settlement needs, or why it settles none. Only a provider success stands after the
    * producer's lease lapses: on the call it holds, on a provider-idempotent call it reopened under
    * the same key, or late on an at-most-once call a recovery declared unknown. Every other answer
    * needs a live claim of its carrier's latest attempt.
    */
  private[marcel] def settledAttempt(
      raw: RawDb,
      effect: TrackedEffect,
      producer: CarrierAttempt,
      answer: ProducerAnswer
  ): Either[String, SettledAttempt] =
    if isActive(raw, producer.carrier, effect.id) && isOpenAttempt(raw, producer) then
      carriedAttempt(raw, effect, producer, answer)
        .map((attemptNumber, authority) =>
          SettledAttempt(attemptNumber, CarrierClose.ProducedBy(producer), authority)
        )
        .toRight(s"$producer's $answer settles no attempt of this effect under ${effect.execution}")
    else
      lateAnswerAttempt(effect, producer, answer)
        .map(
          SettledAttempt(
            _,
            CarrierClose.ProducedAfterCarrierEnd(producer),
            SettleAuthority.ProviderAnswer
          )
        )
        .toRight(
          s"$producer is not an open attempt of this effect's active carrier, and its $answer " +
            "is not a late success on an attempt a recovery declared unknown"
        )

  private def carriedAttempt(
      raw: RawDb,
      effect: TrackedEffect,
      producer: CarrierAttempt,
      answer: ProducerAnswer
  ): Option[(Int, SettleAuthority)] =
    def isLatestOf(carrier: RefTo[TrackedJob]) =
      producer.carrier == carrier && isLatestAttempt(raw, producer)
    val openAttempt = effect.attempts.find(_.outcome.isEmpty).map(_.attemptNumber)
    def decided(attempt: Option[Int], isSettled: Boolean) =
      attempt.filter(_ => isSettled).map(_ -> SettleAuthority.LiveClaim)
    (effect.execution, answer) match
      case (ExecutionLink.Attempting(held), ProducerAnswer.Success) =>
        openAttempt
          .filter(_ => producer == held || isReopenedUnderSameKey(effect, producer))
          .map(_ -> SettleAuthority.ProviderAnswer)
      case (ExecutionLink.Attempting(held), ProducerAnswer.DefiniteFailure) =>
        decided(openAttempt, producer == held && isLatestOf(held.carrier))
      case (ExecutionLink.Attempting(held), ProducerAnswer.Undecided) =>
        decided(openAttempt, isLatestOf(held.carrier))
      case (ExecutionLink.Recovering(_, carrier), ProducerAnswer.Undecided) =>
        decided(openAttempt, isLatestOf(carrier))
      case (ExecutionLink.Queued(carrier), ProducerAnswer.Undecided) =>
        decided(effect.attempts.lastOption.map(_.attemptNumber), isLatestOf(carrier))
      case (
            ExecutionLink.Reconciling(carrier),
            ProducerAnswer.Undecided | ProducerAnswer.Finding
          ) =>
        decided(effect.unknownAttempt.map(_.attemptNumber), isLatestOf(carrier))
      case (_: ExecutionLink.Attempting, ProducerAnswer.Finding) | (
            _: ExecutionLink.Recovering | _: ExecutionLink.Queued,
            ProducerAnswer.Success | ProducerAnswer.DefiniteFailure | ProducerAnswer.Finding
          ) |
          (_: ExecutionLink.Reconciling, ProducerAnswer.Success | ProducerAnswer.DefiniteFailure) |
          (ExecutionLink.Idle, _) =>
        None

  // The provider deduplicates a call under the same key into the earlier one.
  private def isReopenedUnderSameKey(effect: TrackedEffect, producer: CarrierAttempt): Boolean =
    effect.deliveryMode == EffectDeliveryMode.ProviderIdempotent &&
      effect.attempts.exists(attempt =>
        attempt.carrierAttempt == producer && attempt.outcome.exists {
          case _: AttemptOutcome.OutcomeUnknown => true
          case _: AttemptOutcome.Succeeded | _: AttemptOutcome.FailedAttempt => false
        }
      )

  private def lateAnswerAttempt(
      effect: TrackedEffect,
      producer: CarrierAttempt,
      answer: ProducerAnswer
  ): Option[Int] =
    val canAnswerLate = answer == ProducerAnswer.Success &&
      effect.deliveryMode == EffectDeliveryMode.AtMostOnce && effect.status.isAwaitingLateSuccess
    effect.attempts.lastOption
      .filter(attempt =>
        canAnswerLate && attempt.carrierAttempt == producer && attempt.outcome.exists {
          case unknown: AttemptOutcome.OutcomeUnknown => unknown.recoveredBy.isDefined
          case _: AttemptOutcome.Succeeded | _: AttemptOutcome.FailedAttempt => false
        }
      )
      .map(_.attemptNumber)

  private[marcel] def isLatestAttempt(raw: RawDb, attempt: CarrierAttempt): Boolean =
    jobRow(raw, attempt.carrier)
      .flatMap(_.attempts.lastOption)
      .exists(_.attemptNumber == attempt.attemptNumber)

  private[marcel] def effectRow(raw: RawDb, effect: RefTo[TrackedEffect]): Option[TrackedEffect] =
    raw
      .getOrElse(TrackedEffectEntity, Map.empty)
      .get(effect.toRef)
      .flatMap(TrackedEffectCodec.decodeFromMap(_).toOption)

  private[marcel] def jobRow(raw: RawDb, job: RefTo[TrackedJob]): Option[TrackedJob] =
    raw
      .getOrElse(TrackedJobEntity, Map.empty)
      .get(job.toRef)
      .flatMap(TrackedJobCodec.decodeFromMap(_).toOption)

  /** Call only for a `job` that actively carries `effect`. */
  private[marcel] def closedEffectError(
      job: RefTo[TrackedJob],
      effect: TrackedEffect
  ): Option[String] =
    Option.when(effect.status.isTerminal)(
      s"nonterminal effect job '${job.value}' references terminal TrackedEffect " +
        s"'${effect.id.value}' (${effect.status}); running it could repeat an already-settled " +
        "external effect"
    )

  /** Checks only the effects and jobs reachable from the `changed` rows. */
  private[marcel] def batchErrors(
      before: RawDb,
      after: RawDb,
      changed: List[RowKey]
  ): List[WriterError] =
    val changedEffects = changed
      .collect { case RowKey(TrackedEffectEntity, ref) => RefTo[TrackedEffect](ref.value) }
      .distinct
      .flatMap(effectRow(after, _))
    val linkErrors = changedEffects.flatMap(effect =>
      effect.executionErrors.map(WriterError.InvalidEffectLifecycle(effect.id.toRef, _))
    )
    val closedEffectCarriers = changedEffects
      .filter(_.status.isTerminal)
      .flatMap(closed => effectRow(before, closed.id).flatMap(_.execution.linkedCarrier))
    val touchedJobs = changed.collect { case RowKey(TrackedJobEntity, ref) =>
      RefTo[TrackedJob](ref.value)
    }
    val carrierErrors = (closedEffectCarriers ++ touchedJobs).distinct.flatMap(job =>
      jobRow(after, job)
        .flatMap(carriedBy)
        .flatMap(effectRow(after, _))
        .flatMap(effect =>
          closedEffectError(job, effect)
            .orElse(strayCarrierError(job, effect))
            .map(WriterError.InvalidEffectLifecycle(effect.id.toRef, _))
        )
    )
    val unreplacedErrors = changedEffects.flatMap(effect =>
      effectRow(before, effect.id)
        .flatMap(lostAttempt(before, _))
        .filter(_ => !effect.status.isTerminal && activeOf(after, effect).isEmpty)
        .map(lost =>
          WriterError.InvalidEffectLifecycle(
            effect.id.toRef,
            s"the carrier deciding $lost ended; the same batch must request its replacement"
          )
        )
    )
    val endedCarrierErrors = touchedJobs.distinct.flatMap(job =>
      jobRow(after, job)
        .filter(ended =>
          ended.status.isTerminal && !jobRow(before, job).exists(_.status.isTerminal)
        )
        .flatMap(EffectJob.of)
        .flatMap(ended => effectRow(after, ended.effect))
        .flatMap(endedCarrierError(job, before, _))
    )
    val reopenedErrors = changedEffects.flatMap(effect =>
      effectRow(before, effect.id)
        .map(_.status)
        .filter(status => status.isSettled && status != effect.status)
        .map(settled =>
          WriterError.InvalidEffectLifecycle(
            effect.id.toRef,
            s"a $settled effect changes status only in the write that settled it"
          )
        )
    )
    linkErrors ++ carrierErrors ++ unreplacedErrors ++ endedCarrierErrors ++ reopenedErrors

  private def endedCarrierError(
      job: RefTo[TrackedJob],
      before: RawDb,
      effect: TrackedEffect
  ): Option[WriterError] =
    val didKeepOpenAttempt = effect.execution.openAttemptMaker
      .exists(maker => maker.carrier == job || effect.execution.linkedCarrier.contains(job))
    val isStillReconciling = effect.execution == ExecutionLink.Reconciling(job) ||
      effect.status.isAutoReconciling &&
      effectRow(before, effect.id).exists(_.execution == ExecutionLink.Reconciling(job))
    Option
      .when(didKeepOpenAttempt)(
        s"carrier ${job.value} ended while ${effect.execution} kept the provider attempt open; " +
          "the same batch must close that attempt"
      )
      .orElse(
        Option.when(isStillReconciling)(
          s"reconciliation job ${job.value} ended while the effect still awaited it; the same " +
            "batch must settle or park the effect"
        )
      )
      .map(WriterError.InvalidEffectLifecycle(effect.id.toRef, _))

  private def strayCarrierError(job: RefTo[TrackedJob], effect: TrackedEffect): Option[String] =
    Option.unless(effect.execution.linkedCarrier.contains(job))(
      s"active effect job '${job.value}' is not the carrier of TrackedEffect " +
        s"'${effect.id.value}', whose link is ${effect.execution}"
    )

  private def produced(close: Option[CarrierClose]): Option[CarrierAttempt] = close.collect {
    case CarrierClose.ProducedBy(producer) => producer
  }

  /** The carrier attempt that decided a park, whether or not the park ended its carrier. */
  private[marcel] def parkedBy(close: Option[CarrierClose]): Option[CarrierAttempt] =
    close.collect {
      case CarrierClose.ProducedBy(decider) => decider
      case CarrierClose.LegacyDecidedBy(decider) => decider
    }

  private val TrackedEffectEntity: EntityName = MarcelEntity.of[TrackedEffect].name
  private val TrackedJobEntity: EntityName = MarcelEntity.of[TrackedJob].name
