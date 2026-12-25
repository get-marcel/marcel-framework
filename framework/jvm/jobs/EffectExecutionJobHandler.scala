package marcel.jobs

import java.time.Instant

import io.circe.{Decoder, Json}
import marcel.async.*
import marcel.core.*
import marcel.read.*
import marcel.runtime.*
import marcel.effects.*
import marcel.jobs.JobError.formatThrown

final class EffectExecutionJobHandler[Ports](
    private[marcel] val effectHandlers: EffectHandlerRegistry[Ports],
    i18n: marcel.i18n.I18nCatalogs
) extends JobHandler[Any, Ports, EffectExecution](
      EffectExecution.jobType
    ):

  override def retryPolicy: RetryPolicy = RetryPolicy.none

  override private[marcel] def systemWriteScopeFromJson(
      payload: Json,
      db: TypedDb[Any]
  ): AsyncWriteScope =
    summon[Decoder[EffectExecution]]
      .decodeJson(payload)
      .toOption
      .flatMap { job =>
        given TypedDb[Any] = db
        findTrackedEffect(job.trackedEffectId).flatMap(trackedEffect =>
          effectHandlers.handlerFor(trackedEffect.effectType)
        )
      }
      .map(_.systemWriteScope)
      .getOrElse(AsyncWriteScope.none)

  override def startedDrafts(job: EffectExecution, ctx: JobCtx)(using
      db: TypedDb[Any]
  ): List[EventDraft] =
    findTrackedEffect(job.trackedEffectId) match
      case Some(trackedEffect) if isRecoveredAtMostOnceAttempt(trackedEffect, ctx) => Nil
      case Some(trackedEffect) =>
        val recoveredAttempt = openAttempt(trackedEffect)
        val isRecovering = recoveredAttempt.nonEmpty || trackedEffect.hasUnknownOutcome
        val staleReason =
          if isRecovering && trackedEffect.canFailTerminallyWhenOutcomeUnknown then
            currentGuardSkipReason(trackedEffect, ctx)
          else None
        staleReason match
          case Some(reason) =>
            stopStaleRecoveredDispatch(trackedEffect, recoveredAttempt, reason, ctx)
          case None => dispatchDrafts(job, trackedEffect, recoveredAttempt, isRecovering, ctx)
      case None => Nil

  private def currentGuardSkipReason(trackedEffect: TrackedEffect, ctx: JobCtx)(using
      db: TypedDb[Any]
  ): Option[String] =
    effectHandlers
      .handlerFor(trackedEffect.effectType)
      .flatMap(
        _.preparationDraftsFromJson(
          trackedEffect,
          ctx.startedAt,
          effectCtx(trackedEffect, ctx),
          db
        ).toOption
      )
      .flatMap(preparationStops(_).collectFirst { case PreparationStop.Skipped(reason) => reason })

  /** A skip is illegal after an unknown outcome, so a stale dispatch fails. */
  private def stopStaleRecoveredDispatch(
      trackedEffect: TrackedEffect,
      recoveredAttempt: Option[EffectAttempt],
      reason: String,
      ctx: JobCtx
  ): List[EventDraft] =
    val stopped = recoveredAttempt match
      case Some(attempt) =>
        EventDraft.EffectAttemptFailed(
          trackedEffectId = trackedEffect.id,
          attemptNumber = attempt.attemptNumber,
          error = s"$reason; an earlier provider attempt has an unknown outcome",
          finishedAt = ctx.startedAt,
          retryAt = None,
          outcomeUnknown = true,
          carrierClose = Some(CarrierClose.ProducedBy(carrierAttemptOf(ctx)))
        )
      case None => EventDraft.EffectDispatchFailed(trackedEffect.id, reason, ctx.startedAt)
    Carrier.closingJob(
      List(stopped),
      ctx.trackedJobId,
      EventDraft.JobSucceeded(ctx.trackedJobId, ctx.attemptNumber, ctx.startedAt)
    )

  private def dispatchDrafts(
      job: EffectExecution,
      trackedEffect: TrackedEffect,
      recoveredAttempt: Option[EffectAttempt],
      isRecovering: Boolean,
      ctx: JobCtx
  )(using db: TypedDb[Any]): List[EventDraft] =
    val closeRecovered = recoveredAttempt.toList.map { attempt =>
      EventDraft.EffectAttemptFailed(
        trackedEffectId = job.trackedEffectId,
        attemptNumber = attempt.attemptNumber,
        error = "process restarted with an unfinished provider-idempotent attempt; " +
          "re-dispatching with the same provider key",
        finishedAt = ctx.startedAt,
        retryAt = Some(ctx.startedAt),
        outcomeUnknown = true
      )
    }
    val preparation =
      if isRecovering then Nil
      else
        effectHandlers.handlerFor(trackedEffect.effectType).toList.flatMap { handler =>
          handler
            .preparationDraftsFromJson(
              trackedEffect,
              ctx.startedAt,
              effectCtx(trackedEffect, ctx),
              db
            )
            .fold(
              unrunnable =>
                List(
                  EventDraft.EffectDispatchFailed(
                    trackedEffect.id,
                    unrunnable.detail,
                    ctx.startedAt
                  )
                ),
              identity
            )
        }
    val carrierOutcome: Option[EventDraft] = preparationStops(preparation).headOption.map {
      case PreparationStop.Skipped(_) =>
        EventDraft.JobSucceeded(ctx.trackedJobId, ctx.attemptNumber, ctx.startedAt)
      case PreparationStop.DispatchFailed(reason) =>
        EventDraft.JobFailed(ctx.trackedJobId, ctx.attemptNumber, reason, ctx.startedAt, None)
    }
    val attempted =
      Option.unless(carrierOutcome.isDefined)(
        EventDraft.EffectAttempted(
          trackedEffectId = job.trackedEffectId,
          attemptNumber = trackedEffect.attempts.size + 1,
          executionJobId = ctx.trackedJobId,
          executionAttemptNumber = ctx.attemptNumber,
          startedAt = ctx.startedAt
        )
      )
    closeRecovered ++ preparation ++ attempted.toList ++ carrierOutcome.toList

  private def preparationStops(preparation: List[EventDraft]): List[PreparationStop] =
    preparation.flatMap {
      case draft: EffectLifecycleDraft =>
        draft match
          case skipped: EventDraft.EffectSkipped => Some(PreparationStop.Skipped(skipped.reason))
          case failed: EventDraft.EffectDispatchFailed =>
            Some(PreparationStop.DispatchFailed(failed.reason))
          case _: EventDraft.EffectAttempted | _: EventDraft.EffectMaterialized |
              _: EventDraft.EffectAttemptSucceeded | _: EventDraft.EffectLocalCompletionRejected |
              _: EventDraft.EffectAttemptFailed | _: EventDraft.EffectNeedsManualReconciliation |
              _: EventDraft.EffectAutoReconciliationStarted | _: EventDraft.EffectReconciled |
              _: EventDraft.EffectReconciliationResolved =>
            None
      case _ => None
    }

  override private[marcel] def mandatoryStartedDrafts(
      drafts: List[EventDraft],
      ctx: JobCtx
  ): List[EventDraft] =
    drafts.filter {
      case draft: EffectLifecycleDraft =>
        draft match
          case _: EventDraft.EffectSkipped | _: EventDraft.EffectDispatchFailed => true
          case failed: EventDraft.EffectAttemptFailed => failed.retryAt.isEmpty
          case _: EventDraft.EffectAttempted | _: EventDraft.EffectMaterialized |
              _: EventDraft.EffectAttemptSucceeded | _: EventDraft.EffectLocalCompletionRejected |
              _: EventDraft.EffectNeedsManualReconciliation |
              _: EventDraft.EffectAutoReconciliationStarted | _: EventDraft.EffectReconciled |
              _: EventDraft.EffectReconciliationResolved =>
            false
      case draft: EventDraft.JobSucceeded => draft.trackedJobId == ctx.trackedJobId
      case draft: EventDraft.JobFailed => draft.trackedJobId == ctx.trackedJobId
      case _ => false
    }

  override private[marcel] def uninvokedSettlement(
      job: EffectExecution,
      ctx: JobCtx,
      failure: PreInvocationFailure,
      failedAt: Instant
  )(using db: TypedDb[Any]): UninvokedSettlement =
    val producer = carrierAttemptOf(ctx)
    val blockedLookup = failure.blockedLookup
    def failed(closing: EffectOutcome.Failed.Closing) =
      UninvokedSettlement.Outcome(
        EffectOutcome.Failed(closing, failure.error.message, failedAt, None, producer)
      )
    findTrackedEffect(job.trackedEffectId).fold(UninvokedSettlement.Bookkeeping(Nil)) { effect =>
      openAttempt(effect) match
        case Some(open) =>
          val cause = failure match
            case _: PreInvocationFailure.Unrunnable => ParkCause.CannotRunHandler
            case _: PreInvocationFailure.ActorRejected =>
              effect.deliveryMode match
                case EffectDeliveryMode.AtMostOnce => ParkCause.CrashedMidAttempt
                case EffectDeliveryMode.ProviderIdempotent => ParkCause.RetriesEndedAfterNoAnswer
          val unknown = JobError.NeedsReconciliation(
            cause,
            s"${failure.error.message}; a prior provider attempt remains open"
          )
          failed(unknownClosing(effect, open.attemptNumber, unknown, failedAt, Some(blockedLookup)))
        case None if effect.status.isAwaitingDispatch && effect.hasUnknownOutcome =>
          val lastAttempt = effect.attempts.lastOption.fold(0)(_.attemptNumber)
          val cause = failure match
            case _: PreInvocationFailure.Unrunnable => ParkCause.CannotRunHandler
            case _: PreInvocationFailure.ActorRejected => ParkCause.RetriesEndedAfterNoAnswer
          val reason = "an earlier attempt's provider outcome is unknown and the next attempt " +
            s"could not start: ${failure.error.message}"
          terminalSettlement(
            effect,
            JobError.NeedsReconciliation(cause, reason),
            Some(blockedLookup)
          ) match
            case TerminalSettlement.AwaitReconciliation(parkReason, reason) =>
              failed(
                EffectOutcome.Failed.Closing.Park(
                  None,
                  EventDraft.EffectNeedsManualReconciliation(
                    trackedEffectId = effect.id,
                    attemptNumber = lastAttempt,
                    parkReason = parkReason,
                    reason = reason,
                    detectedAt = failedAt
                  )
                )
              )
            case _: TerminalSettlement.Failed | _: TerminalSettlement.AutoReconcile |
                TerminalSettlement.FailUnknown =>
              dispatchFailed(effect, failure, failedAt)
        case None if effect.status.isAwaitingDispatch => dispatchFailed(effect, failure, failedAt)
        case None => UninvokedSettlement.Bookkeeping(Nil)
    }

  private def dispatchFailed(
      effect: TrackedEffect,
      failure: PreInvocationFailure,
      failedAt: Instant
  ): UninvokedSettlement =
    UninvokedSettlement.Bookkeeping(
      List(EventDraft.EffectDispatchFailed(effect.id, failure.error.message, failedAt))
    )

  override def retryAt(job: EffectExecution, ctx: JobCtx, finishedAt: Instant)(using
      db: TypedDb[Any]
  ): Option[Instant] =
    findTrackedEffect(job.trackedEffectId).flatMap { trackedEffect =>
      effectHandlers
        .handlerFor(trackedEffect.effectType)
        .flatMap(handler => handler.retryPolicy.nextRetryAt(ctx.attemptNumber, finishedAt))
    }

  private def failureClosing(
      job: EffectExecution,
      ctx: JobCtx,
      error: JobError,
      finishedAt: Instant,
      retryAt: Option[Instant]
  )(using db: TypedDb[Any]): EffectOutcome.Failed.Closing =
    val trackedEffect = findTrackedEffect(job.trackedEffectId)
    val attemptNumber = trackedEffect.flatMap(openAttemptNumber).getOrElse(ctx.attemptNumber)
    val isAttemptUnknown = isUnknownOutcome(error)
    val attemptFailed: EventDraft.EffectAttemptFailed = EventDraft.EffectAttemptFailed(
      trackedEffectId = job.trackedEffectId,
      attemptNumber = attemptNumber,
      error = error.message,
      finishedAt = finishedAt,
      retryAt = retryAt,
      outcomeUnknown = isAttemptUnknown,
      knownError = error.knownError.map(_.json)
    )
    (trackedEffect, retryAt) match
      case (_, Some(retryAt)) => EffectOutcome.Failed.Closing.Retry(attemptFailed, retryAt)
      case (Some(effect), None) =>
        settledClosing(effect, attemptFailed, error, blockedLookup = None)
      case (None, None) => EffectOutcome.Failed.Closing.Terminal(attemptFailed, None)

  private def unknownClosing(
      effect: TrackedEffect,
      attemptNumber: Int,
      error: JobError.NeedsReconciliation,
      finishedAt: Instant,
      blockedLookup: Option[GaveUp]
  ): EffectOutcome.Failed.Closing =
    val attemptFailed: EventDraft.EffectAttemptFailed = EventDraft.EffectAttemptFailed(
      trackedEffectId = effect.id,
      attemptNumber = attemptNumber,
      error = error.message,
      finishedAt = finishedAt,
      retryAt = None,
      outcomeUnknown = true
    )
    settledClosing(effect, attemptFailed, error, blockedLookup)

  private def settledClosing(
      effect: TrackedEffect,
      attemptFailed: EventDraft.EffectAttemptFailed,
      error: JobError,
      blockedLookup: Option[GaveUp]
  ): EffectOutcome.Failed.Closing =
    val attemptNumber = attemptFailed.attemptNumber
    val finishedAt = attemptFailed.finishedAt
    val isAttemptUnknown = attemptFailed.outcomeUnknown
    terminalSettlement(effect, error, blockedLookup) match
      case TerminalSettlement.AwaitReconciliation(parkReason, reason) =>
        val parked: EventDraft.EffectNeedsManualReconciliation =
          EventDraft.EffectNeedsManualReconciliation(
            trackedEffectId = effect.id,
            attemptNumber = attemptNumber,
            parkReason = parkReason,
            reason = reason,
            detectedAt = finishedAt
          )
        EffectOutcome.Failed.Closing
          .Park(Option.unless(isAttemptUnknown)(attemptFailed), parked)
      case TerminalSettlement.AutoReconcile(cause, reason) =>
        val unknownAttempt =
          if isAttemptUnknown then Some(attemptNumber)
          else effect.unknownAttempt.map(_.attemptNumber)
        val started: EventDraft.EffectAutoReconciliationStarted =
          EventDraft.EffectAutoReconciliationStarted(
            trackedEffectId = effect.id,
            attemptNumber = unknownAttempt.getOrElse(attemptNumber),
            start = AutoReconciliationStart.UnknownOutcome(cause),
            reason = reason,
            startedAt = finishedAt
          )
        EffectOutcome.Failed.Closing.Reconcile(
          Option.unless(isAttemptUnknown)(attemptFailed),
          started
        )
      case TerminalSettlement.Failed(failure) =>
        EffectOutcome.Failed.Closing.Terminal(attemptFailed, Some(failure))
      case TerminalSettlement.FailUnknown =>
        EffectOutcome.Failed.Closing.Terminal(attemptFailed, None)

  override private[marcel] def providerFailureClosingFromJson(
      payload: Json,
      ctx: JobCtx,
      error: JobError,
      finishedAt: Instant,
      retryAt: Option[Instant],
      db: TypedDb[Any]
  ): Either[JobError, EffectOutcome.Failed.Closing] =
    decoder.decodeJson(payload) match
      case Left(err) =>
        Left(JobError.Permanent(s"payload decode failed for $jobType: ${err.getMessage}"))
      case Right(job) =>
        given TypedDb[Any] = db
        Right(failureClosing(job, ctx, error, finishedAt, retryAt))

  override private[marcel] def closingHookFromJson(
      payload: Json,
      ctx: JobCtx,
      closing: EffectOutcome.Failed.Closing,
      db: TypedDb[Any]
  ): Either[JobError, List[EventDraft]] =
    decoder.decodeJson(payload) match
      case Left(err) =>
        Left(JobError.Permanent(s"payload decode failed for $jobType: ${err.getMessage}"))
      case Right(job) =>
        findTrackedEffect(job.trackedEffectId, db.rawDb)
          .flatMap(effect =>
            closing
              .hook(effect)
              .map(
                _.drafts(
                  effect,
                  effectCtx(effect, ctx),
                  effectHandlers.handlerFor(effect.effectType),
                  db
                )
              )
          )
          .getOrElse(Right(Nil))

  private def terminalSettlement(
      effect: TrackedEffect,
      error: JobError,
      blockedLookup: Option[GaveUp]
  ): TerminalSettlement =
    def settleUnknown(cause: ParkCause, reason: String): TerminalSettlement =
      def gaveUp(why: GaveUp) =
        TerminalSettlement.AwaitReconciliation(ManualParkReason.AutomaticGaveUp(cause, why), reason)
      if effect.canFailTerminallyWhenOutcomeUnknown then TerminalSettlement.FailUnknown
      else if !cause.canReconcileAutomatically then
        TerminalSettlement.AwaitReconciliation(ManualParkReason.Unconsultable(cause), reason)
      else
        val mode = effectHandlers
          .handlerFor(effect.effectType)
          .fold[ReconciliationMode[?]](ReconciliationMode.Manual)(_.reconciliationMode(effect))
        (mode, blockedLookup) match
          case (ReconciliationMode.Manual, _) =>
            TerminalSettlement.AwaitReconciliation(ManualParkReason.Unconsultable(cause), reason)
          case (ReconciliationMode.Unrunnable(_), None) => gaveUp(GaveUp.CannotRunLookup)
          case (_, Some(why)) => gaveUp(why)
          case (ReconciliationMode.Automatic(_, _), None) =>
            TerminalSettlement.AutoReconcile(cause, reason)
    val attempts = effect.attempts.size
    def failedUnlessEarlierUnknown(
        lastError: JobError.DefiniteFailure | JobError.Retryable |
          JobError.ProviderSucceededLocalFailure,
        stopReason: String,
        failure: TerminalFailure[Json]
    ): TerminalSettlement =
      if effect.hasUnknownOutcome then
        val cause = lastError match
          case _: JobError.Permanent => ParkCause.CannotRunHandler
          case _: (JobError.KnownFailure | JobError.Retryable |
                JobError.ProviderSucceededLocalFailure) =>
            ParkCause.RetriesEndedAfterNoAnswer
        settleUnknown(
          cause,
          s"an earlier attempt's provider outcome is unknown and $stopReason; " +
            s"last error: ${lastError.message}"
        )
      else TerminalSettlement.Failed(failure)
    def terminalFailureFor(failure: JobError.DefiniteFailure): TerminalFailure[Json] =
      failure match
        case known: JobError.KnownFailure => TerminalFailure.Known(known.error.json)(attempts)
        case permanent: JobError.Permanent =>
          TerminalFailure.Unrunnable(permanent.message)(attempts)
    error match
      case JobError.KeyedProviderAnswer(keyedFailure) =>
        TerminalSettlement.Failed(terminalFailureFor(keyedFailure))
      case park: JobError.ParkRequest => settleUnknown(park.parkCause, park.message)
      case lastUnanswered: JobError.ProviderOutcomeUnknown =>
        settleUnknown(ParkCause.RetriesEndedAfterNoAnswer, lastUnanswered.message)
      case unkeyedFailure: JobError.DefiniteFailure =>
        failedUnlessEarlierUnknown(
          unkeyedFailure,
          "the last attempt has no Known answer from the keyed provider call",
          terminalFailureFor(unkeyedFailure)
        )
      case exhausted: (JobError.Retryable | JobError.ProviderSucceededLocalFailure) =>
        failedUnlessEarlierUnknown(
          exhausted,
          "retries ran out",
          TerminalFailure.RetriesExhausted(exhausted.message)(attempts)
        )

  private type UnknownOutcomeError = JobError.ProviderOutcomeUnknown | JobError.ParkRequest

  private def isUnknownOutcome(error: JobError): Boolean = error match
    case _: UnknownOutcomeError => true
    case _ => false

  override def succeededDrafts(job: EffectExecution, ctx: JobCtx, finishedAt: Instant)(using
      db: TypedDb[Any]
  ): List[EventDraft] =
    findTrackedEffect(job.trackedEffectId).flatMap(openAttemptNumber).toList.map { attemptNumber =>
      EventDraft.EffectAttemptSucceeded(
        trackedEffectId = job.trackedEffectId,
        attemptNumber = attemptNumber,
        finishedAt = finishedAt
      )
    }

  // Call only when no registered unsafe call ran in the attempt.
  private def classifyHandlerOutcome(
      outcome: scala.util.Try[Either[HandlerFailure, LocalCompletion]]
  ): Either[JobError, LocalCompletion] =
    outcome match
      case scala.util.Success(result) =>
        result match
          case Right(completion) => Right(completion)
          case Left(HandlerFailure.Unrunnable(detail)) => Left(JobError.Permanent(detail))
          case Left(HandlerFailure.Port(PortFailure.Known(error))) =>
            Left(JobError.KnownFailure(error))
          case Left(HandlerFailure.Port(PortFailure.NotSent(detail))) =>
            Left(JobError.Retryable(detail))
          case Left(HandlerFailure.Port(PortFailure.OutcomeUnknown(detail))) =>
            Left(JobError.Retryable(detail))
          case Left(HandlerFailure.Port(PortFailure.KeyConflict(detail))) =>
            Left(keyConflict(detail))
      case scala.util.Failure(thrown) => Left(JobError.thrown(thrown))

  private def unknownProviderOutcome(
      trackedEffect: TrackedEffect,
      message: String,
      cause: Option[Throwable],
      atMostOnceCause: ParkCause
  ): Either[JobError, LocalCompletion] =
    trackedEffect.deliveryMode match
      case EffectDeliveryMode.ProviderIdempotent =>
        Left(
          JobError.ProviderOutcomeUnknown(
            s"provider outcome unknown; retry uses the persisted idempotency key: $message",
            cause
          )
        )
      case EffectDeliveryMode.AtMostOnce =>
        Left(
          JobError.NeedsReconciliation(
            atMostOnceCause,
            s"at-most-once provider outcome unknown; automatic retry is forbidden: $message",
            cause
          )
        )

  private def providerSucceededLocalFailure(
      outcome: scala.util.Try[Either[HandlerFailure, LocalCompletion]]
  ): Either[JobError, LocalCompletion] =
    outcome match
      case scala.util.Success(Right(completion)) => Right(completion)
      case scala.util.Success(Left(failure)) =>
        Left(
          JobError.ProviderSucceededLocalFailure(
            s"registered provider call succeeded, but handler returned $failure"
          )
        )
      case scala.util.Failure(thrown) =>
        Left(
          JobError.ProviderSucceededLocalFailure(
            s"registered provider call succeeded, but handler threw: ${formatThrown(thrown)}",
            Some(thrown)
          )
        )

  private def knownAnswerOutcome(
      outcome: scala.util.Try[Either[HandlerFailure, LocalCompletion]]
  ): JobError.DefiniteFailure =
    outcome match
      case scala.util.Success(Left(HandlerFailure.Port(PortFailure.Known(error)))) =>
        JobError.KnownFailure(error)
      case scala.util.Success(result) =>
        val returned = result.fold(failure => s"returned $failure", _ => "returned success")
        JobError.Permanent(
          s"registered provider call answered with a known error, but handler $returned"
        )
      case scala.util.Failure(thrown) =>
        JobError.Permanent(
          "registered provider call answered with a known error, then handler threw: " +
            formatThrown(thrown),
          Some(thrown)
        )

  private def nothingTookEffectOutcome(
      providerDetail: String,
      outcome: scala.util.Try[Either[HandlerFailure, LocalCompletion]]
  ): Either[JobError, LocalCompletion] =
    outcome match
      case scala.util.Success(Left(HandlerFailure.Port(PortFailure.Known(error)))) =>
        Left(JobError.KnownFailure(error))
      case scala.util.Success(Left(HandlerFailure.Port(PortFailure.NotSent(detail)))) =>
        Left(JobError.Retryable(detail))
      case scala.util.Success(_) =>
        Left(
          JobError.Retryable(
            s"registered provider call took no effect; handler classification was " +
              s"overridden: $providerDetail"
          )
        )
      case scala.util.Failure(thrown) =>
        Left(
          JobError.thrown(thrown, "registered provider call took no effect, then handler threw: ")
        )

  override private[marcel] def handleTrackedFromJson(
      job: TrackedJob,
      ctx: JobCtx,
      ports: Ports,
      db: TypedDb[Any]
  )(using IdempotentWriteEffect): JobRun =
    JobRun.providerPhase(
      decoder
        .decodeJson(job.payload)
        .left
        .map(err => JobError.Permanent(s"payload decode failed for $jobType: ${err.getMessage}"))
        .flatMap(execution => callProvider(execution, ctx, ports, db.rawDb))
    )

  // Sole NonIdempotentWriteEffect grant: delivery mode is already durable.
  private def callProvider(
      job: EffectExecution,
      ctx: JobCtx,
      ports: Ports,
      rawDb: RawDb
  ): Either[JobError, LocalCompletion] =
    findTrackedEffect(job.trackedEffectId, rawDb) match
      case None =>
        Left(JobError.Permanent(s"tracked effect not found: ${job.trackedEffectId.value}"))
      case Some(trackedEffect) =>
        given NonIdempotentWriteEffect =
          NonIdempotentWriteEffect(trackedEffect.providerIdempotencyKey)
        trackedEffect.status match
          case _: EffectStatus.Skipped => Right(LocalCompletion(_ => Nil))
          case EffectStatus.Failed(reason, _, _) if openAttempt(trackedEffect).isEmpty =>
            Left(JobError.Permanent(reason))
          case _: EffectStatus.AutoReconciling =>
            Left(JobError.Permanent("an AutoReconciling effect never calls its provider again"))
          case EffectStatus.Queued | EffectStatus.Attempting | _: EffectStatus.Retrying |
              _: EffectStatus.Sent | _: EffectStatus.Failed |
              _: EffectStatus.NeedsManualReconciliation =>
            effectHandlers.boundHandlerFor(trackedEffect.effectType, ports) match
              case None =>
                Left(JobError.Permanent(s"unknown effect handler: ${trackedEffect.effectType}"))
              case Some(boundHandler) =>
                if trackedEffect.isProviderAttemptHeldBy(carrierAttemptOf(ctx)) then
                  classifyAttempt(
                    trackedEffect,
                    EffectCall.trackedEffectAttempt(
                      boundHandler.callProvider(trackedEffect, effectCtx(trackedEffect, ctx))
                    )
                  )
                else
                  Left(
                    JobError.RecoveryNeedsReconciliation(
                      "this execution attempt did not open the effect's provider attempt; the " +
                        "provider outcome is unknown and automatic re-fire is forbidden"
                    )
                  )

  private def classifyAttempt(
      effect: TrackedEffect,
      attempt: EffectCall.TrackedAttemptResult[Either[HandlerFailure, LocalCompletion]]
  ): Either[JobError, LocalCompletion] =
    attempt.providerOutcome match
      case Some(EffectCall.UnsafeProviderOutcome.Unrecorded) => unrecordedOutcome(effect, attempt)
      case Some(EffectCall.UnsafeProviderOutcome.Succeeded) =>
        attempt.violation match
          case Some(violation) =>
            Left(JobError.ProviderSucceededLocalFailure(violation.diagnostic))
          case None => providerSucceededLocalFailure(attempt.outcome)
      case Some(EffectCall.UnsafeProviderOutcome.OutcomeUnknown(detail, cause)) =>
        val atMostOnceCause = (attempt.violation, cause) match
          case (Some(_), Some(_: EffectCall.UnsafeOperationRejected)) =>
            ParkCause.MultipleUnsafeCalls
          case _ => ParkCause.NoAnswer
        unknownProviderOutcome(effect, detail, cause, atMostOnceCause)
      case Some(EffectCall.UnsafeProviderOutcome.KeyConflict(detail)) =>
        Left(keyConflict(detail))
      case Some(EffectCall.UnsafeProviderOutcome.NotSent(detail)) =>
        nothingTookEffectOutcome(detail, attempt.outcome)
      case Some(EffectCall.UnsafeProviderOutcome.Known) =>
        val failure = knownAnswerOutcome(attempt.outcome)
        effect.providerIdempotencyKey match
          case Some(_) => Left(JobError.KeyedProviderAnswer(failure))
          case None => Left(failure)
      case None => classifyHandlerOutcome(attempt.outcome)

  private def unrecordedOutcome(
      effect: TrackedEffect,
      attempt: EffectCall.TrackedAttemptResult[Either[HandlerFailure, LocalCompletion]]
  ): Either[JobError, LocalCompletion] =
    val (detail, atMostOnceCause) = attempt.violation match
      case Some(violation) =>
        (
          s"${violation.diagnostic}; the first call recorded no outcome",
          ParkCause.MultipleUnsafeCalls
        )
      case None => ("registered provider call started and recorded no outcome", ParkCause.NoAnswer)
    unknownProviderOutcome(effect, detail, attempt.outcome.failed.toOption, atMostOnceCause)

  private def keyConflict(detail: String): JobError =
    JobError.NeedsReconciliation(
      ParkCause.KeyConflict,
      s"provider idempotency payload conflict; automatic retry is forbidden: $detail"
    )

  private def findTrackedEffect(
      id: RefTo[TrackedEffect]
  )(using db: TypedDb[Any]): Option[TrackedEffect] =
    findTrackedEffect(id, db.rawDb)

  // Untracked: carrier bookkeeping must not join the app read set.
  private def findTrackedEffect(id: RefTo[TrackedEffect], rawDb: RawDb): Option[TrackedEffect] =
    TrackingDb
      .untracked(rawDb)
      .getOrElse(EntityName("trackedEffect"), Map.empty)
      .get(id.toRef)
      .flatMap(inst => TrackedEffectCodec.decodeFromMap(inst).toOption)

  private def effectCtx(trackedEffect: TrackedEffect, ctx: JobCtx): EffectCtx =
    val attempt = dispatchAttempt(trackedEffect, ctx)
    EffectCtx(
      trackedEffectId = trackedEffect.id,
      attemptNumber = attempt.fold(trackedEffect.attempts.size + 1)(_.attemptNumber),
      startedAt = attempt.fold(ctx.startedAt)(_.startedAt),
      principal = trackedEffect.principal,
      providerIdempotencyKey = trackedEffect.providerIdempotencyKey,
      i18n = i18n
    )

  // A recovery dispatch can open a newer attempt while this one still runs.
  private def dispatchAttempt(trackedEffect: TrackedEffect, ctx: JobCtx): Option[EffectAttempt] =
    val decided = trackedEffect.execution match
      case ExecutionLink.Attempting(held)
          if held.carrier == ctx.trackedJobId && held.attemptNumber <= ctx.attemptNumber =>
        Some(held)
      case ExecutionLink.Recovering(lost, carrier) if carrier == ctx.trackedJobId => Some(lost)
      case _ => None
    decided
      .flatMap(trackedEffect.attemptMadeBy)
      .orElse(trackedEffect.attemptMadeBy(carrierAttemptOf(ctx)))

  private def openAttempt(trackedEffect: TrackedEffect): Option[EffectAttempt] =
    trackedEffect.attempts.reverseIterator.find(_.outcome.isEmpty)

  private def openAttemptNumber(trackedEffect: TrackedEffect): Option[Int] =
    openAttempt(trackedEffect).map(_.attemptNumber)

  private def carrierAttemptOf(ctx: JobCtx): CarrierAttempt =
    CarrierAttempt(ctx.trackedJobId, ctx.attemptNumber)

  private def isRecoveredAtMostOnceAttempt(trackedEffect: TrackedEffect, ctx: JobCtx): Boolean =
    trackedEffect.deliveryMode == EffectDeliveryMode.AtMostOnce &&
      trackedEffect.status.isAttempting &&
      !trackedEffect.isProviderAttemptHeldBy(carrierAttemptOf(ctx))

/** A preparation draft that ends the dispatch before any provider attempt. */
private enum PreparationStop:
  case Skipped(reason: String)
  case DispatchFailed(reason: String)

private enum TerminalSettlement:
  case Failed(failure: TerminalFailure[Json])
  case AwaitReconciliation(parkReason: ManualParkReason, reason: String)
  case AutoReconcile(cause: ParkCause, reason: String)
  case FailUnknown
