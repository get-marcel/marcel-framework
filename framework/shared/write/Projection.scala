package marcel.write

import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.evolution.*
import marcel.jobs.*
import marcel.policy.*

import java.time.Instant

import io.circe.Json

/** A stored event that the current model cannot read: the log is corrupt at `eventId`. */
final class UntranslatableLegacyEvent(eventId: EventId, reason: String)
    extends RuntimeException(s"event ${eventId.value} cannot be replayed: $reason")

object Projection:

  // complexity-allow: one flat case per Event variant.
  def applyEvent(
      state: RawDb,
      event: Event,
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry = MigrationRegistry.empty
  ): RawDb = event match
    case Event.EntityCreated(eventEnvelope, entity, ref, data, version) =>
      val migrated = migrate(migrations, entity, ref, data, version)
      val withDef = withDefaults(defs, entity, migrated)
      val instance = injectFrameworkOnCreate(defs, entity, withDef, ref, eventEnvelope.t)
      val inner = state.getOrElse(entity, Map.empty).updated(ref, instance)
      state.updated(entity, inner)

    case Event.FieldUpdated(eventEnvelope, entity, ref, data, version, _) =>
      val current = state.getOrElse(entity, Map.empty).getOrElse(ref, Map.empty)
      val evolved = migrate(migrations, entity, ref, data, version)
      val migrated =
        if entity == TrackedEffectEntity then
          TrackedEffectCodec
            .withRecordedCarrierAttempts(current, evolved)
            .fold(reason => throw UntranslatableLegacyEvent(eventEnvelope.id, reason), identity)
        else evolved
      val merged =
        injectFrameworkOnUpdate(defs, entity, current ++ migrated, current, ref, eventEnvelope.t)
      val inner = state.getOrElse(entity, Map.empty).updated(ref, merged)
      state.updated(entity, inner)

    case Event.EntityDeleted(_, entity, ref, _) =>
      state.get(entity) match
        case None => state
        case Some(inst) => state.updated(entity, inst.removed(ref))

    // Bookkeeping only — projection applies no state from a CommandInvoked.
    case Event.CommandInvoked(_, _, _, _, _) => state
    case Event.CommandRejected(_, _, _, _, _, _) => state
    case Event.AppEventProduced(_, _, _, _) => state

    case Event.UserScopesGranted(eventEnvelope, userId, scopes) =>
      updateUserScopes(state, userId, eventEnvelope.t)(_.grant(scopes))

    case Event.UserScopesRevoked(eventEnvelope, userId, scopes) =>
      updateUserScopes(state, userId, eventEnvelope.t)(_.revoke(scopes))

    case Event.EffectRequested(
          eventEnvelope,
          teId,
          effectType,
          deliveryMode,
          providerIdempotencyKey,
          payload,
          context,
          principal,
          dataMode,
          _
        ) =>
      // Initial enqueue: synthesize a fresh TrackedEffect row with status=Queued.
      val (principalKind, principalActorId, principalSystemScope) = principal match
        case JobPrincipal.Actor(actor) =>
          (JobPrincipalKind.Actor, actor.map(_.value), AsyncWriteScope.none)
        case JobPrincipal.System(scope) =>
          (JobPrincipalKind.System, None, scope)
      val te = TrackedEffect(
        id = teId,
        createdAt = eventEnvelope.t,
        updatedAt = eventEnvelope.t,
        effectType = effectType,
        deliveryMode = deliveryMode,
        dataMode = dataMode,
        providerIdempotencyKey = providerIdempotencyKey,
        payload = payload,
        preparedPayload = None,
        preparedVersion = None,
        preparedSchemaFingerprint = None,
        preparedPayloadFingerprint = None,
        materializedAt = None,
        context = context,
        status = EffectStatus.Queued,
        execution = ExecutionLink.Idle,
        attempts = Nil,
        localCompletionFailure = None,
        reconciledThroughAttempt = None,
        principalKind = principalKind,
        principalActorId = principalActorId,
        principalSystemScope = principalSystemScope
      )
      writeTrackedEffect(state, te)

    case Event.EffectMaterialized(
          eventEnvelope,
          teId,
          preparedPayload,
          preparedVersion,
          schemaFingerprint,
          payloadFingerprint,
          materializedAt
        ) =>
      updateTrackedEffect(state, teId, eventEnvelope.t) { te =>
        te.copy(
          preparedPayload = Some(preparedPayload),
          preparedVersion = Some(preparedVersion),
          preparedSchemaFingerprint = Some(schemaFingerprint),
          preparedPayloadFingerprint = Some(payloadFingerprint),
          materializedAt = Some(materializedAt)
        )
      }

    case Event.EffectSkipped(eventEnvelope, teId, reason, skippedAt) =>
      updateTrackedEffect(state, teId, eventEnvelope.t) { te =>
        te.copy(
          status = EffectStatus.Skipped(reason, skippedAt),
          execution = ExecutionLink.Idle
        )
      }

    case Event.EffectAttempted(
          eventEnvelope,
          teId,
          attemptNumber,
          executionJobId,
          executionAttemptNumber,
          startedAt
        ) =>
      val carrierAttempt = CarrierAttempt(executionJobId, executionAttemptNumber)
      updateTrackedEffect(state, teId, eventEnvelope.t) { te =>
        te.copy(
          status = EffectStatus.Attempting,
          execution = ExecutionLink.Attempting(carrierAttempt),
          attempts = te.attempts :+ EffectAttempt(
            attemptNumber = attemptNumber,
            carrierAttempt = carrierAttempt,
            startedAt = startedAt,
            outcome = None
          )
        )
      }

    case Event.EffectAttemptSucceeded(
          eventEnvelope,
          teId,
          attemptNumber,
          finishedAt,
          _,
          isParkRepairSuperseded
        ) =>
      val closed = closeCarrier(state, event)
      updateTrackedEffect(closed, teId, eventEnvelope.t) { te =>
        te.copy(
          status = EffectStatus.Sent(at = finishedAt),
          execution = ExecutionLink.Idle,
          localCompletionFailure = te.localCompletionFailure.filterNot(_ => isParkRepairSuperseded),
          attempts = closeAttempt(
            te.attempts,
            attemptNumber,
            AttemptOutcome.Succeeded(at = finishedAt),
            replaceOutcomeUnknown = true
          )
        )
      }

    case Event.EffectLocalCompletionRejected(
          eventEnvelope,
          teId,
          _,
          reason,
          rejectedAt
        ) =>
      updateTrackedEffect(state, teId, eventEnvelope.t) { te =>
        te.copy(
          localCompletionFailure = Some(EffectLocalCompletionFailure(reason, rejectedAt))
        )
      }

    case Event.EffectAttemptFailed(
          eventEnvelope,
          teId,
          attemptNumber,
          error,
          finishedAt,
          retryAt,
          outcomeUnknown,
          knownError,
          carrierClose
        ) =>
      val closed = closeCarrier(state, event)
      updateTrackedEffect(closed, teId, eventEnvelope.t) { te =>
        val nextStatus = retryAt match
          case Some(t) => EffectStatus.Retrying(retryAt = t)
          case None => EffectStatus.Failed(reason = error, at = finishedAt, knownError = knownError)
        te.copy(
          status = nextStatus,
          execution = (retryAt, carrierClose) match
            case (Some(_), Some(_: CarrierClose.Lost)) | (None, _) => ExecutionLink.Idle
            case (Some(_), _) =>
              te.execution.linkedCarrier.fold(ExecutionLink.Idle)(ExecutionLink.Queued(_))
          ,
          attempts = closeAttempt(
            te.attempts,
            attemptNumber,
            if outcomeUnknown then AttemptOutcome.OutcomeUnknown(reason = error, at = finishedAt)
            else
              AttemptOutcome.FailedAttempt(
                error = error,
                stack = None,
                at = finishedAt,
                knownError = knownError
              )
          )
        )
      }

    case Event.EffectDispatchFailed(eventEnvelope, teId, reason, failedAt, knownError) =>
      updateTrackedEffect(state, teId, eventEnvelope.t) { te =>
        te.copy(
          status = EffectStatus.Failed(reason = reason, at = failedAt, knownError = knownError),
          execution = ExecutionLink.Idle
        )
      }

    case Event.EffectNeedsManualReconciliation(
          eventEnvelope,
          teId,
          attemptNumber,
          parkReason,
          reason,
          detectedAt,
          carrierClose
        ) =>
      val closed = closeCarrier(state, event)
      val parker = Carrier.parkedBy(carrierClose)
      updateTrackedEffect(closed, teId, eventEnvelope.t) { te =>
        val maker = te.attempts.find(_.attemptNumber == attemptNumber).map(_.carrierAttempt)
        te.copy(
          status = EffectStatus.NeedsManualReconciliation(parkReason, reason, detectedAt),
          execution = ExecutionLink.Idle,
          attempts =
            if te.status.isAutoReconciling then gaveUpOn(te.attempts, attemptNumber, parker)
            else
              closeAttempt(
                te.attempts,
                attemptNumber,
                AttemptOutcome.OutcomeUnknown(reason, detectedAt, parker.filterNot(maker.contains))
              )
        )
      }

    case Event.EffectAutoReconciliationStarted(
          eventEnvelope,
          teId,
          attemptNumber,
          start,
          reason,
          startedAt,
          carrierClose
        ) =>
      val closed = closeCarrier(state, event)
      val decider = Carrier.parkedBy(carrierClose)
      updateTrackedEffect(closed, teId, eventEnvelope.t) { te =>
        val maker = te.attempts.find(_.attemptNumber == attemptNumber).map(_.carrierAttempt)
        te.copy(
          status = EffectStatus.AutoReconciling(start.trigger, startedAt),
          execution = ExecutionLink.Idle,
          localCompletionFailure =
            te.localCompletionFailure.filterNot(_ => te.status.isParkedForReconciliation),
          attempts = closeAttempt(
            te.attempts,
            attemptNumber,
            AttemptOutcome.OutcomeUnknown(reason, startedAt, decider.filterNot(maker.contains))
          )
        )
      }

    case Event.EffectReconciled(
          eventEnvelope,
          teId,
          attemptNumber,
          finding,
          reconciledAt,
          _
        ) =>
      val closed = closeCarrier(state, event)
      updateTrackedEffect(closed, teId, eventEnvelope.t) { te =>
        val (status, outcome) = finding match
          case ReconciliationFinding.ProviderSucceeded =>
            (EffectStatus.Sent(reconciledAt), Some(AttemptOutcome.Succeeded(reconciledAt)))
          case ReconciliationFinding.ProviderFailed(error, knownError) =>
            (
              EffectStatus.Failed(error, reconciledAt, Some(knownError)),
              Some(AttemptOutcome.FailedAttempt(error, None, reconciledAt, Some(knownError)))
            )
          case ReconciliationFinding.OperatorConfirmedUnverified =>
            (EffectStatus.Sent(reconciledAt), None)
        te.copy(
          status = status,
          execution = ExecutionLink.Idle,
          attempts = outcome.fold(te.attempts)(
            closeAttempt(te.attempts, attemptNumber, _, replaceOutcomeUnknown = true)
          )
        )
      }

    case Event.EffectReconciliationResolved(
          eventEnvelope,
          teId,
          resolution,
          explanation,
          _,
          resolvedAt,
          isParkRepairSuperseded
        ) =>
      updateTrackedEffect(state, teId, eventEnvelope.t) { te =>
        val status = resolution match
          case EffectReconciliationResolution.ConfirmedSucceeded => EffectStatus.Sent(resolvedAt)
          case EffectReconciliationResolution.ConfirmedFailed =>
            EffectStatus.Failed(explanation, resolvedAt)
          case EffectReconciliationResolution.Refire => EffectStatus.Queued
        te.copy(
          status = status,
          execution = resolution match
            case EffectReconciliationResolution.Refire => refiredLink(state, teId)
            case _ => ExecutionLink.Idle
          ,
          reconciledThroughAttempt = resolution match
            case EffectReconciliationResolution.Refire =>
              te.attempts.lastOption.map(_.attemptNumber)
            case _ => te.reconciledThroughAttempt,
          localCompletionFailure = te.localCompletionFailure.filterNot(_ =>
            isParkRepairSuperseded || resolution == EffectReconciliationResolution.Refire
          )
        )
      }

    case request @ Event.JobRequested(
          eventEnvelope,
          jobId,
          jobType,
          payload,
          context,
          runAt,
          groupKey,
          priority,
          principal,
          dataMode,
          originalJobId
        ) =>
      val (principalKind, principalActorId, principalSystemScope) = principal match
        case JobPrincipal.Actor(actor) =>
          (JobPrincipalKind.Actor, actor.map(_.value), AsyncWriteScope.none)
        case JobPrincipal.System(scope) => (JobPrincipalKind.System, None, scope)
      val job = TrackedJob(
        id = jobId,
        createdAt = eventEnvelope.t,
        updatedAt = eventEnvelope.t,
        jobType = jobType,
        dataMode = dataMode,
        payload = payload,
        preparedPayload = None,
        preparedVersion = None,
        preparedSchemaFingerprint = None,
        preparedPayloadFingerprint = None,
        materializedAt = None,
        context = context,
        runAt = runAt,
        groupKey = groupKey,
        priority = priority,
        status = JobStatus.Queued,
        attempts = Nil,
        principalKind = principalKind,
        principalActorId = principalActorId,
        principalSystemScope = principalSystemScope,
        originalJobId = originalJobId
      )
      val requested = writeTrackedJob(state, job)
      Carrier
        .requestedFor(request)
        .flatMap(job => Carrier.effectRow(requested, job.effect).map(job -> _))
        .flatMap((job, effect) =>
          Carrier.requestedLink(requested, effect, job, jobId).map(effect.id -> _)
        )
        .fold(requested)((effect, link) =>
          updateTrackedEffect(requested, effect, eventEnvelope.t)(_.copy(execution = link))
        )

    case Event.JobMaterialized(
          eventEnvelope,
          jobId,
          preparedPayload,
          preparedVersion,
          schemaFingerprint,
          payloadFingerprint,
          materializedAt
        ) =>
      updateTrackedJob(state, jobId, eventEnvelope.t) { job =>
        job.copy(
          preparedPayload = Some(preparedPayload),
          preparedVersion = Some(preparedVersion),
          preparedSchemaFingerprint = Some(schemaFingerprint),
          preparedPayloadFingerprint = Some(payloadFingerprint),
          materializedAt = Some(materializedAt)
        )
      }

    case Event.JobSkipped(eventEnvelope, jobId, reason, skippedAt) =>
      updateTrackedJob(state, jobId, eventEnvelope.t) { job =>
        val attempts = job.attempts.lastOption match
          case Some(attempt) if attempt.outcome.isEmpty =>
            closeJobAttempt(
              job.attempts,
              attempt.attemptNumber,
              JobAttemptOutcome.Skipped(reason, skippedAt)
            )
          case _ => job.attempts
        job.copy(status = JobStatus.Skipped(reason, skippedAt), attempts = attempts)
      }

    case Event.JobAttempted(eventEnvelope, jobId, attemptNumber, workerId, startedAt, leaseUntil) =>
      updateTrackedJob(state, jobId, eventEnvelope.t) { job =>
        job.copy(
          status = JobStatus.Attempting(workerId, leaseUntil),
          attempts = job.attempts :+ JobAttempt(
            attemptNumber = attemptNumber,
            workerId = workerId,
            startedAt = startedAt,
            leaseUntil = leaseUntil,
            outcome = None
          )
        )
      }

    case Event.JobLeaseRenewed(
          eventEnvelope,
          jobId,
          attemptNumber,
          workerId,
          _,
          _,
          leaseUntil
        ) =>
      updateTrackedJob(state, jobId, eventEnvelope.t) { job =>
        job.copy(
          status = JobStatus.Attempting(Some(workerId), Some(leaseUntil)),
          attempts = job.attempts.map { attempt =>
            if attempt.attemptNumber == attemptNumber && attempt.outcome.isEmpty then
              attempt.copy(leaseUntil = Some(leaseUntil))
            else attempt
          }
        )
      }

    case Event.JobSucceeded(eventEnvelope, jobId, attemptNumber, finishedAt) =>
      updateTrackedJob(state, jobId, eventEnvelope.t) { job =>
        job.copy(
          status = JobStatus.Succeeded(at = finishedAt),
          attempts = closeJobAttempt(
            job.attempts,
            attemptNumber,
            JobAttemptOutcome.Succeeded(at = finishedAt)
          )
        )
      }

    case Event.JobFailed(eventEnvelope, jobId, attemptNumber, error, finishedAt, retryAt) =>
      updateTrackedJob(state, jobId, eventEnvelope.t) { job =>
        val nextStatus = retryAt match
          case Some(t) => JobStatus.Retrying(retryAt = t)
          case None => JobStatus.Failed(reason = error, at = finishedAt)
        job.copy(
          status = nextStatus,
          attempts = closeJobAttempt(
            job.attempts,
            attemptNumber,
            JobAttemptOutcome.FailedAttempt(error = error, at = finishedAt)
          )
        )
      }

    case Event.JobCancelled(eventEnvelope, jobId, reason, cancelledAt) =>
      updateTrackedJob(state, jobId, eventEnvelope.t) { job =>
        val isLookup = EffectJob.of(job).exists {
          case _: EffectJob.Reconciliation => true
          case _: EffectJob.Execution => false
        }
        job.copy(
          status = JobStatus.Cancelled(reason = reason, at = cancelledAt),
          attempts =
            if !isLookup then job.attempts
            else
              job.attempts.map(attempt =>
                if attempt.outcome.isDefined then attempt
                else attempt.copy(outcome = Some(JobAttemptOutcome.Superseded(cancelledAt)))
              )
        )
      }

  private def gaveUpOn(
      attempts: List[EffectAttempt],
      attemptNumber: Int,
      reconciliation: Option[CarrierAttempt]
  ): List[EffectAttempt] =
    attempts.map(attempt =>
      attempt.outcome match
        case Some(unknown: AttemptOutcome.OutcomeUnknown)
            if attempt.attemptNumber == attemptNumber =>
          attempt.copy(outcome = Some(unknown.copy(gaveUpBy = reconciliation)))
        case _ => attempt
    )

  private def closeCarrier(state: RawDb, event: Event): RawDb =
    Carrier.closedBy(event).fold(state) { closing =>
      updateTrackedJob(state, closing.producer.carrier, event.envelope.t)(
        closing.closedJob(_, event.envelope.t)
      )
    }

  // Replay must keep the carrier a refire before 116.0.0 requested first.
  private def refiredLink(state: RawDb, effect: RefTo[TrackedEffect]): ExecutionLink =
    Carrier.activeCarriers(state, effect) match
      case List(carrier) => ExecutionLink.Queued(carrier.id)
      case _ => ExecutionLink.Idle

  /** Write a TrackedEffect into RawDb under its system entity name. Used for the initial create
    * (`EffectRequested`). The lifecycle update path uses [[updateTrackedEffect]] instead.
    */
  private def writeTrackedEffect(state: RawDb, te: TrackedEffect): RawDb =
    val data = withRecordTimestamps(TrackedEffectCodec.encodeAsMap(te), te.createdAt, te.updatedAt)
    val inner = state.getOrElse(TrackedEffectEntity, Map.empty).updated(te.id.toRef, data)
    state.updated(TrackedEffectEntity, inner)

  private def withRecordTimestamps(
      data: EntityInstance,
      createdAt: Instant,
      updatedAt: Instant
  ): EntityInstance =
    data
      .updated(EntityRecord.CreatedAtField, EpochMillis.instantEncoder(createdAt))
      .updated(EntityRecord.UpdatedAtField, EpochMillis.instantEncoder(updatedAt))

  /** Apply a scope delta to the user row's `scopes` field. Missing user → no-op: the writer rejects
    * grants to missing users at write time on every path (system/migration included), so this only
    * fires on replay of a historical log where the user was later deleted — the row simply stays
    * absent. `updatedAt` is bumped like any other field update.
    */
  private def updateUserScopes(state: RawDb, userId: RefTo[User], t: Instant)(
      f: PermissionScopes => PermissionScopes
  ): RawDb =
    val entity = UserEntity
    state.get(entity).flatMap(_.get(userId.toRef)) match
      case None => state
      case Some(row) =>
        // An ABSENT scopes field legitimately means "no scopes yet" — apply the delta onto
        // empty. A PRESENT-but-undecodable field must NOT fall back to empty: with delta
        // semantics that would write back only the new delta, silently discarding whatever the
        // corrupt field held (the old full-overwrite path was immune to this). Skip the update
        // instead — lossless, deterministic on replay, and the corruption itself fails boot
        // loudly via StateDecoding.validateState (the row no longer decodes as a User).
        // That safety net is JVM-only (StateDecoding lives in jvm/); today no Scala.js path
        // replays User events (optimistic returns Nil for scope drafts and the system User
        // entity is hidden from the client DB), but JS-side User replay added later would
        // need its own corruption guard.
        val currentOrCorrupt: Option[PermissionScopes] = row.get("scopes") match
          case None => Some(PermissionScopes.empty)
          case Some(json) => json.as[PermissionScopes].toOption
        currentOrCorrupt match
          case None => state
          case Some(current) =>
            import io.circe.syntax.*
            val updated = row
              .updated("scopes", f(current).asJson)
              .updated("updatedAt", EpochMillis.instantEncoder(t))
              // Legacy key too — `db.all` sorts raw rows by it (see injectFramework*).
              .updated(EntityRecord.UpdatedAtField, EpochMillis.instantEncoder(t))
            state.updated(
              entity,
              state.getOrElse(entity, Map.empty).updated(userId.toRef, updated)
            )

  // Replay tolerates lifecycle events for absent effect rows.
  private def updateTrackedEffect(
      state: RawDb,
      teId: RefTo[TrackedEffect],
      now: Instant
  )(f: TrackedEffect => TrackedEffect): RawDb =
    val ref = teId.toRef
    state.get(TrackedEffectEntity).flatMap(_.get(ref)) match
      case None => state
      case Some(rawInstance) =>
        TrackedEffectCodec.decodeFromMap(rawInstance) match
          case Left(_) => state
          case Right(te) =>
            val updated = f(te).copy(updatedAt = now)
            val data = withRecordTimestamps(
              TrackedEffectCodec.encodeAsMap(updated),
              updated.createdAt,
              updated.updatedAt
            )
            val inner = state.getOrElse(TrackedEffectEntity, Map.empty).updated(ref, data)
            state.updated(TrackedEffectEntity, inner)

  /** Find the in-flight attempt with the given number and replace its `outcome`. If no matching
    * open attempt exists (couldn't happen on a well-formed event sequence), leaves the list
    * unchanged — same lenient policy as `updateTrackedEffect`.
    */
  private def closeAttempt(
      attempts: List[EffectAttempt],
      attemptNumber: Int,
      outcome: AttemptOutcome,
      replaceOutcomeUnknown: Boolean = false
  ): List[EffectAttempt] =
    attempts.map { a =>
      val canReplaceUnknown = replaceOutcomeUnknown && a.outcome.exists(
        _.isInstanceOf[AttemptOutcome.OutcomeUnknown]
      )
      if a.attemptNumber == attemptNumber && (a.outcome.isEmpty || canReplaceUnknown) then
        a.copy(outcome = Some(outcome))
      else a
    }

  private[marcel] val UserEntity: EntityName = MarcelEntity.of[User].name
  private[marcel] val TrackedJobEntity: EntityName = MarcelEntity.of[TrackedJob].name
  private[marcel] val TrackedEffectEntity: EntityName = MarcelEntity.of[TrackedEffect].name

  private def writeTrackedJob(state: RawDb, job: TrackedJob): RawDb =
    val entityName = TrackedJobEntity
    val data = withRecordTimestamps(TrackedJobCodec.encodeAsMap(job), job.createdAt, job.updatedAt)
    val ref = job.id.toRef
    val inner = state.getOrElse(entityName, Map.empty).updated(ref, data)
    state.updated(entityName, inner)

  private def updateTrackedJob(
      state: RawDb,
      jobId: RefTo[TrackedJob],
      now: Instant
  )(f: TrackedJob => TrackedJob): RawDb =
    val entityName = TrackedJobEntity
    val ref = jobId.toRef
    state.get(entityName).flatMap(_.get(ref)) match
      case None => state
      case Some(rawInstance) =>
        TrackedJobCodec.decodeFromMap(rawInstance) match
          case Left(_) => state
          case Right(job) =>
            val updated = f(job).copy(updatedAt = now)
            val data = withRecordTimestamps(
              TrackedJobCodec.encodeAsMap(updated),
              updated.createdAt,
              updated.updatedAt
            )
            val inner = state.getOrElse(entityName, Map.empty).updated(ref, data)
            state.updated(entityName, inner)

  private def closeJobAttempt(
      attempts: List[JobAttempt],
      attemptNumber: Int,
      outcome: JobAttemptOutcome
  ): List[JobAttempt] =
    attempts.map { attempt =>
      if attempt.attemptNumber == attemptNumber && attempt.outcome.isEmpty then
        attempt.copy(outcome = Some(outcome))
      else attempt
    }

  private[marcel] def projectFrom(
      initial: RawDb,
      events: List[Event],
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry = MigrationRegistry.empty
  ): RawDb =
    events.foldLeft(initial)(applyEvent(_, _, defs, migrations))

  /** The rows `applyEvent` can write for `event`. */
  private[marcel] def changedRows(event: Event): List[RowKey] = event match
    case Event.EntityCreated(_, entity, ref, _, _) => List(RowKey(entity, ref))
    case Event.FieldUpdated(_, entity, ref, _, _, _) => List(RowKey(entity, ref))
    case Event.EntityDeleted(_, entity, ref, _) => List(RowKey(entity, ref))
    case _: (Event.UserScopesGranted | Event.UserScopesRevoked) =>
      List(RowKey(UserEntity, event.refOf))
    case _: (Event.CommandInvoked | Event.CommandRejected | Event.AppEventProduced) => Nil
    case _: (Event.EffectRequested | Event.EffectMaterialized | Event.EffectSkipped |
          Event.EffectAttempted | Event.EffectAttemptSucceeded |
          Event.EffectLocalCompletionRejected | Event.EffectAttemptFailed |
          Event.EffectDispatchFailed | Event.EffectNeedsManualReconciliation |
          Event.EffectAutoReconciliationStarted | Event.EffectReconciled |
          Event.EffectReconciliationResolved) =>
      RowKey(TrackedEffectEntity, event.refOf) ::
        Carrier
          .closedBy(event)
          .toList
          .map(closing => RowKey(TrackedJobEntity, closing.producer.carrier.toRef))
    case request: Event.JobRequested =>
      RowKey(TrackedJobEntity, event.refOf) ::
        Carrier
          .requestedFor(request)
          .toList
          .map(job => RowKey(TrackedEffectEntity, job.effect.toRef))
    case _: (Event.JobMaterialized | Event.JobSkipped | Event.JobAttempted | Event.JobLeaseRenewed |
          Event.JobSucceeded | Event.JobFailed | Event.JobCancelled) =>
      List(RowKey(TrackedJobEntity, event.refOf))

  /** The rows of `event` that a later `applyEvent` can read to write another row: an effect's row
    * depends on the jobs requested for it. A replay of only some rows keeps them too.
    */
  private[marcel] def rowsReadByOthers(event: Event): List[RowKey] =
    changedRows(event).filter(_.entity == TrackedJobEntity)

  def projectAll(
      events: List[Event],
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry = MigrationRegistry.empty
  ): RawDb =
    projectFrom(Map.empty, events, defs, migrations)

  /** Write framework-managed fields (id, createdAt, updatedAt) into the instance map at the names
    * the entity declared. For derived entities (`derives MarcelEntity`) the names come from
    * `EntityDef.frameworkFields`; the case class's decoder reads them back as `id`/`createdAt`/
    * `updatedAt` properties. For raw entities (manual `EntityDef[Json]`) we fall back to the legacy
    * `_createdAt`/`_updatedAt` keys so query-side sorting helpers keep working.
    */
  private def injectFrameworkOnCreate(
      defs: Map[EntityName, EntityDef[?]],
      entity: EntityName,
      data: Map[String, Json],
      ref: Ref,
      t: Instant
  ): Map[String, Json] =
    defs.get(entity).flatMap(_.frameworkFields) match
      case Some(ff) =>
        // User-named framework fields. Always overwrite — the runtime owns these.
        data
          .updated(ff.id, Json.fromString(ref.value))
          .updated(ff.createdAt, EpochMillis.instantEncoder(t))
          .updated(ff.updatedAt, EpochMillis.instantEncoder(t))
          // Also keep the legacy keys so `db.all` sort-by-createdAt keeps working uniformly
          // across derived and raw entities. Costs ~30 bytes per instance, no semantic
          // overlap (case class decoder ignores keys it doesn't have).
          .updated(EntityRecord.CreatedAtField, EpochMillis.instantEncoder(t))
          .updated(EntityRecord.UpdatedAtField, EpochMillis.instantEncoder(t))
      case None =>
        data
          .updated(EntityRecord.CreatedAtField, EpochMillis.instantEncoder(t))
          .updated(EntityRecord.UpdatedAtField, EpochMillis.instantEncoder(t))

  private def injectFrameworkOnUpdate(
      defs: Map[EntityName, EntityDef[?]],
      entity: EntityName,
      merged: Map[String, Json],
      current: Map[String, Json],
      ref: Ref,
      t: Instant
  ): Map[String, Json] =
    defs.get(entity).flatMap(_.frameworkFields) match
      case Some(ff) =>
        // Re-pin ALL framework-managed fields after the merge — the runtime owns them, so a
        // payload key colliding with one of them must be genuinely ignored, never applied.
        // id always equals the ref (a payload id would otherwise silently corrupt the stored
        // identity); createdAt is preserved from create; updatedAt bumps to the event time.
        // Prefer the user-named key, then the legacy key, then (for a row that never saw a
        // create) the event time. The legacy fallback keeps creation time intact for rows that
        // only carry `_createdAt` — symmetric with `createdAtLegacy` below.
        val createdAtVal = current
          .get(ff.createdAt)
          .orElse(current.get(EntityRecord.CreatedAtField))
          .getOrElse(EpochMillis.instantEncoder(t))
        val createdAtLegacy = current.getOrElse(EntityRecord.CreatedAtField, createdAtVal)
        merged
          .updated(ff.id, Json.fromString(ref.value))
          .updated(ff.createdAt, createdAtVal)
          .updated(ff.updatedAt, EpochMillis.instantEncoder(t))
          .updated(EntityRecord.CreatedAtField, createdAtLegacy)
          .updated(EntityRecord.UpdatedAtField, EpochMillis.instantEncoder(t))
      case None =>
        val createdAt =
          current.getOrElse(EntityRecord.CreatedAtField, EpochMillis.instantEncoder(t))
        merged
          .updated(EntityRecord.CreatedAtField, createdAt)
          .updated(EntityRecord.UpdatedAtField, EpochMillis.instantEncoder(t))

  /** Walk the event's stored version → entity's current version, applying each evolution at index
    * `v - 1` (evolutions are 1-indexed: v1 → no evolution, v2 → first evolution applied, etc.). An
    * entity with no registered evolutions is at v1; events at v1 are passed through untouched.
    *
    * Missing evolutions (stored version > registered length) cannot happen on a clean log, since
    * the writer always stamps `currentVersionOf` at write time. They could theoretically appear if
    * the framework forgets a migration that previously shipped (caught by the boot integrity check
    * in `Runtime.create`) — when that defense fails, we leave the data as-is and emit a stderr
    * warning rather than crash mid-projection.
    */
  private def migrate(
      migrations: MigrationRegistry,
      entity: EntityName,
      ref: Ref,
      data: Map[String, Json],
      eventVersion: Version
  ): Map[String, Json] =
    val evolutions = migrations.evolutionsFor(entity)
    val target = 1 + evolutions.size
    if eventVersion.value >= target then data
    else applyEvolutionChain(entity, ref, data, eventVersion.value, target, evolutions)

  private def applyEvolutionChain(
      entity: EntityName,
      ref: Ref,
      data: Map[String, Json],
      fromVersion: Int,
      toVersion: Int,
      evolutions: List[SchemaEvolution]
  ): Map[String, Json] =
    if fromVersion >= toVersion then data
    else
      // v=1 → take evolutions(0) to reach v=2; v=2 → take evolutions(1) to reach v=3, etc.
      val idx = fromVersion - 1
      if idx < 0 || idx >= evolutions.size then
        System.err.println(
          s"WARN: missing evolution from v$fromVersion to v$toVersion; data left as-is"
        )
        data
      else
        val migrated =
          evolutions(idx).steps.foldLeft(data)((d, step) => applyStep(entity, ref, step, d))
        applyEvolutionChain(entity, ref, migrated, fromVersion + 1, toVersion, evolutions)

  private def applyStep(
      entity: EntityName,
      ref: Ref,
      step: SchemaEvolutionStep,
      data: Map[String, Json]
  ): Map[String, Json] =
    step match
      case SchemaEvolutionStep.AddField(name, default) =>
        SchemaEvolutionStep.addField(data, name, default)
      case SchemaEvolutionStep.RemoveField(name) =>
        SchemaEvolutionStep.removeField(data, name)
      case SchemaEvolutionStep.RenameField(from, to) =>
        data.get(from) match
          case None => data
          case Some(v) =>
            data.get(to) match
              // Target key already on the row with a DIFFERENT value: ambiguous — either
              // choice silently drops data, so fail loudly with the row's identity and both
              // values. Same value (or target absent): no ambiguity, rename proceeds.
              case Some(existing) if existing != v =>
                throw RenameFieldCollisionError(
                  s"${entity.value}/${ref.value}: renameField \"$from\" -> \"$to\" found the " +
                    s"target key already present with a different value " +
                    s"($from=${v.noSpaces}, $to=${existing.noSpaces}); refusing to pick one"
                )
              case _ => (data - from).updated(to, v)
      case SchemaEvolutionStep.TransformField(name, f) =>
        data.get(name).fold(data) { v =>
          val transformed =
            try f(v)
            catch
              // The macro-generated adapter throws with field/type/value context but cannot
              // know WHICH row was being projected — add the entity/ref here so the failing
              // row is identifiable from the boot/replay error alone.
              case e: TransformFieldDecodeError =>
                throw TransformFieldDecodeError(s"${entity.value}/${ref.value}: ${e.detail}")
          data.updated(name, transformed)
        }
      case SchemaEvolutionStep.Custom(transform) =>
        transform(data)

  private def withDefaults(
      defs: Map[EntityName, EntityDef[?]],
      entity: EntityName,
      data: Map[String, Json]
  ): Map[String, Json] =
    defs.get(entity) match
      case None => data
      case Some(ed) =>
        ed.fields.foldLeft(data) { case (acc, (fname, fdef)) =>
          if acc.contains(fname) then acc
          else
            fdef.defaultValue match
              case Some(j) => acc.updated(fname, j)
              case None => acc
        }
