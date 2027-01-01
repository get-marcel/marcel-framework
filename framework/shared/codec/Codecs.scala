package marcel.codec

import java.time.Instant

import io.circe.*
import io.circe.syntax.*
import marcel.async.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.jobs.*
import marcel.policy.*
import marcel.codec.EpochMillis.given
import marcel.i18n.{FrameworkCopy, Message}

object Codecs:

  /** Permits [[Message.decodeStoredField]]: only these codecs read bare-string messages. */
  final class BareMessageAccess private[codec] ()
  private given BareMessageAccess = BareMessageAccess()

  private given Encoder[RefTarget[?]] = Encoder.instance {
    case RefTarget.Resolved(ref) =>
      Json.obj(
        "kind" -> "resolved".asJson,
        "ref" -> ref.toRef.asJson
      )
    case RefTarget.Pending(temp) =>
      Json.obj(
        "kind" -> "pending".asJson,
        "sentinelId" -> temp.sentinelId.asJson
      )
  }

  private given Decoder[RefTarget[?]] = Decoder.instance { c =>
    c.get[String]("kind").flatMap {
      case "resolved" =>
        c.get[Ref]("ref").map(ref => RefTarget.Resolved(RefTo[Any](ref.value)))
      case "pending" =>
        c.get[String]("sentinelId").map(id => RefTarget.Pending(new TempRef[Any](id)))
      case other =>
        Left(DecodingFailure(s"unknown RefTarget kind: $other", c.history))
    }
  }

  // complexity-allow: one flat case per EventDraft variant.
  private def encodeEventDraft(eventDraft: EventDraft): JsonObject = eventDraft match
    case EventDraft.EntityCreated(entity, data, refOverride) =>
      JsonObject(
        "kind" -> "entity.created".asJson,
        "entity" -> entity.asJson,
        "data" -> data.asJson,
        "refOverride" -> refOverride.asJson
      )
    case EventDraft.FieldUpdated(entity, ref, data, transition) =>
      val base = JsonObject(
        "kind" -> "field.updated".asJson,
        "entity" -> entity.asJson,
        "ref" -> ref.asJson,
        "data" -> data.asJson
      )
      transition.fold(base)(t => base.add("transition", t.asJson))
    case EventDraft.EntityDeleted(entity, ref) =>
      JsonObject(
        "kind" -> "entity.deleted".asJson,
        "entity" -> entity.asJson,
        "ref" -> ref.asJson
      )
    case _: EventDraft.FileUploadRequested =>
      throw IllegalArgumentException("a file upload draft is performed, never encoded")
    case EventDraft.EffectRequested(
          effectType,
          payload,
          context,
          deliveryMode,
          dataMode,
          awaitedForMs
        ) =>
      JsonObject(
        "kind" -> "effect.requested".asJson,
        "effectType" -> effectType.asJson,
        "payload" -> payload,
        "context" -> context.asJson,
        "deliveryMode" -> deliveryMode.asJson,
        "dataMode" -> dataMode.asJson,
        "awaitedForMs" -> awaitedForMs.asJson
      )
    case EventDraft.AppEventProduced(eventType, payload, context) =>
      JsonObject(
        "kind" -> "event.produced".asJson,
        "eventType" -> eventType.asJson,
        "payload" -> payload,
        "context" -> context.asJson
      )
    case EventDraft.ScopesGranted(user, scopes, _) =>
      JsonObject(
        "kind" -> "scopes.granted".asJson,
        "user" -> user.asJson,
        "scopes" -> scopes.asJson
      )
    case EventDraft.ScopesRevoked(user, scopes, _) =>
      JsonObject(
        "kind" -> "scopes.revoked".asJson,
        "user" -> user.asJson,
        "scopes" -> scopes.asJson
      )
    case EventDraft.JobRequested(jobType, payload, context, runAt, groupKey, priority, dataMode) =>
      JsonObject(
        "kind" -> "job.requested".asJson,
        "jobType" -> jobType.asJson,
        "payload" -> payload,
        "context" -> context.asJson,
        "runAt" -> runAt.asJson,
        "groupKey" -> groupKey.asJson,
        "priority" -> priority.asJson,
        "dataMode" -> dataMode.asJson
      )
    case EventDraft.DelayedEmission(drafts, runAt, groupKey, priority) =>
      JsonObject(
        "kind" -> "delayed.emission".asJson,
        "drafts" -> Json.fromValues(drafts.map(d => Json.fromJsonObject(encodeEventDraft(d)))),
        "runAt" -> runAt.asJson,
        "groupKey" -> groupKey.asJson,
        "priority" -> priority.asJson
      )
    case EventDraft.DelayedEmissionAfter(drafts, delayMs, groupKey, priority) =>
      JsonObject(
        "kind" -> "delayed.emission.after".asJson,
        "drafts" -> Json.fromValues(drafts.map(d => Json.fromJsonObject(encodeEventDraft(d)))),
        "delayMs" -> delayMs.asJson,
        "groupKey" -> groupKey.asJson,
        "priority" -> priority.asJson
      )
    case EventDraft.CronScheduled(
          drafts,
          firstRunAt,
          intervalMs,
          remainingRuns,
          groupKey,
          priority
        ) =>
      JsonObject(
        "kind" -> "cron.scheduled".asJson,
        "drafts" -> Json.fromValues(drafts.map(d => Json.fromJsonObject(encodeEventDraft(d)))),
        "firstRunAt" -> firstRunAt.asJson,
        "intervalMs" -> intervalMs.asJson,
        "remainingRuns" -> remainingRuns.asJson,
        "groupKey" -> groupKey.asJson,
        "priority" -> priority.asJson
      )
    case EventDraft.CronScheduledAfter(
          drafts,
          firstDelayMs,
          intervalMs,
          remainingRuns,
          groupKey,
          priority
        ) =>
      JsonObject(
        "kind" -> "cron.scheduled.after".asJson,
        "drafts" -> Json.fromValues(drafts.map(d => Json.fromJsonObject(encodeEventDraft(d)))),
        "firstDelayMs" -> firstDelayMs.asJson,
        "intervalMs" -> intervalMs.asJson,
        "remainingRuns" -> remainingRuns.asJson,
        "groupKey" -> groupKey.asJson,
        "priority" -> priority.asJson
      )
    case EventDraft.EffectAttempted(
          trackedEffectId,
          attemptNumber,
          executionJobId,
          executionAttemptNumber,
          startedAt
        ) =>
      JsonObject(
        "kind" -> "effect.attempted".asJson,
        "trackedEffectId" -> trackedEffectId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "executionJobId" -> executionJobId.asJson,
        "executionAttemptNumber" -> executionAttemptNumber.asJson,
        "startedAt" -> startedAt.asJson
      )
    case EventDraft.EffectMaterialized(
          trackedEffectId,
          preparedPayload,
          preparedVersion,
          schemaFingerprint,
          payloadFingerprint,
          materializedAt
        ) =>
      JsonObject(
        "kind" -> "effect.materialized".asJson,
        "trackedEffectId" -> trackedEffectId.asJson,
        "preparedPayload" -> preparedPayload,
        "preparedVersion" -> preparedVersion.asJson,
        "schemaFingerprint" -> schemaFingerprint.asJson,
        "payloadFingerprint" -> payloadFingerprint.asJson,
        "materializedAt" -> materializedAt.asJson
      )
    case EventDraft.EffectSkipped(trackedEffectId, reason, skippedAt) =>
      JsonObject(
        "kind" -> "effect.skipped".asJson,
        "trackedEffectId" -> trackedEffectId.asJson,
        "reason" -> reason.asJson,
        "skippedAt" -> skippedAt.asJson
      )
    case EventDraft.EffectAttemptSucceeded(
          trackedEffectId,
          attemptNumber,
          finishedAt,
          carrierClose,
          isParkRepairSuperseded
        ) =>
      JsonObject(
        "kind" -> "effect.attempt.succeeded".asJson,
        "trackedEffectId" -> trackedEffectId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "finishedAt" -> finishedAt.asJson
      ).withCarrierClose(carrierClose).withParkRepairSuperseded(isParkRepairSuperseded)
    case EventDraft.EffectLocalCompletionRejected(
          trackedEffectId,
          attemptNumber,
          reason,
          rejectedAt
        ) =>
      JsonObject(
        "kind" -> "effect.local-completion.rejected".asJson,
        "trackedEffectId" -> trackedEffectId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "reason" -> reason.asJson,
        "rejectedAt" -> rejectedAt.asJson
      )
    case EventDraft.EffectAttemptFailed(
          trackedEffectId,
          attemptNumber,
          error,
          finishedAt,
          retryAt,
          outcomeUnknown,
          knownError,
          carrierClose
        ) =>
      JsonObject(
        "kind" -> "effect.attempt.failed".asJson,
        "trackedEffectId" -> trackedEffectId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "error" -> error.asJson,
        "finishedAt" -> finishedAt.asJson,
        "retryAt" -> retryAt.asJson,
        "outcomeUnknown" -> outcomeUnknown.asJson
      ).withKnownError(knownError).withCarrierClose(carrierClose)
    case EventDraft.EffectDispatchFailed(trackedEffectId, reason, failedAt, knownError) =>
      JsonObject(
        "kind" -> "effect.dispatch.failed".asJson,
        "trackedEffectId" -> trackedEffectId.asJson,
        "reason" -> reason.asJson,
        "failedAt" -> failedAt.asJson
      ).withKnownError(knownError)
    case EventDraft.EffectNeedsManualReconciliation(
          trackedEffectId,
          attemptNumber,
          parkReason,
          reason,
          detectedAt,
          carrierClose
        ) =>
      JsonObject(
        "kind" -> "effect.needs-reconciliation".asJson,
        "trackedEffectId" -> trackedEffectId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "parkReason" -> parkReason.asJson,
        "reason" -> reason.asJson,
        "detectedAt" -> detectedAt.asJson
      ).withCarrierClose(carrierClose)
    case EventDraft.EffectReconciliationResolved(
          trackedEffectId,
          resolution,
          explanation,
          resolvedBy,
          resolvedAt,
          isParkRepairSuperseded
        ) =>
      JsonObject(
        "kind" -> "effect.reconciliation-resolved".asJson,
        "trackedEffectId" -> trackedEffectId.asJson,
        "resolution" -> resolution.asJson,
        "explanation" -> explanation.asJson,
        "resolvedBy" -> resolvedBy.asJson,
        "resolvedAt" -> resolvedAt.asJson
      ).withParkRepairSuperseded(isParkRepairSuperseded)
    case started: EventDraft.EffectAutoReconciliationStarted =>
      ("kind" -> "effect.auto-reconciliation-started".asJson) +: payloadFields(started)
    case reconciled: EventDraft.EffectReconciled =>
      ("kind" -> "effect.reconciled".asJson) +: payloadFields(reconciled)
    case EventDraft.JobAttempted(trackedJobId, attemptNumber, workerId, startedAt, leaseUntil) =>
      JsonObject(
        "kind" -> "job.attempted".asJson,
        "trackedJobId" -> trackedJobId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "workerId" -> workerId.asJson,
        "startedAt" -> startedAt.asJson,
        "leaseUntil" -> leaseUntil.asJson
      )
    case EventDraft.JobMaterialized(
          trackedJobId,
          preparedPayload,
          preparedVersion,
          schemaFingerprint,
          payloadFingerprint,
          materializedAt
        ) =>
      JsonObject(
        "kind" -> "job.materialized".asJson,
        "trackedJobId" -> trackedJobId.asJson,
        "preparedPayload" -> preparedPayload,
        "preparedVersion" -> preparedVersion.asJson,
        "schemaFingerprint" -> schemaFingerprint.asJson,
        "payloadFingerprint" -> payloadFingerprint.asJson,
        "materializedAt" -> materializedAt.asJson
      )
    case EventDraft.JobSkipped(trackedJobId, reason, skippedAt) =>
      JsonObject(
        "kind" -> "job.skipped".asJson,
        "trackedJobId" -> trackedJobId.asJson,
        "reason" -> reason.asJson,
        "skippedAt" -> skippedAt.asJson
      )
    case EventDraft.JobSucceeded(trackedJobId, attemptNumber, finishedAt) =>
      JsonObject(
        "kind" -> "job.succeeded".asJson,
        "trackedJobId" -> trackedJobId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "finishedAt" -> finishedAt.asJson
      )
    case EventDraft.JobFailed(trackedJobId, attemptNumber, error, finishedAt, retryAt) =>
      JsonObject(
        "kind" -> "job.failed".asJson,
        "trackedJobId" -> trackedJobId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "error" -> error.asJson,
        "finishedAt" -> finishedAt.asJson,
        "retryAt" -> retryAt.asJson
      )
    case EventDraft.JobCancelled(trackedJobId, reason, cancelledAt) =>
      JsonObject(
        "kind" -> "job.cancelled".asJson,
        "trackedJobId" -> trackedJobId.asJson,
        "reason" -> reason.asJson,
        "cancelledAt" -> cancelledAt.asJson
      )

  given Encoder[EventDraft] = Encoder.AsObject.instance(encodeEventDraft)

  // complexity-allow: one flat case per EventDraft kind.
  private def decodeEventDraft(c: HCursor): Decoder.Result[EventDraft] =
    def decodeDrafts(jsons: List[Json]): Decoder.Result[List[EventDraft]] =
      jsons.foldRight(Right(Nil): Decoder.Result[List[EventDraft]]) { (json, acc) =>
        for
          tail <- acc
          head <- decodeEventDraft(json.hcursor)
        yield head :: tail
      }
    c.get[String]("kind").flatMap {
      case "entity.created" =>
        for
          entity <- c.get[EntityName]("entity")
          data <- c.get[Map[String, Json]]("data")
          refOverride <- c.get[Option[RefTarget[?]]]("refOverride")
        yield EventDraft.EntityCreated(entity, data, refOverride)
      case "field.updated" =>
        for
          entity <- c.get[EntityName]("entity")
          ref <- c.get[Ref]("ref")
          data <- c.get[Map[String, Json]]("data")
          transition <- c.get[Option[String]]("transition")
        yield EventDraft.FieldUpdated(entity, ref, data, transition)
      case "entity.deleted" =>
        for
          entity <- c.get[EntityName]("entity")
          ref <- c.get[Ref]("ref")
        yield EventDraft.EntityDeleted(entity, ref)
      case "effect.requested" =>
        for
          effectType <- c.get[String]("effectType")
          payload <- c.get[Json]("payload")
          context <- c.get[List[Ref]]("context")
          deliveryMode <- c.get[EffectDeliveryMode]("deliveryMode")
          dataMode <- c.get[PersistedAsyncDataMode]("dataMode")
          awaitedForMs <- c.get[Option[Long]]("awaitedForMs")
        yield EventDraft.EffectRequested(
          effectType,
          payload,
          context,
          deliveryMode,
          dataMode,
          awaitedForMs
        )
      case "event.produced" =>
        for
          eventType <- c.get[String]("eventType")
          payload <- c.get[Json]("payload")
          context <- c.get[List[Ref]]("context")
        yield EventDraft.AppEventProduced(eventType, payload, context)
      // Scope drafts are NOT deserializable: decoding would re-mint the ScopeGrantProof,
      // letting app code build a grant draft from JSON and return it from any handler —
      // bypassing the per-handler budget. Nothing legitimately serializes them either:
      // scheduled grants (the only path that persists drafts as JSON) are rejected at
      // enqueue. Fail loud instead of forging a proof.
      case "scopes.granted" | "scopes.revoked" =>
        Left(
          io.circe.DecodingFailure(
            "scope-grant drafts cannot be deserialized — they are minted only through the " +
              "ScopeGrant capability (grants cannot be scheduled, so none is ever persisted " +
              "in draft form)",
            c.history
          )
        )
      case "job.requested" =>
        for
          jobType <- c.get[String]("jobType")
          payload <- c.get[Json]("payload")
          context <- c.get[List[Ref]]("context")
          runAt <- c.get[Instant]("runAt")
          groupKey <- c.get[Option[String]]("groupKey").map(_.getOrElse(""))
          priority <- c.get[Option[Int]]("priority").map(_.getOrElse(0))
          dataMode <- c.get[PersistedAsyncDataMode]("dataMode")
        yield EventDraft.JobRequested(
          jobType,
          payload,
          context,
          runAt,
          groupKey,
          priority,
          dataMode
        )
      case "delayed.emission" =>
        for
          draftJsons <- c.get[List[Json]]("drafts")
          drafts <- decodeDrafts(draftJsons)
          runAt <- c.get[Instant]("runAt")
          groupKey <- c.get[Option[String]]("groupKey").map(_.getOrElse(""))
          priority <- c.get[Option[Int]]("priority").map(_.getOrElse(0))
        yield EventDraft.DelayedEmission(drafts, runAt, groupKey, priority)
      case "delayed.emission.after" =>
        for
          draftJsons <- c.get[List[Json]]("drafts")
          drafts <- decodeDrafts(draftJsons)
          delayMs <- c.get[Long]("delayMs")
          groupKey <- c.get[Option[String]]("groupKey").map(_.getOrElse(""))
          priority <- c.get[Option[Int]]("priority").map(_.getOrElse(0))
        yield EventDraft.DelayedEmissionAfter(drafts, delayMs, groupKey, priority)
      case "cron.scheduled" =>
        for
          draftJsons <- c.get[List[Json]]("drafts")
          drafts <- decodeDrafts(draftJsons)
          firstRunAt <- c.get[Instant]("firstRunAt")
          intervalMs <- c.get[Long]("intervalMs")
          remainingRuns <- c.get[Option[Int]]("remainingRuns")
          groupKey <- c.get[Option[String]]("groupKey").map(_.getOrElse(""))
          priority <- c.get[Option[Int]]("priority").map(_.getOrElse(0))
        yield EventDraft.CronScheduled(
          drafts,
          firstRunAt,
          intervalMs,
          remainingRuns,
          groupKey,
          priority
        )
      case "cron.scheduled.after" =>
        for
          draftJsons <- c.get[List[Json]]("drafts")
          drafts <- decodeDrafts(draftJsons)
          firstDelayMs <- c.get[Long]("firstDelayMs")
          intervalMs <- c.get[Long]("intervalMs")
          remainingRuns <- c.get[Option[Int]]("remainingRuns")
          groupKey <- c.get[Option[String]]("groupKey").map(_.getOrElse(""))
          priority <- c.get[Option[Int]]("priority").map(_.getOrElse(0))
        yield EventDraft.CronScheduledAfter(
          drafts,
          firstDelayMs,
          intervalMs,
          remainingRuns,
          groupKey,
          priority
        )
      case "effect.attempted" =>
        for
          trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
          attemptNumber <- c.get[Int]("attemptNumber")
          executionJobId <- c.get[RefTo[TrackedJob]]("executionJobId")
          executionAttemptNumber <- c.get[Int]("executionAttemptNumber")
          startedAt <- c.get[Instant]("startedAt")
        yield EventDraft.EffectAttempted(
          trackedEffectId,
          attemptNumber,
          executionJobId,
          executionAttemptNumber,
          startedAt
        )
      case "effect.attempt.succeeded" =>
        for
          trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
          attemptNumber <- c.get[Int]("attemptNumber")
          finishedAt <- c.get[Instant]("finishedAt")
          carrierClose <- storedSuccessCarrierClose(c)
          isParkRepairSuperseded <- storedParkRepairSuperseded(c)
        yield EventDraft.EffectAttemptSucceeded(
          trackedEffectId,
          attemptNumber,
          finishedAt,
          carrierClose,
          isParkRepairSuperseded
        )
      case "effect.local-completion.rejected" =>
        for
          trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
          attemptNumber <- c.get[Int]("attemptNumber")
          reason <- c.get[String]("reason")
          rejectedAt <- c.get[Instant]("rejectedAt")
        yield EventDraft.EffectLocalCompletionRejected(
          trackedEffectId,
          attemptNumber,
          reason,
          rejectedAt
        )
      case "effect.attempt.failed" =>
        for
          trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
          attemptNumber <- c.get[Int]("attemptNumber")
          error <- c.get[String]("error")
          finishedAt <- c.get[Instant]("finishedAt")
          retryAt <- c.get[Option[Instant]]("retryAt")
          outcomeUnknown <- c.get[Boolean]("outcomeUnknown")
          knownError <- c.get[Option[Json]]("knownError")
          carrierClose <- storedCarrierClose(c, None)(_.providerAttemptNumber)
        yield EventDraft.EffectAttemptFailed(
          trackedEffectId,
          attemptNumber,
          error,
          finishedAt,
          retryAt,
          outcomeUnknown,
          knownError,
          carrierClose
        )
      case "effect.dispatch.failed" =>
        for
          trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
          reason <- c.get[String]("reason")
          failedAt <- c.get[Instant]("failedAt")
          knownError <- c.get[Option[Json]]("knownError")
        yield EventDraft.EffectDispatchFailed(trackedEffectId, reason, failedAt, knownError)
      case "effect.needs-reconciliation" =>
        for
          trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
          attemptNumber <- c.get[Int]("attemptNumber")
          parkReason <- c.get[ManualParkReason]("parkReason")
          reason <- c.get[String]("reason")
          detectedAt <- c.get[Instant]("detectedAt")
          recovery <- c.get[Option[LegacyRecovery]]("recovery")
          carrierClose <- storedParkCarrierClose(c, recovery)
        yield EventDraft.EffectNeedsManualReconciliation(
          trackedEffectId,
          attemptNumber,
          parkReason,
          reason,
          detectedAt,
          carrierClose
        )
      case "effect.reconciliation-resolved" =>
        for
          trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
          resolution <- c.get[EffectReconciliationResolution]("resolution")
          explanation <- c.get[String]("explanation")
          resolvedBy <- c.get[RefTo[User]]("resolvedBy")
          resolvedAt <- c.get[Instant]("resolvedAt")
          isParkRepairSuperseded <- storedParkRepairSuperseded(c)
        yield EventDraft.EffectReconciliationResolved(
          trackedEffectId,
          resolution,
          explanation,
          resolvedBy,
          resolvedAt,
          isParkRepairSuperseded
        )
      case "effect.auto-reconciliation-started" => c.as[EventDraft.EffectAutoReconciliationStarted]
      case "effect.reconciled" => c.as[EventDraft.EffectReconciled]
      case "job.attempted" =>
        for
          trackedJobId <- c.get[RefTo[TrackedJob]]("trackedJobId")
          attemptNumber <- c.get[Int]("attemptNumber")
          workerId <- c.get[Option[String]]("workerId")
          startedAt <- c.get[Instant]("startedAt")
          leaseUntil <- c.get[Option[Instant]]("leaseUntil")
        yield EventDraft.JobAttempted(
          trackedJobId,
          attemptNumber,
          workerId,
          startedAt,
          leaseUntil
        )
      case "job.succeeded" =>
        for
          trackedJobId <- c.get[RefTo[TrackedJob]]("trackedJobId")
          attemptNumber <- c.get[Int]("attemptNumber")
          finishedAt <- c.get[Instant]("finishedAt")
        yield EventDraft.JobSucceeded(trackedJobId, attemptNumber, finishedAt)
      case "job.failed" =>
        for
          trackedJobId <- c.get[RefTo[TrackedJob]]("trackedJobId")
          attemptNumber <- c.get[Int]("attemptNumber")
          error <- c.get[String]("error")
          finishedAt <- c.get[Instant]("finishedAt")
          retryAt <- c.get[Option[Instant]]("retryAt")
        yield EventDraft.JobFailed(trackedJobId, attemptNumber, error, finishedAt, retryAt)
      case "job.cancelled" =>
        for
          trackedJobId <- c.get[RefTo[TrackedJob]]("trackedJobId")
          reason <- c.get[String]("reason")
          cancelledAt <- c.get[Instant]("cancelledAt")
        yield EventDraft.JobCancelled(trackedJobId, reason, cancelledAt)
      case other =>
        Left(DecodingFailure(s"unknown EventDraft kind: $other", c.history))
    }

  given Decoder[EventDraft] = Decoder.instance(decodeEventDraft)

  /** A refusal as HTTP carries it: without `detail`, and a defect without its diagnostic. */
  given Encoder.AsObject[OperationError] =
    refusalEncoder(defect => "message" -> OperationError.message(defect).asJson)

  /** A defect reads back with `diagnostic = None`; a defect code this build does not know reads as
    * a form error with the same fixed sentence.
    */
  given Decoder[OperationError] = refusalDecoder(c =>
    c.get[String]("code")
      .map(wire =>
        DefectCode
          .fromWire(wire)
          .fold(OperationError.Form(wire, OperationError.defectMessage))(
            OperationError.Defect(_, None)
          )
      )
  )

  private val storedRefusalEncoder: Encoder.AsObject[OperationError] = refusalEncoder {
    case OperationError.Defect(_, Some(diagnostic)) => "diagnostic" -> diagnostic.asJson
    case OperationError.Defect(code, None) =>
      throw new IllegalStateException(s"defect ${code.wire} has no diagnostic to persist")
  }

  private val storedRefusalDecoder: Decoder[OperationError] = refusalDecoder(c =>
    for
      wire <- c.get[String]("code")
      diagnostic <- c.get[String]("diagnostic")
    yield DefectCode
      .fromWire(wire)
      .fold(OperationError.Form(wire, OperationError.defectMessage, Some(diagnostic)))(
        OperationError.Defect(_, Some(diagnostic))
      )
  )

  private def refusalEncoder(
      defectField: OperationError.Defect => (String, Json)
  ): Encoder.AsObject[OperationError] = Encoder.AsObject.instance {
    case OperationError.Field(field, code, message, _) =>
      JsonObject(
        "kind" -> "field".asJson,
        "field" -> field.asJson,
        "code" -> code.asJson,
        "message" -> message.asJson
      )
    case OperationError.Form(code, message, _) =>
      JsonObject(
        "kind" -> "form".asJson,
        "code" -> code.asJson,
        "message" -> message.asJson
      )
    case OperationError.Reference(entity, ref, code, message, _) =>
      JsonObject(
        "kind" -> "reference".asJson,
        "entity" -> entity.asJson,
        "ref" -> ref.asJson,
        "code" -> code.asJson,
        "message" -> message.asJson
      )
    case OperationError.Permission(code, message, _) =>
      JsonObject(
        "kind" -> "permission".asJson,
        "code" -> code.asJson,
        "message" -> message.asJson
      )
    case conflict @ OperationError.Conflict(field, code, message, _) =>
      JsonObject.fromIterable(
        List(
          "kind" -> "conflict".asJson,
          "code" -> code.asJson,
          "message" -> message.asJson
        ) ++ field.map("field" -> _.asJson) ++ conflict.facts.map("facts" -> _.asJson)
      )
    case defect: OperationError.Defect =>
      JsonObject("kind" -> "defect".asJson, "code" -> defect.code.wire.asJson, defectField(defect))
  }

  /** `message` as the `{source, args}` value it is today, falling back to a bare JSON string.
    *
    * `command.rejected` events written before the message became a [[Message]] carry
    * `"message": "..."`, and the log is NEVER rewritten (founding principle #4) — an existing dev
    * log must keep replaying. A legacy string is the message's source text with no arguments.
    */
  private def operationErrorMessage(c: HCursor): Decoder.Result[Message] =
    Message.decodeStoredField(c.downField("message"))

  private def storedParkReason(
      c: HCursor,
      recovery: Option[LegacyRecovery]
  ): Decoder.Result[ManualParkReason] =
    c.downField("parkReason").success match
      case Some(field) => field.as[ManualParkReason]
      case None =>
        val cause = if recovery.isDefined then ParkCause.CrashedMidAttempt else ParkCause.Unrecorded
        Right(ManualParkReason.Unconsultable(cause))

  private final case class LegacyCarrier(job: RefTo[TrackedJob], attemptNumber: Int)
      derives MarcelCodec

  private final case class LegacyRecovery(
      executionJobId: String,
      providerAttemptNumber: Int,
      recoveryAttemptNumber: Int
  ) derives MarcelCodec

  private def storedParkRepairSuperseded(c: HCursor): Decoder.Result[Boolean] =
    c.getOrElse[Boolean]("isParkRepairSuperseded")(false)

  private def storedSuccessCarrierClose(c: HCursor): Decoder.Result[Option[CarrierClose]] =
    c.get[Option[LegacyRecovery]]("recoveredFrom")
      .flatMap(storedCarrierClose(c, _)(_.providerAttemptNumber))

  // A park before 116.0.0 could leave ending its carrier to a later job event.
  private def storedParkCarrierClose(
      c: HCursor,
      recovery: Option[LegacyRecovery]
  ): Decoder.Result[Option[CarrierClose]] =
    storedCarrierClose(c, recovery)(_.recoveryAttemptNumber).map(_.orElse(recovery.map { legacy =>
      CarrierClose.LegacyDecidedBy(
        CarrierAttempt(RefTo[TrackedJob](legacy.executionJobId), legacy.recoveryAttemptNumber)
      )
    }))

  // Replay must credit the producer the original fold credited.
  private def storedCarrierClose(c: HCursor, recovery: Option[LegacyRecovery])(
      recoveredProducer: LegacyRecovery => Int
  ): Decoder.Result[Option[CarrierClose]] =
    c.get[Option[CarrierClose]]("carrierClose").flatMap {
      case Some(close) => Right(Some(close))
      case None =>
        c.get[Option[LegacyCarrier]]("carrier")
          .map(_.map { legacy =>
            val producer = recovery
              .filter(_.executionJobId == legacy.job.value)
              .fold(legacy.attemptNumber)(recoveredProducer)
            CarrierClose.ProducedBy(CarrierAttempt(legacy.job, producer))
          })
    }

  private def optionalOperationErrorMessage(c: HCursor): Decoder.Result[Option[Message]] =
    val field = c.downField("message")
    if field.focus.forall(_.isNull) then Right(None)
    else Message.decodeStoredField(field).map(Some(_))

  private def refusalDecoder(
      decodeDefect: HCursor => Decoder.Result[OperationError]
  ): Decoder[OperationError] = Decoder.instance { c =>
    c.get[String]("kind").flatMap {
      case "field" =>
        for
          field <- c.get[String]("field")
          code <- c.get[String]("code")
          message <- operationErrorMessage(c)
        yield OperationError.Field(field, code, message)
      case "form" =>
        for
          code <- c.get[String]("code")
          message <- operationErrorMessage(c)
        yield OperationError.Form(code, message)
      case "reference" =>
        for
          entity <- c.get[EntityName]("entity")
          ref <- c.get[Ref]("ref")
          code <- c.get[String]("code")
          message <- operationErrorMessage(c)
        yield OperationError.Reference(entity, ref, code, message)
      case "permission" =>
        for
          code <- c.get[String]("code")
          message <- operationErrorMessage(c)
        yield OperationError.Permission(code, message)
      case "conflict" =>
        for
          field <- c.get[Option[String]]("field")
          code <- c.get[String]("code")
          message <- operationErrorMessage(c)
          facts <- c.get[Option[ConflictFacts]]("facts")
        yield OperationError.Conflict(field, code, message, facts = facts)
      case "defect" => decodeDefect(c)
      case other =>
        for
          code <- c.get[Option[String]]("code").map(_.getOrElse(FrameworkErrors.Unknown))
          message <- optionalOperationErrorMessage(c)
        yield message match
          case Some(message) => OperationError.Form(code, message)
          case None =>
            val detail = Some(s"unknown error kind: $other")
            OperationError.Form(code, Message(FrameworkCopy.serverError), detail)
    }
  }

  private def envelopeFields(eventEnvelope: EventEnvelope): List[(String, Json)] = List(
    "id" -> eventEnvelope.id.asJson,
    "t" -> eventEnvelope.t.asJson,
    "txn" -> eventEnvelope.txn.asJson,
    "causation" -> eventEnvelope.causation.fold(Json.Null)(c => c.asJson)
  )

  // Omit absent optional fields so logs written before them re-encode unchanged.
  extension (fields: JsonObject)
    private def withKnownError(knownError: Option[Json]): JsonObject =
      knownError.fold(fields)(fields.add("knownError", _))

    private def withCarrierClose(carrierClose: Option[CarrierClose]): JsonObject =
      carrierClose.fold(fields)(value => fields.add("carrierClose", value.asJson))

    private def withParkRepairSuperseded(isParkRepairSuperseded: Boolean): JsonObject =
      if isParkRepairSuperseded then fields.add("isParkRepairSuperseded", true.asJson) else fields

  private given Codec.AsObject[EventDraft.EffectAutoReconciliationStarted] = MarcelCodec.derived
  private given Codec.AsObject[EventDraft.EffectReconciled] = MarcelCodec.derived

  // Absent optional fields stay absent so stored facts re-encode unchanged.
  private def payloadFields[A](payload: A)(using encoder: Encoder.AsObject[A]): JsonObject =
    encoder.encodeObject(payload).filter((_, value) => !value.isNull)

  private def obj(kind: String, eventEnvelope: EventEnvelope, rest: (String, Json)*): JsonObject =
    JsonObject.fromIterable(
      ("kind" -> kind.asJson) :: envelopeFields(eventEnvelope) ::: rest.toList
    )

  given Encoder[Event] = Encoder.AsObject.instance {
    case Event.EntityCreated(eventEnvelope, entity, ref, data, version) =>
      obj(
        "entity.created",
        eventEnvelope,
        "entity" -> entity.asJson,
        "ref" -> ref.asJson,
        "data" -> data.asJson,
        "version" -> version.asJson
      )
    case Event.FieldUpdated(eventEnvelope, entity, ref, data, version, transition) =>
      val base = obj(
        "field.updated",
        eventEnvelope,
        "entity" -> entity.asJson,
        "ref" -> ref.asJson,
        "data" -> data.asJson,
        "version" -> version.asJson
      )
      transition.fold(base)(t => base.add("transition", t.asJson))
    case Event.EntityDeleted(eventEnvelope, entity, ref, version) =>
      obj(
        "entity.deleted",
        eventEnvelope,
        "entity" -> entity.asJson,
        "ref" -> ref.asJson,
        "version" -> version.asJson
      )
    case Event.CommandInvoked(eventEnvelope, name, args, actor, clientReqId, compared) =>
      val base = obj(
        "command.invoked",
        eventEnvelope,
        "name" -> name.asJson,
        "args" -> args.asJson,
        "actor" -> actor.asJson,
        "clientReqId" -> clientReqId.asJson
      )
      compared.fold(base)(facts => base.add("compared", facts.asJson))
    case Event.CommandRejected(eventEnvelope, name, args, actor, errors, clientReqId) =>
      obj(
        "command.rejected",
        eventEnvelope,
        "name" -> name.asJson,
        "args" -> args.asJson,
        "actor" -> actor.asJson,
        "errors" -> Json.fromValues(errors.map(storedRefusalEncoder(_))),
        "clientReqId" -> clientReqId.asJson
      )
    case Event.UserScopesGranted(eventEnvelope, userId, scopes) =>
      obj(
        "user.scopes.granted",
        eventEnvelope,
        "userId" -> userId.asJson,
        "scopes" -> scopes.asJson
      )
    case Event.UserScopesRevoked(eventEnvelope, userId, scopes) =>
      obj(
        "user.scopes.revoked",
        eventEnvelope,
        "userId" -> userId.asJson,
        "scopes" -> scopes.asJson
      )
    case Event.EffectRequested(
          eventEnvelope,
          trackedEffectId,
          effectType,
          deliveryMode,
          providerIdempotencyKey,
          payload,
          context,
          principal,
          dataMode,
          awaitedForMs
        ) =>
      obj(
        "effect.requested",
        eventEnvelope,
        "trackedEffectId" -> trackedEffectId.asJson,
        "effectType" -> effectType.asJson,
        "deliveryMode" -> deliveryMode.asJson,
        "providerIdempotencyKey" -> providerIdempotencyKey.asJson,
        "payload" -> payload,
        "context" -> context.asJson,
        "dataMode" -> dataMode.asJson,
        "awaitedForMs" -> awaitedForMs.asJson,
        "principal" -> principal.asJson
      )
    case Event.EffectMaterialized(
          eventEnvelope,
          trackedEffectId,
          preparedPayload,
          preparedVersion,
          schemaFingerprint,
          payloadFingerprint,
          materializedAt
        ) =>
      obj(
        "effect.materialized",
        eventEnvelope,
        "trackedEffectId" -> trackedEffectId.asJson,
        "preparedPayload" -> preparedPayload,
        "preparedVersion" -> preparedVersion.asJson,
        "schemaFingerprint" -> schemaFingerprint.asJson,
        "payloadFingerprint" -> payloadFingerprint.asJson,
        "materializedAt" -> materializedAt.asJson
      )
    case Event.EffectSkipped(eventEnvelope, trackedEffectId, reason, skippedAt) =>
      obj(
        "effect.skipped",
        eventEnvelope,
        "trackedEffectId" -> trackedEffectId.asJson,
        "reason" -> reason.asJson,
        "skippedAt" -> skippedAt.asJson
      )
    case Event.AppEventProduced(eventEnvelope, eventType, payload, context) =>
      obj(
        "event.produced",
        eventEnvelope,
        "eventType" -> eventType.asJson,
        "payload" -> payload,
        "context" -> context.asJson
      )
    case Event.EffectAttempted(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          executionJobId,
          executionAttemptNumber,
          startedAt
        ) =>
      obj(
        "effect.attempted",
        eventEnvelope,
        "trackedEffectId" -> trackedEffectId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "executionJobId" -> executionJobId.asJson,
        "executionAttemptNumber" -> executionAttemptNumber.asJson,
        "startedAt" -> startedAt.asJson
      )
    case Event.EffectAttemptSucceeded(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          finishedAt,
          carrierClose,
          isParkRepairSuperseded
        ) =>
      obj(
        "effect.attempt.succeeded",
        eventEnvelope,
        "trackedEffectId" -> trackedEffectId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "finishedAt" -> finishedAt.asJson
      ).withCarrierClose(carrierClose).withParkRepairSuperseded(isParkRepairSuperseded)
    case Event.EffectLocalCompletionRejected(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          reason,
          rejectedAt
        ) =>
      obj(
        "effect.local-completion.rejected",
        eventEnvelope,
        "trackedEffectId" -> trackedEffectId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "reason" -> reason.asJson,
        "rejectedAt" -> rejectedAt.asJson
      )
    case Event.EffectAttemptFailed(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          error,
          finishedAt,
          retryAt,
          outcomeUnknown,
          knownError,
          carrierClose
        ) =>
      obj(
        "effect.attempt.failed",
        eventEnvelope,
        "trackedEffectId" -> trackedEffectId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "error" -> error.asJson,
        "finishedAt" -> finishedAt.asJson,
        "retryAt" -> retryAt.asJson,
        "outcomeUnknown" -> outcomeUnknown.asJson
      ).withKnownError(knownError).withCarrierClose(carrierClose)
    case Event.EffectDispatchFailed(eventEnvelope, trackedEffectId, reason, failedAt, knownError) =>
      obj(
        "effect.dispatch.failed",
        eventEnvelope,
        "trackedEffectId" -> trackedEffectId.asJson,
        "reason" -> reason.asJson,
        "failedAt" -> failedAt.asJson
      ).withKnownError(knownError)
    case Event.EffectNeedsManualReconciliation(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          parkReason,
          reason,
          detectedAt,
          carrierClose
        ) =>
      obj(
        "effect.needs-reconciliation",
        eventEnvelope,
        "trackedEffectId" -> trackedEffectId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "parkReason" -> parkReason.asJson,
        "reason" -> reason.asJson,
        "detectedAt" -> detectedAt.asJson
      ).withCarrierClose(carrierClose)
    case Event.EffectReconciliationResolved(
          eventEnvelope,
          trackedEffectId,
          resolution,
          explanation,
          resolvedBy,
          resolvedAt,
          isParkRepairSuperseded
        ) =>
      obj(
        "effect.reconciliation-resolved",
        eventEnvelope,
        "trackedEffectId" -> trackedEffectId.asJson,
        "resolution" -> resolution.asJson,
        "explanation" -> explanation.asJson,
        "resolvedBy" -> resolvedBy.asJson,
        "resolvedAt" -> resolvedAt.asJson
      ).withParkRepairSuperseded(isParkRepairSuperseded)
    case Event.EffectAutoReconciliationStarted(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          start,
          reason,
          startedAt,
          carrierClose
        ) =>
      val payload: EventDraft.EffectAutoReconciliationStarted =
        EventDraft.EffectAutoReconciliationStarted(
          trackedEffectId,
          attemptNumber,
          start,
          reason,
          startedAt,
          carrierClose
        )
      obj("effect.auto-reconciliation-started", eventEnvelope, payloadFields(payload).toList*)
    case Event.EffectReconciled(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          finding,
          reconciledAt,
          carrierClose
        ) =>
      val payload: EventDraft.EffectReconciled =
        EventDraft.EffectReconciled(
          trackedEffectId,
          attemptNumber,
          finding,
          reconciledAt,
          carrierClose
        )
      obj("effect.reconciled", eventEnvelope, payloadFields(payload).toList*)
    case Event.JobRequested(
          eventEnvelope,
          trackedJobId,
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
      val fields = obj(
        "job.requested",
        eventEnvelope,
        "trackedJobId" -> trackedJobId.asJson,
        "jobType" -> jobType.asJson,
        "payload" -> payload,
        "context" -> context.asJson,
        "runAt" -> runAt.asJson,
        "groupKey" -> groupKey.asJson,
        "priority" -> priority.asJson,
        "dataMode" -> dataMode.asJson,
        "principal" -> principal.asJson
      )
      // Requests without a retry origin keep their wire encoding.
      originalJobId.fold(fields)(id => fields.add("originalJobId", id.asJson))
    case Event.JobMaterialized(
          eventEnvelope,
          trackedJobId,
          preparedPayload,
          preparedVersion,
          schemaFingerprint,
          payloadFingerprint,
          materializedAt
        ) =>
      obj(
        "job.materialized",
        eventEnvelope,
        "trackedJobId" -> trackedJobId.asJson,
        "preparedPayload" -> preparedPayload,
        "preparedVersion" -> preparedVersion.asJson,
        "schemaFingerprint" -> schemaFingerprint.asJson,
        "payloadFingerprint" -> payloadFingerprint.asJson,
        "materializedAt" -> materializedAt.asJson
      )
    case Event.JobSkipped(eventEnvelope, trackedJobId, reason, skippedAt) =>
      obj(
        "job.skipped",
        eventEnvelope,
        "trackedJobId" -> trackedJobId.asJson,
        "reason" -> reason.asJson,
        "skippedAt" -> skippedAt.asJson
      )
    case Event.JobAttempted(
          eventEnvelope,
          trackedJobId,
          attemptNumber,
          workerId,
          startedAt,
          leaseUntil
        ) =>
      obj(
        "job.attempted",
        eventEnvelope,
        "trackedJobId" -> trackedJobId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "workerId" -> workerId.asJson,
        "startedAt" -> startedAt.asJson,
        "leaseUntil" -> leaseUntil.asJson
      )
    case Event.JobLeaseRenewed(
          eventEnvelope,
          trackedJobId,
          attemptNumber,
          workerId,
          previousLeaseUntil,
          renewedAt,
          leaseUntil
        ) =>
      obj(
        "job.lease.renewed",
        eventEnvelope,
        "trackedJobId" -> trackedJobId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "workerId" -> workerId.asJson,
        "previousLeaseUntil" -> previousLeaseUntil.asJson,
        "renewedAt" -> renewedAt.asJson,
        "leaseUntil" -> leaseUntil.asJson
      )
    case Event.JobSucceeded(eventEnvelope, trackedJobId, attemptNumber, finishedAt) =>
      obj(
        "job.succeeded",
        eventEnvelope,
        "trackedJobId" -> trackedJobId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "finishedAt" -> finishedAt.asJson
      )
    case Event.JobFailed(
          eventEnvelope,
          trackedJobId,
          attemptNumber,
          error,
          finishedAt,
          retryAt
        ) =>
      obj(
        "job.failed",
        eventEnvelope,
        "trackedJobId" -> trackedJobId.asJson,
        "attemptNumber" -> attemptNumber.asJson,
        "error" -> error.asJson,
        "finishedAt" -> finishedAt.asJson,
        "retryAt" -> retryAt.asJson
      )
    case Event.JobCancelled(eventEnvelope, trackedJobId, reason, cancelledAt) =>
      obj(
        "job.cancelled",
        eventEnvelope,
        "trackedJobId" -> trackedJobId.asJson,
        "reason" -> reason.asJson,
        "cancelledAt" -> cancelledAt.asJson
      )
  }

  /** The version of a stored event that states none. */
  private[marcel] val UnstatedVersion: Version = Version(1)

  given Decoder[Event] = Decoder.instance { c =>
    for
      kind <- c.get[String]("kind")
      id <- c.get[EventId]("id")
      t <- c.get[Instant]("t")
      txn <- c.get[TxnId]("txn")
      causation <- c.get[Option[CausationId]]("causation")
      eventEnvelope = EventEnvelope(id, t, txn, causation)
      event <- kind match
        case "entity.created" =>
          for
            entity <- c.get[EntityName]("entity")
            ref <- c.get[Ref]("ref")
            data <- c.get[Map[String, Json]]("data")
            version <- c.get[Option[Version]]("version").map(_.getOrElse(UnstatedVersion))
          yield Event.EntityCreated(eventEnvelope, entity, ref, data, version)
        case "field.updated" =>
          for
            entity <- c.get[EntityName]("entity")
            ref <- c.get[Ref]("ref")
            data <- c.get[Map[String, Json]]("data")
            version <- c.get[Option[Version]]("version").map(_.getOrElse(UnstatedVersion))
            transition <- c.get[Option[String]]("transition")
          yield Event.FieldUpdated(eventEnvelope, entity, ref, data, version, transition)
        case "entity.deleted" =>
          for
            entity <- c.get[EntityName]("entity")
            ref <- c.get[Ref]("ref")
            version <- c.get[Option[Version]]("version").map(_.getOrElse(UnstatedVersion))
          yield Event.EntityDeleted(eventEnvelope, entity, ref, version)
        case "command.invoked" =>
          for
            name <- c.get[CommandName]("name")
            args <- c.get[Map[String, Json]]("args")
            actor <- c.get[Option[RefTo[User]]]("actor")
            clientReqId <- c.get[ClientReqId]("clientReqId")
            compared <- c.get[Option[ComparedArguments]]("compared")
          yield Event.CommandInvoked(eventEnvelope, name, args, actor, clientReqId, compared)
        case "command.rejected" =>
          for
            name <- c.get[CommandName]("name")
            args <- c.get[Map[String, Json]]("args")
            actor <- c.get[Option[RefTo[User]]]("actor")
            errors <- c
              .get[Option[List[OperationError]]]("errors")(using
                Decoder.decodeOption(using Decoder.decodeList(using storedRefusalDecoder))
              )
              .flatMap {
                case Some(errs) => Right(errs)
                case None =>
                  for
                    reason <- Message.decodeStoredField(c.downField("reason"))
                    code <- c.get[Option[String]]("code")
                  yield List(
                    OperationError.Form(code.getOrElse(FrameworkErrors.Rejected), reason)
                  )
              }
            clientReqId <- c.get[ClientReqId]("clientReqId")
          yield Event.CommandRejected(eventEnvelope, name, args, actor, errors, clientReqId)
        case "effect.requested" =>
          for
            trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
            effectType <- c.get[String]("effectType")
            deliveryMode <- c.get[EffectDeliveryMode]("deliveryMode")
            providerIdempotencyKey <- c.get[Option[String]]("providerIdempotencyKey")
            payload <- c.get[Json]("payload")
            context <- c.get[List[Ref]]("context")
            dataMode <- c.get[PersistedAsyncDataMode]("dataMode")
            awaitedForMs <- c.get[Option[Long]]("awaitedForMs")
            principal <- c.get[JobPrincipal]("principal")
          yield Event.EffectRequested(
            eventEnvelope,
            trackedEffectId,
            effectType,
            deliveryMode,
            providerIdempotencyKey,
            payload,
            context,
            principal,
            dataMode,
            awaitedForMs
          )
        case "effect.materialized" =>
          for
            trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
            preparedPayload <- c.get[Json]("preparedPayload")
            preparedVersion <- c.get[Int]("preparedVersion")
            schemaFingerprint <- c.get[String]("schemaFingerprint")
            payloadFingerprint <- c.get[String]("payloadFingerprint")
            materializedAt <- c.get[Instant]("materializedAt")
          yield Event.EffectMaterialized(
            eventEnvelope,
            trackedEffectId,
            preparedPayload,
            preparedVersion,
            schemaFingerprint,
            payloadFingerprint,
            materializedAt
          )
        case "effect.skipped" =>
          for
            trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
            reason <- c.get[String]("reason")
            skippedAt <- c.get[Instant]("skippedAt")
          yield Event.EffectSkipped(eventEnvelope, trackedEffectId, reason, skippedAt)
        case "event.produced" =>
          for
            eventType <- c.get[String]("eventType")
            payload <- c.get[Json]("payload")
            context <- c.get[List[Ref]]("context")
          yield Event.AppEventProduced(eventEnvelope, eventType, payload, context)
        case "user.scopes.granted" =>
          for
            userId <- c.get[RefTo[User]]("userId")
            scopes <- c.get[Set[PermissionScope]]("scopes")
          yield Event.UserScopesGranted(eventEnvelope, userId, scopes)
        case "user.scopes.revoked" =>
          for
            userId <- c.get[RefTo[User]]("userId")
            scopes <- c.get[Set[PermissionScope]]("scopes")
          yield Event.UserScopesRevoked(eventEnvelope, userId, scopes)
        case "effect.attempted" =>
          for
            trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
            attemptNumber <- c.get[Int]("attemptNumber")
            executionJobId <- c.get[RefTo[TrackedJob]]("executionJobId")
            executionAttemptNumber <- c.get[Int]("executionAttemptNumber")
            startedAt <- c.get[Instant]("startedAt")
          yield Event.EffectAttempted(
            eventEnvelope,
            trackedEffectId,
            attemptNumber,
            executionJobId,
            executionAttemptNumber,
            startedAt
          )
        case "effect.attempt.succeeded" =>
          for
            trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
            attemptNumber <- c.get[Int]("attemptNumber")
            finishedAt <- c.get[Instant]("finishedAt")
            carrierClose <- storedSuccessCarrierClose(c)
            isParkRepairSuperseded <- storedParkRepairSuperseded(c)
          yield Event.EffectAttemptSucceeded(
            eventEnvelope,
            trackedEffectId,
            attemptNumber,
            finishedAt,
            carrierClose,
            isParkRepairSuperseded
          )
        case "effect.local-completion.rejected" =>
          for
            trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
            attemptNumber <- c.get[Int]("attemptNumber")
            reason <- c.get[String]("reason")
            rejectedAt <- c.get[Instant]("rejectedAt")
          yield Event.EffectLocalCompletionRejected(
            eventEnvelope,
            trackedEffectId,
            attemptNumber,
            reason,
            rejectedAt
          )
        case "effect.attempt.failed" =>
          for
            trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
            attemptNumber <- c.get[Int]("attemptNumber")
            error <- c.get[String]("error")
            finishedAt <- c.get[Instant]("finishedAt")
            retryAt <- c.get[Option[Instant]]("retryAt")
            outcomeUnknown <- c.get[Boolean]("outcomeUnknown")
            knownError <- c.get[Option[Json]]("knownError")
            carrierClose <- storedCarrierClose(c, None)(_.providerAttemptNumber)
          yield Event.EffectAttemptFailed(
            eventEnvelope,
            trackedEffectId,
            attemptNumber,
            error,
            finishedAt,
            retryAt,
            outcomeUnknown,
            knownError,
            carrierClose
          )
        case "effect.dispatch.failed" =>
          for
            trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
            reason <- c.get[String]("reason")
            failedAt <- c.get[Instant]("failedAt")
            knownError <- c.get[Option[Json]]("knownError")
          yield Event.EffectDispatchFailed(
            eventEnvelope,
            trackedEffectId,
            reason,
            failedAt,
            knownError
          )
        case "effect.needs-reconciliation" =>
          for
            trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
            attemptNumber <- c.get[Int]("attemptNumber")
            reason <- c.get[String]("reason")
            detectedAt <- c.get[Instant]("detectedAt")
            recovery <- c.get[Option[LegacyRecovery]]("recovery")
            parkReason <- storedParkReason(c, recovery)
            carrierClose <- storedParkCarrierClose(c, recovery)
          yield Event.EffectNeedsManualReconciliation(
            eventEnvelope,
            trackedEffectId,
            attemptNumber,
            parkReason,
            reason,
            detectedAt,
            carrierClose
          )
        case "effect.reconciliation-resolved" =>
          for
            trackedEffectId <- c.get[RefTo[TrackedEffect]]("trackedEffectId")
            resolution <- c.get[EffectReconciliationResolution]("resolution")
            explanation <- c.get[String]("explanation")
            resolvedBy <- c.get[RefTo[User]]("resolvedBy")
            resolvedAt <- c.get[Instant]("resolvedAt")
            isParkRepairSuperseded <- storedParkRepairSuperseded(c)
          yield Event.EffectReconciliationResolved(
            eventEnvelope,
            trackedEffectId,
            resolution,
            explanation,
            resolvedBy,
            resolvedAt,
            isParkRepairSuperseded
          )
        case "effect.auto-reconciliation-started" =>
          c.as[EventDraft.EffectAutoReconciliationStarted]
            .map(started =>
              Event.EffectAutoReconciliationStarted(
                eventEnvelope,
                started.trackedEffectId,
                started.attemptNumber,
                started.start,
                started.reason,
                started.startedAt,
                started.carrierClose
              )
            )
        case "effect.reconciled" =>
          c.as[EventDraft.EffectReconciled]
            .map(reconciled =>
              Event.EffectReconciled(
                eventEnvelope,
                reconciled.trackedEffectId,
                reconciled.attemptNumber,
                reconciled.finding,
                reconciled.reconciledAt,
                reconciled.carrierClose
              )
            )
        case "job.requested" =>
          for
            trackedJobId <- c.get[RefTo[TrackedJob]]("trackedJobId")
            jobType <- c.get[String]("jobType")
            payload <- c.get[Json]("payload")
            context <- c.get[List[Ref]]("context")
            runAt <- c.get[Instant]("runAt")
            groupKey <- c.get[Option[String]]("groupKey").map(_.getOrElse(""))
            priority <- c.get[Option[Int]]("priority").map(_.getOrElse(0))
            principal <- c.get[JobPrincipal]("principal")
            dataMode <- c.get[PersistedAsyncDataMode]("dataMode")
            originalJobId <- c.get[Option[RefTo[TrackedJob]]]("originalJobId")
          yield Event.JobRequested(
            eventEnvelope,
            trackedJobId,
            jobType,
            payload,
            context,
            runAt,
            groupKey,
            priority,
            principal,
            dataMode,
            originalJobId
          )
        case "job.materialized" =>
          for
            trackedJobId <- c.get[RefTo[TrackedJob]]("trackedJobId")
            preparedPayload <- c.get[Json]("preparedPayload")
            preparedVersion <- c.get[Int]("preparedVersion")
            schemaFingerprint <- c.get[String]("schemaFingerprint")
            payloadFingerprint <- c.get[String]("payloadFingerprint")
            materializedAt <- c.get[Instant]("materializedAt")
          yield Event.JobMaterialized(
            eventEnvelope,
            trackedJobId,
            preparedPayload,
            preparedVersion,
            schemaFingerprint,
            payloadFingerprint,
            materializedAt
          )
        case "job.skipped" =>
          for
            trackedJobId <- c.get[RefTo[TrackedJob]]("trackedJobId")
            reason <- c.get[String]("reason")
            skippedAt <- c.get[Instant]("skippedAt")
          yield Event.JobSkipped(eventEnvelope, trackedJobId, reason, skippedAt)
        case "job.attempted" =>
          for
            trackedJobId <- c.get[RefTo[TrackedJob]]("trackedJobId")
            attemptNumber <- c.get[Int]("attemptNumber")
            workerId <- c.get[Option[String]]("workerId")
            startedAt <- c.get[Instant]("startedAt")
            leaseUntil <- c.get[Option[Instant]]("leaseUntil")
          yield Event.JobAttempted(
            eventEnvelope,
            trackedJobId,
            attemptNumber,
            workerId,
            startedAt,
            leaseUntil
          )
        case "job.lease.renewed" =>
          for
            trackedJobId <- c.get[RefTo[TrackedJob]]("trackedJobId")
            attemptNumber <- c.get[Int]("attemptNumber")
            workerId <- c.get[String]("workerId")
            previousLeaseUntil <- c.get[Instant]("previousLeaseUntil")
            renewedAt <- c.get[Instant]("renewedAt")
            leaseUntil <- c.get[Instant]("leaseUntil")
          yield Event.JobLeaseRenewed(
            eventEnvelope,
            trackedJobId,
            attemptNumber,
            workerId,
            previousLeaseUntil,
            renewedAt,
            leaseUntil
          )
        case "job.succeeded" =>
          for
            trackedJobId <- c.get[RefTo[TrackedJob]]("trackedJobId")
            attemptNumber <- c.get[Int]("attemptNumber")
            finishedAt <- c.get[Instant]("finishedAt")
          yield Event.JobSucceeded(eventEnvelope, trackedJobId, attemptNumber, finishedAt)
        case "job.failed" =>
          for
            trackedJobId <- c.get[RefTo[TrackedJob]]("trackedJobId")
            attemptNumber <- c.get[Int]("attemptNumber")
            error <- c.get[String]("error")
            finishedAt <- c.get[Instant]("finishedAt")
            retryAt <- c.get[Option[Instant]]("retryAt")
          yield Event.JobFailed(
            eventEnvelope,
            trackedJobId,
            attemptNumber,
            error,
            finishedAt,
            retryAt
          )
        case "job.cancelled" =>
          for
            trackedJobId <- c.get[RefTo[TrackedJob]]("trackedJobId")
            reason <- c.get[String]("reason")
            cancelledAt <- c.get[Instant]("cancelledAt")
          yield Event.JobCancelled(eventEnvelope, trackedJobId, reason, cancelledAt)
        case other =>
          Left(DecodingFailure(s"unknown kind: $other", c.history))
    yield event
  }
