package marcel.jobs

import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*

import java.time.Instant

import io.circe.Json

/** Framework-owned projection for durable background work. It is the generalized operational row
  * behind async effects, delayed emissions, cron executions, and app-defined jobs.
  *
  * The event log remains the source of truth: `TrackedJob` is rebuilt from `job.*` events during
  * replay, just like `TrackedEffect` is rebuilt from `effect.*` events today. Apps may read this
  * row for admin/debug UI, but must not write it directly.
  */
@systemEntity
case class TrackedJob(
    id: RefTo[TrackedJob],
    createdAt: Instant,
    updatedAt: Instant,
    jobType: String,
    payload: Json,
    context: List[Ref],
    runAt: Instant,
    groupKey: String,
    priority: Int,
    status: JobStatus,
    attempts: List[JobAttempt],
    principalKind: JobPrincipalKind,
    principalActorId: Option[String],
    principalSystemScope: AsyncWriteScope,
    dataMode: PersistedAsyncDataMode = PersistedAsyncDataMode.CapturedAtRequest,
    preparedPayload: Option[Json] = None,
    preparedVersion: Option[Int] = None,
    preparedSchemaFingerprint: Option[String] = None,
    preparedPayloadFingerprint: Option[String] = None,
    materializedAt: Option[Instant] = None,
    originalJobId: Option[RefTo[TrackedJob]] = None
) extends Entity[TrackedJob] derives MarcelCodec, MarcelEntity:
  def originalJob(using db: TypedDb[Any]): Option[TrackedJob] = originalJobId.resolve

  private def retryChainRoot: RefTo[TrackedJob] = originalJobId.getOrElse(id)

  /** Retry-stable provider key: an admin retry sends the same key as the job it retries. */
  def idempotencyKey: String = retryChainRoot.value

  private[marcel] def retryRequest(
      retriedJobId: RefTo[TrackedJob],
      envelope: EventEnvelope
  ): Event.JobRequested =
    Event.JobRequested(
      eventEnvelope = envelope.copy(
        id = EventId(retriedJobId.value),
        causation = Some(CausationId(id.value))
      ),
      trackedJobId = retriedJobId,
      jobType = jobType,
      payload = payload,
      context = context,
      runAt = envelope.t,
      groupKey = groupKey,
      priority = priority,
      principal = principal,
      dataMode = dataMode,
      originalJobId = Some(retryChainRoot)
    )

  // A partly materialized row is corrupted state.
  private[marcel] def materializationFor(
      retriedJobId: RefTo[TrackedJob]
  ): Option[EventDraft] =
    (
      preparedPayload,
      preparedVersion,
      preparedSchemaFingerprint,
      preparedPayloadFingerprint,
      materializedAt
    ) match
      case (None, None, None, None, None) => None
      case (Some(payload), Some(version), Some(schema), Some(payloadFingerprint), Some(at)) =>
        Some(
          EventDraft.JobMaterialized(retriedJobId, payload, version, schema, payloadFingerprint, at)
        )
      case _ =>
        throw new IllegalStateException(s"tracked job ${id.value} is partly materialized")

  def principal: JobPrincipal = principalKind match
    case JobPrincipalKind.Actor =>
      JobPrincipal.Actor(principalActorId.map(RefTo[User].apply))
    case JobPrincipalKind.System => JobPrincipal.System(principalSystemScope)

object TrackedJob extends MarcelEntityCompanion[TrackedJob]

enum JobStatus derives MarcelCodec:
  case Queued
  case Attempting(workerId: Option[String], leaseUntil: Option[Instant])
  case Retrying(retryAt: Instant)
  case Succeeded(at: Instant)
  case Failed(reason: String, at: Instant)
  case Skipped(reason: String, at: Instant)
  case Cancelled(reason: String, at: Instant)

  private[marcel] def isTerminal: Boolean = this match
    case Queued | _: Attempting | _: Retrying => false
    case _: Succeeded | _: Failed | _: Skipped | _: Cancelled => true

  private[marcel] def isAttempting: Boolean = this match
    case _: Attempting => true
    case Queued | _: Retrying | _: Succeeded | _: Failed | _: Skipped | _: Cancelled => false

  private[marcel] def isSucceeded: Boolean = this match
    case _: Succeeded => true
    case Queued | _: Attempting | _: Retrying | _: Failed | _: Skipped | _: Cancelled => false

  private[marcel] def isFailed: Boolean = this match
    case _: Failed => true
    case Queued | _: Attempting | _: Retrying | _: Succeeded | _: Skipped | _: Cancelled => false

  private[marcel] def isCancelled: Boolean = this match
    case _: Cancelled => true
    case Queued | _: Attempting | _: Retrying | _: Succeeded | _: Failed | _: Skipped => false

  private[marcel] def canAdminRetry: Boolean = this match
    case _: Failed | _: Cancelled => true
    case Queued | _: Attempting | _: Retrying | _: Succeeded | _: Skipped => false

case class JobAttempt(
    attemptNumber: Int,
    workerId: Option[String],
    startedAt: Instant,
    leaseUntil: Option[Instant],
    outcome: Option[JobAttemptOutcome]
) derives MarcelCodec

enum JobAttemptOutcome derives MarcelCodec:
  case Succeeded(at: Instant)
  case Skipped(reason: String, at: Instant)
  case FailedAttempt(error: String, at: Instant)

  /** The attempt was still open when another attempt's outcome settled its job at `at`. */
  case Superseded(at: Instant)

object TrackedJobCodec:
  private val codec = summon[MarcelEntity[TrackedJob]].entityDef

  def encodeAsMap(job: TrackedJob): Map[String, Json] =
    marcel.core.encodeAsMap(job)(using codec.encoder)

  def decodeFromMap(data: Map[String, Json]): Either[io.circe.DecodingFailure, TrackedJob] =
    codec.decoder.decodeJson(Json.fromFields(data))
