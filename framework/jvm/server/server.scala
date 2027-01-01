package marcel.server

import marcel.async.*
import marcel.boot.*
import marcel.codec.*
import marcel.contracts.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.evolution.*
import marcel.handlers.ArgsSender
import marcel.jobs.*
import marcel.native.*
import marcel.policy.*
import marcel.read.*
// Hides the route-pattern `/`, which clashes with the http4s DSL's `/`.
import marcel.routes.{`/` as _, *}
import marcel.runtime.*
import marcel.runtime.publication.{
  IndexRequirement,
  PublishedIndex,
  ServedIndex,
  ShellAsset,
  UiRuntime
}
import marcel.schema.*
import marcel.server.CommandReceipts.{awaitTrackedEffects, awaitedEffectsOf}
import marcel.sync.*
import marcel.webhooks.*
import marcel.write.*

import java.nio.file.Path as JPath
import java.time.Instant

import cats.data.{Kleisli, OptionT}
import cats.effect.{Deferred, IO, Ref as CatsRef, Resource, SyncIO}
import cats.effect.std.Queue
import cats.effect.std.Semaphore
import cats.syntax.foldable.*
import cats.syntax.semigroupk.*
import cats.syntax.traverse.*

import scala.concurrent.duration.*
import com.comcast.ip4s.*
import fs2.Stream
import fs2.concurrent.Signal
import org.typelevel.ci.CIString
import io.circe.{Decoder, DecodingFailure, Encoder, Error as JsonError, Json}
import io.circe.syntax.*
import marcel.appaccess.{AppAccessOverview, DeclaredAccess, ManagedPeople, SignedInAccess}
import marcel.auth.{AuthMiddleware, InvitationAcceptance, PasswordResets, SupervisorProof}
import marcel.contracts.{AppServedContract, PromotionStatus, WireNames}
import marcel.contracts.AppServedContract.RequestActor
import marcel.contracts.RequestEntityDecoder.given
import marcel.effects.{
  EffectTraceTailLimit,
  FileStorageBackend,
  FileStorageError,
  ReadEffect,
  LocalFileStorage,
  PortFailure
}
import marcel.effects.{PresenceRegistry, PresenceDelta}
import marcel.i18n.{FrameworkCopy, I18nCatalogs, LocaleResolution, Messages}
import marcel.transport.*
import org.http4s.*
import org.http4s.StaticFile
import org.http4s.circe.CirceEntityCodec.circeEntityEncoder
import org.http4s.dsl.io.*
import org.http4s.headers.{Accept, `Content-Disposition`, `Content-Type`, ETag, `If-None-Match`}
import org.http4s.implicits.path
import org.http4s.server.middleware.CORS
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.websocket.WebSocketFrame
import org.typelevel.vault.Key

private object EffectReconciliationResolutionWireNames
    extends WireNames[EffectReconciliationResolution]:
  protected def wireValues: List[EffectReconciliationResolution] =
    EffectReconciliationResolution.values.toList
  def wireName(resolution: EffectReconciliationResolution): String = resolution match
    case EffectReconciliationResolution.ConfirmedSucceeded => "confirmedSucceeded"
    case EffectReconciliationResolution.ConfirmedFailed => "confirmedFailed"
    case EffectReconciliationResolution.Refire => "refire"

import EffectReconciliationResolutionWireNames.given

private final case class ReconcileEffectResolutionWire(
    resolution: EffectReconciliationResolution
) derives MarcelCodec
private final case class ReconcileEffectExplanationWire(explanation: String) derives MarcelCodec

private final case class ReconcileEffectRequest(
    explanation: String,
    resolution: EffectReconciliationResolution
)

private enum ReconcileEffectRequestError:
  case InvalidJson
  case ExplanationRequired
  case InvalidResolution

  def code: String = this match
    case InvalidJson => "INVALID_JSON"
    case ExplanationRequired => "EXPLANATION_REQUIRED"
    case InvalidResolution => "INVALID_RESOLUTION"

private final case class ReconcileEffectErrorResponse(error: String) derives MarcelCodec

private final case class ReconcileEffectResponse(
    ok: Boolean,
    effectId: String,
    resolution: EffectReconciliationResolution,
    executionJobId: Option[String]
) derives MarcelCodec

private object ReconcileEffectRequest:
  def fromJson(json: Json): Either[ReconcileEffectRequestError, ReconcileEffectRequest] =
    for
      resolutionWire <- json
        .as[ReconcileEffectResolutionWire]
        .left
        .map(_ => ReconcileEffectRequestError.InvalidResolution)
      explanationWire <- json
        .as[ReconcileEffectExplanationWire]
        .left
        .map(_ => ReconcileEffectRequestError.ExplanationRequired)
      explanation <- validateExplanation(explanationWire.explanation)
    yield ReconcileEffectRequest(explanation, resolutionWire.resolution)

  private def validateExplanation(
      explanation: String
  ): Either[ReconcileEffectRequestError, String] =
    val trimmed = explanation.trim
    Either.cond(
      trimmed.nonEmpty,
      trimmed,
      ReconcileEffectRequestError.ExplanationRequired
    )

private final case class DrainForStopRequest(
    waitMs: Long,
    holdMs: Long,
    imminentHorizonMs: Long
) derives MarcelCodec
private final case class ErrorResponse(error: String) derives MarcelCodec
private final case class ErrorDetailResponse(error: String, message: String) derives MarcelCodec
private final case class WriteRefusalResponse(error: WriteRefusalCode, message: String)
    derives MarcelCodec
private final case class DrainReadyResponse(
    status: String,
    nextWakeAt: Option[Instant],
    holdUntil: Instant
) derives MarcelCodec
private final case class DrainBusyResponse(status: String, activeWork: Int) derives MarcelCodec
private enum AdminParkedEffectStatus derives MarcelCodec:
  case NeedsManualReconciliation(reason: String, at: Instant)
private final case class DrainImminentResponse(status: String, nextWakeAt: Instant)
    derives MarcelCodec
private final case class DrainQuiescedResponse(status: String) derives MarcelCodec

private[marcel] object WriteRefusal:
  private val Marker: Key[Unit] = Key.newKey[SyncIO, Unit].unsafeRunSync()

  /** Whether the response refuses a write that this runtime did not apply. */
  def isIn(response: Response[IO]): Boolean = response.attributes.contains(Marker)

  def unapply(error: Throwable): Option[Response[IO]] =
    error match
      case Runtime.AwaitingPromotionException =>
        Some(refused(WriteRefusalCode.AwaitingPromotion, "app is starting — retry shortly"))
      case Runtime.QuiescedException => Some(reloading)
      case Runtime.StopDrainingException =>
        Some(refused(WriteRefusalCode.Stopping, "app is preparing to sleep — retry shortly"))
      case _ => None

  def reloading: Response[IO] =
    refused(WriteRefusalCode.Reloading, "app is reloading — retry shortly")

  private def refused(code: WriteRefusalCode, message: String): Response[IO] =
    Response[IO](Status.ServiceUnavailable)
      .withEntity(WriteRefusalResponse(code, message))
      .withAttribute(Marker, ())

object MarcelServer:

  /** Per-app presence fan-out. `publish` offers a delta to an unbounded intake queue (never blocks
    * the WS handler); a single drainer fiber forwards each delta IN ORDER to every subscriber's own
    * bounded queue via `tryOffer`, so a `true`/`false` for one subject can't be reordered (which
    * would strand it online). Because the drainer offers non-blockingly, one stalled connection can
    * never backpressure the drainer or grow the intake without bound — a subscriber that fills its
    * queue is EVICTED (its connection stream errors and closes, so the client reconnects onto a
    * fresh snapshot) rather than silently dropping deltas (which could strand a subject online).
    * `mutationLock` is the APP-WIDE (cross-connection) lock every presence transition takes so the
    * registry `bind`/`unbind` AND its `publish` happen atomically as a unit — otherwise a reconnect
    * racing a disconnect on the same subject (across two connections) could `bind` then
    * `enqueue(true)` while the other `enqueue(false)` lands after, leaving the client offline while
    * the registry is online. Built in [[run]]. (Non-private because the public `routes` takes it.)
    */
  final case class PresenceChannel(
      subscribe: Resource[IO, Stream[IO, PresenceDelta]],
      publish: PresenceDelta => IO[Unit],
      mutationLock: Semaphore[IO]
  )

  /** A connection's presence subscription: its bounded delivery queue plus an `overflow` signal the
    * drainer trips when the queue fills (the connection is too far behind).
    */
  private final case class PresenceSub(
      queue: Queue[IO, PresenceDelta],
      overflow: Deferred[IO, Unit]
  )

  /** Raised on a connection's outbound stream when its presence queue overflows — closes the socket
    * so the client reconnects onto a fresh snapshot instead of running with silently-dropped deltas
    * (which could strand a subject displayed online forever).
    */
  private object PresenceSubscriberLagged
      extends RuntimeException("presence subscriber lagged; closing to force resync")

  /** Depth of a connection's presence delivery queue. Falling this far behind means a wedged/dead
    * outbound socket → the connection is evicted (see [[PresenceSub]]) rather than dropped deltas.
    */
  private val PresenceSubBuffer = 256

  /** A connection's live binding: the subject it holds plus the wake generation the bind happened
    * under ([[marcel.effects.PresenceRegistry.BindResult]]). The generation MUST ride along to
    * every unbind — after a microVM restore this very connection object may be a revived zombie
    * whose finalizer fires post-wake-reset, and the registry uses the generation to ignore it.
    */
  private final case class BoundSubject(subject: String, generation: Long)

  /** Per-connection presence state, held in one `Ref` so the announce (receive fiber) and the
    * finalizer (send fiber) never race on split state. `bound` is the subject this connection holds
    * (with its bind generation); `closed` latches once the finalizer runs, so an announce that
    * arrives during teardown is a no-op rather than binding a subject that will never be unbound (a
    * permanent ghost — counts have no TTL). All transitions go through `Ref.modify`, which
    * serializes the two fibers' decisions.
    */
  private final case class ConnPresence(bound: Option[BoundSubject], closed: Boolean)

  /** `?since=<cursor>`: the last event the client has applied. */
  private object DbSinceParam extends OptionalQueryParamDecoderMatcher[String]("since")

  /** `?at=<eventId>`: the rows as of that event. */
  private object AdminAtParam extends OptionalQueryParamDecoderMatcher[String]("at")

  private object AdminLimitParam extends OptionalQueryParamDecoderMatcher[Int]("limit")
  private object AdminBeforeSeqParam extends OptionalQueryParamDecoderMatcher[Long]("before")
  private object AdminRowsCursorParam extends OptionalQueryParamDecoderMatcher[String]("cursor")
  private object AdminTxnParam extends OptionalQueryParamDecoderMatcher[String]("txn")
  private object AdminEntityParam extends OptionalQueryParamDecoderMatcher[String]("entity")
  private object AdminRefParam extends OptionalQueryParamDecoderMatcher[String]("ref")

  /** `?since=<cursor>`: the caller's last-seen incident cursor. */
  private object IncidentsSinceParam extends OptionalQueryParamDecoderMatcher[Long]("since")

  type CronSummary = SchemaCronDoc
  val CronSummary = SchemaCronDoc

  case class CronDebugRow(
      key: String,
      schedule: String,
      produces: List[String],
      priority: Int,
      remainingRuns: Option[Int],
      activeJobId: Option[String],
      nextRunAt: Option[Instant],
      status: Option[String],
      activeExecution: Option[CronExecutionDebugRow],
      lastExecution: Option[CronExecutionDebugRow]
  ) derives MarcelCodec
  case class CronExecutionDebugRow(
      jobId: String,
      status: String,
      runAt: Instant,
      updatedAt: Instant,
      attempts: Int,
      lastError: Option[String]
  ) derives MarcelCodec
  case class AppEventDebugRow(
      eventId: String,
      eventType: String,
      handlerJobId: String,
      status: String,
      producedAt: Instant,
      updatedAt: Instant,
      attempts: Int,
      lastError: Option[String]
  ) derives MarcelCodec
  case class AdminJobActionResponse(
      ok: Boolean,
      jobId: String,
      retriedJobId: Option[String] = None
  ) derives MarcelCodec

  private[marcel] enum AdminJobCancellation:
    case Cancelled, NotFound, AttemptInProgress, AlreadyTerminal, EffectJobProtected

  private enum AdminJobCancellationDecision:
    case Eligible
    case Rejected(result: AdminJobCancellation)

  private[marcel] enum AdminJobRetry:
    case Retried(retriedJobId: String)
    case NotFound, NotRetryable, HandlerUnregistered, EffectJobProtected

  private enum AdminJobRetryDecision:
    case Eligible(job: TrackedJob)
    case Rejected(result: AdminJobRetry)

  private def adminJobCancellationDecision(
      db: RawDb,
      jobId: String
  ): AdminJobCancellationDecision =
    Carrier.jobRow(db, RefTo(jobId)) match
      case None => AdminJobCancellationDecision.Rejected(AdminJobCancellation.NotFound)
      case Some(job) if EffectJob.isEffectJobType(job.jobType) =>
        AdminJobCancellationDecision.Rejected(AdminJobCancellation.EffectJobProtected)
      case Some(job) =>
        job.status match
          case JobStatus.Queued | _: JobStatus.Retrying => AdminJobCancellationDecision.Eligible
          case _: JobStatus.Attempting =>
            AdminJobCancellationDecision.Rejected(AdminJobCancellation.AttemptInProgress)
          case _: JobStatus.Succeeded | _: JobStatus.Failed | _: JobStatus.Skipped |
              _: JobStatus.Cancelled =>
            AdminJobCancellationDecision.Rejected(AdminJobCancellation.AlreadyTerminal)

  /** Cancel one safely idle ordinary job against the projection held by the writer lock. Attempting
    * jobs are deliberately excluded because this route does not own or interrupt the synchronous
    * handler fiber. Effect jobs are also excluded: a carrier and TrackedEffect lifecycle must
    * settle together through the tracked-effect reconciliation surface.
    */
  private[marcel] def cancelAdminJob(
      runtime: Runtime[IO, ?, ?, ?],
      jobId: String,
      actor: RefTo[User],
      cancelledAt: Instant,
      beforeWriterFence: IO[Unit] = IO.unit
  ): IO[AdminJobCancellation] =
    runtime.state.flatMap { before =>
      Carrier.jobRow(before, RefTo(jobId)) match
        case None => IO.pure(AdminJobCancellation.NotFound)
        case Some(job) =>
          beforeWriterFence *> CatsRef
            .of[IO, AdminJobCancellation](AdminJobCancellation.NotFound)
            .flatMap { rejected =>
              runtime
                .appendInternalWithDraftsWhenAdmitted(
                  condition = current =>
                    adminJobCancellationDecision(current.rawDb, jobId) match
                      case AdminJobCancellationDecision.Eligible => IO.pure(true)
                      case AdminJobCancellationDecision.Rejected(result) =>
                        rejected.set(result).map(_ => false),
                  builders = Nil,
                  drafts = List(
                    EventDraft.JobCancelled(
                      trackedJobId = job.id,
                      reason = s"admin:${actor.value}",
                      cancelledAt = cancelledAt
                    )
                  ),
                  principal = JobPrincipal.unprivilegedSystem,
                  causation = Some(CausationId(job.id.value))
                )
                .flatMap {
                  case Some(_) => IO.pure(AdminJobCancellation.Cancelled)
                  case None => rejected.get
                }
            }
    }

  private def adminJobRetryDecision(
      runtime: Runtime[IO, ?, ?, ?],
      db: RawDb,
      jobId: String
  ): AdminJobRetryDecision =
    Carrier.jobRow(db, RefTo(jobId)) match
      case None => AdminJobRetryDecision.Rejected(AdminJobRetry.NotFound)
      case Some(job) if EffectJob.isEffectJobType(job.jobType) =>
        AdminJobRetryDecision.Rejected(AdminJobRetry.EffectJobProtected)
      case Some(job) if !job.status.canAdminRetry =>
        AdminJobRetryDecision.Rejected(AdminJobRetry.NotRetryable)
      case Some(job) if !runtime.hasLiveJobHandler(job.jobType) =>
        AdminJobRetryDecision.Rejected(AdminJobRetry.HandlerUnregistered)
      case Some(job) => AdminJobRetryDecision.Eligible(job)

  /** Retries one terminal job, deciding eligibility and cloning it on the projection the writer
    * lock holds. An effect's carrier is refused with `EffectJobProtected`; only a person's
    * resolution of the effect replaces it.
    */
  private[marcel] def retryAdminJob(
      runtime: Runtime[IO, ?, ?, ?],
      jobId: String,
      beforeWriterFence: IO[Unit] = IO.unit
  ): IO[AdminJobRetry] =
    runtime.state.flatMap { before =>
      Carrier.jobRow(before, RefTo(jobId)) match
        case None => IO.pure(AdminJobRetry.NotFound)
        case Some(initialJob) =>
          beforeWriterFence *> runtime
            .appendInternalBatchWhenAdmitted[AdminJobRetry, RefTo[TrackedJob]](
              prepare = current =>
                IO(adminJobRetryDecision(runtime, current.rawDb, jobId) match
                  case AdminJobRetryDecision.Eligible(job) =>
                    val retriedJobId = RefTo[TrackedJob](Runtime.newEventId().value)
                    Right(
                      InternalBatch(
                        List(job.retryRequest(retriedJobId, _)),
                        job.materializationFor(retriedJobId).toList,
                        retriedJobId
                      )
                    )
                  case AdminJobRetryDecision.Rejected(result) => Left(result)),
              principal = initialJob.principal,
              causation = Some(CausationId(initialJob.id.value))
            )
            .flatMap {
              case Left(rejected) => IO.pure(rejected)
              case Right(PreparedAppend(_, Left(rejection))) => IO.raiseError(rejection)
              case Right(PreparedAppend(retriedJobId, Right(_))) =>
                IO.pure(AdminJobRetry.Retried(retriedJobId.value))
            }
    }

  def schemaDoc(opts: RuntimeOptions[?, ?, ?]): SchemaDoc =
    // System entities stay out of the published schema.
    val registry = MigrationRegistry.fromMigrations(opts.migrations)
    val readRules = opts.readPolicy.rules
    SchemaDoc(
      entities = opts.entities
        .filterNot(_.system)
        .map(e =>
          SchemaEntityDoc.fromEntityDef(
            e,
            registry.currentVersionOf(e.name),
            visibility = Some(readRules.describeVisibility(e.name))
          )
        ),
      commands = opts.handlers.map(h => SchemaCommandDoc(h.name.value)),
      queries = opts.queries.map(q => SchemaQueryDoc(q.name.value)),
      secrets = opts.declaredSecrets.map(s =>
        SchemaSecretDoc(
          s.name,
          s.description,
          present = Secrets.get(s.name).isDefined,
          masked = s.masked
        )
      ),
      crons = opts.crons.map(cron =>
        SchemaCronDoc(
          key = cron.key,
          schedule = describeCronSchedule(cron.schedule),
          produces = cron.drafts.map(describeDraft),
          priority = cron.priority,
          remainingRuns = cron.remainingRuns
        )
      ),
      webhooks = opts.webhooks.map(webhook =>
        SchemaWebhookDoc(
          name = webhook.name.value,
          path = s"/webhooks/${webhook.name.value}",
          handshake = WebhookChallenge.schemaHandshake(webhook.challenge)
        )
      ),
      presenceTimeoutMs = opts.presenceTimeout.toMillis
    )

  private def describeCronSchedule(schedule: marcel.jobs.AppCronSchedule): String =
    schedule match
      case marcel.jobs.AppCronSchedule.Every(everyMs) =>
        s"every ${everyMs}ms"
      case marcel.jobs.AppCronSchedule.DailyAt(hour, minute) =>
        f"daily at $hour%02d:$minute%02d UTC"
      case marcel.jobs.AppCronSchedule.WeeklyOn(day, hour, minute) =>
        f"weekly on ${day.toString.toLowerCase} at $hour%02d:$minute%02d UTC"

  // complexity-allow: one flat case per EventDraft variant.
  private def describeDraft(draft: EventDraft): String =
    draft match
      case EventDraft.AppEventProduced(eventType, _, _) => s"event:$eventType"
      case EventDraft.EffectRequested(effectType, _, _, _, _, _) => s"effect:$effectType"
      case EventDraft.JobRequested(jobType, _, _, _, _, _, _) => s"job:$jobType"
      case EventDraft.EntityCreated(entity, _, _) => s"entity.created:${entity.value}"
      case EventDraft.FieldUpdated(entity, _, _, _) => s"field.updated:${entity.value}"
      case EventDraft.EntityDeleted(entity, _) => s"entity.deleted:${entity.value}"
      case _: EventDraft.FileUploadRequested => "file.upload"
      case EventDraft.ScopesGranted(_, scopes, _) =>
        s"scopes.granted:${scopes.map(_.value).mkString("+")}"
      case EventDraft.ScopesRevoked(_, scopes, _) =>
        s"scopes.revoked:${scopes.map(_.value).mkString("+")}"
      case EventDraft.DelayedEmission(drafts, _, _, _) =>
        s"delayed(${drafts.map(describeDraft).mkString(",")})"
      case EventDraft.DelayedEmissionAfter(drafts, _, _, _) =>
        s"delayed(${drafts.map(describeDraft).mkString(",")})"
      case EventDraft.CronScheduled(drafts, _, _, _, _, _) =>
        s"cron(${drafts.map(describeDraft).mkString(",")})"
      case EventDraft.CronScheduledAfter(drafts, _, _, _, _, _) =>
        s"cron(${drafts.map(describeDraft).mkString(",")})"
      case _: EventDraft.EffectAttempted | _: EventDraft.EffectMaterialized |
          _: EventDraft.EffectSkipped | _: EventDraft.EffectAttemptSucceeded |
          _: EventDraft.EffectAttemptFailed | _: EventDraft.EffectDispatchFailed |
          _: EventDraft.EffectLocalCompletionRejected |
          _: EventDraft.EffectNeedsManualReconciliation |
          _: EventDraft.EffectAutoReconciliationStarted | _: EventDraft.EffectReconciled |
          _: EventDraft.EffectReconciliationResolved | _: EventDraft.JobAttempted |
          _: EventDraft.JobMaterialized | _: EventDraft.JobSkipped | _: EventDraft.JobSucceeded |
          _: EventDraft.JobFailed | _: EventDraft.JobCancelled =>
        "internal"

  private def jobStatusName(status: JobStatus): String =
    status match
      case JobStatus.Queued => "Queued"
      case JobStatus.Attempting(_, _) => "Attempting"
      case JobStatus.Retrying(_) => "Retrying"
      case JobStatus.Succeeded(_) => "Succeeded"
      case JobStatus.Failed(_, _) => "Failed"
      case JobStatus.Skipped(_, _) => "Skipped"
      case JobStatus.Cancelled(_, _) => "Cancelled"

  private def activeCronRows(schema: SchemaDoc, db: RawDb): List[CronDebugRow] =
    val cronJobs = db.trackedJobs.ofType(BuiltInJobTypes.CronExecution)

    schema.crons.map { cron =>
      val jobs = cronJobs.forGroup(cron.key).all
      val activeJobOpt = jobs
        .filterNot(_.status.isTerminal)
        .sortBy(job => (job.runAt, job.updatedAt))(using
          Ordering.Tuple2(using Ordering[Instant], newestFirst)
        )
        .headOption
      val currentJobOpt = activeJobOpt.orElse(jobs.maxByOption(_.updatedAt))
      val lastJobOpt = jobs
        .filter(job => job.status.isTerminal && job.attempts.nonEmpty)
        .maxByOption(_.updatedAt)
        .orElse(currentJobOpt)
      CronDebugRow(
        key = cron.key,
        schedule = cron.schedule,
        produces = cron.produces,
        priority = cron.priority,
        remainingRuns = cron.remainingRuns,
        activeJobId = activeJobOpt.map(_.id.value),
        nextRunAt = activeJobOpt.map(_.runAt),
        status = currentJobOpt.map(job => jobStatusName(job.status)),
        activeExecution = activeJobOpt.map(cronExecutionRow),
        lastExecution = lastJobOpt.map(cronExecutionRow)
      )
    }

  private def cronExecutionRow(job: TrackedJob): CronExecutionDebugRow =
    CronExecutionDebugRow(
      jobId = job.id.value,
      status = jobStatusName(job.status),
      runAt = job.runAt,
      updatedAt = job.updatedAt,
      attempts = job.attempts.size,
      lastError = lastJobError(job)
    )

  private def appEventRows(db: RawDb): List[AppEventDebugRow] =
    db.trackedJobs
      .ofType(BuiltInJobTypes.EventHandling)
      .all
      .flatMap { job =>
        summon[Decoder[marcel.jobs.EventHandling]]
          .decodeJson(job.payload)
          .toOption
          .map { eventHandling =>
            AppEventDebugRow(
              eventId = eventHandling.eventId.value,
              eventType = eventHandling.eventType,
              handlerJobId = job.id.value,
              status = jobStatusName(job.status),
              producedAt = job.createdAt,
              updatedAt = job.updatedAt,
              attempts = job.attempts.size,
              lastError = lastJobError(job)
            )
          }
      }
      .sortBy(_.updatedAt)(using newestFirst)

  private def lastJobError(job: TrackedJob): Option[String] =
    job.attempts.reverseIterator
      .collectFirst {
        case attempt if attempt.outcome.exists {
              case JobAttemptOutcome.FailedAttempt(_, _) => true
              case _ => false
            } =>
          attempt.outcome.collect { case JobAttemptOutcome.FailedAttempt(error, _) => error }.get
      }
      .orElse {
        job.status match
          case JobStatus.Failed(reason, _) => Some(reason)
          case JobStatus.Cancelled(reason, _) => Some(reason)
          case _ => None
      }

  private def trackedEffects(db: RawDb): List[TrackedEffect] =
    db.getOrElse(EntityName("trackedEffect"), Map.empty).values.toList.flatMap { row =>
      TrackedEffectCodec.decodeFromMap(row).toOption
    }

  private def trackedEffectAdminJson(
      runtime: Runtime[IO, ?, ?, ?],
      effect: TrackedEffect,
      db: TypedDb[Any]
  ): Json =
    import EffectReconciliationResolutionWireNames.given
    val allowedResolutions =
      if effect.status.isParkedForReconciliation then
        val confirmed = List(
          EffectReconciliationResolution.ConfirmedSucceeded,
          EffectReconciliationResolution.ConfirmedFailed
        )
        if runtime.declaredEffectMode(effect.effectType).contains(effect.deliveryMode) &&
          Runtime.asyncActorValidation(effect.principal, db).isRight
        then confirmed :+ EffectReconciliationResolution.Refire
        else confirmed
      else Nil
    val adminStatus = effect.status match
      case EffectStatus.NeedsManualReconciliation(_, reason, at) =>
        (AdminParkedEffectStatus.NeedsManualReconciliation(
          reason,
          at
        ): AdminParkedEffectStatus).asJson
      case passthrough @ (EffectStatus.Queued | EffectStatus.Attempting | _: EffectStatus.Retrying |
          _: EffectStatus.AutoReconciling | _: EffectStatus.Sent | _: EffectStatus.Failed |
          _: EffectStatus.Skipped) =>
        passthrough.asJson
    effect.asJson.mapObject(
      _.add("status", adminStatus).add("allowedResolutions", allowedResolutions.asJson)
    )

  private def effectJobRef(job: TrackedJob): Option[RefTo[TrackedEffect]] =
    EffectJob.of(job).map(_.effect)

  private def trackedJobAdminJson(
      runtime: Runtime[IO, ?, ?, ?],
      job: TrackedJob,
      effectsById: Map[RefTo[TrackedEffect], TrackedEffect],
      db: TypedDb[Any]
  ): Json =
    val related = effectJobRef(job)
      .flatMap(effectsById.get)
      .map(trackedEffectAdminJson(runtime, _, db))
      .getOrElse(Json.Null)
    job.asJson.mapObject(_.add("trackedEffect", related))

  private def conflict(message: String): IO[Response[IO]] =
    Conflict(ErrorResponse(message))

  /** Gates every DSL admin route on `marcel:admin`. */
  private def requireAdminScope(
      runtime: Runtime[IO, ?, ?, ?],
      req: Request[IO]
  ): IO[Either[Response[IO], RefTo[User]]] =
    adminAccess(runtime, AuthMiddleware.session(req).actor)
      .map(_.left.map(AdminAccessContract.errorResponse))

  private def adminAccess(
      runtime: Runtime[IO, ?, ?, ?],
      actor: Option[RefTo[User]]
  ): IO[Either[AdminAccessContract.AdminAccessError, RefTo[User]]] =
    actor match
      case None => IO.pure(Left(RequiresLoginResponse.Value))
      case Some(actorRef) =>
        AuthMiddleware.supervisorProof(actorRef) match
          case Some(_) => IO.pure(Right(AuthMiddleware.InternalAdminActor))
          case None =>
            runtime.currentDb.map { currentDb =>
              given TypedDb[Any] = currentDb
              if Users.find(actorRef).exists(_.scopes.has(PermissionScope.MarcelAdmin)) then
                Right(actorRef)
              else Left(MissingScopeResponse(PermissionScope.MarcelAdmin))
            }

  private def supervisorAccess(
      requestActor: RequestActor
  ): Either[AccessOverviewContract.SupervisorAccessError, SupervisorProof] =
    requestActor.actor
      .toRight(RequiresLoginResponse.Value)
      .flatMap(actorRef =>
        AuthMiddleware.supervisorProof(actorRef).toRight(SupervisorOnlyResponse.Value)
      )

  private def appAccessOverview(
      runtime: Runtime[IO, ?, ?, ?],
      access: DeclaredAccess,
      scopeRegistry: ScopeRegistry[?],
      requestActor: RequestActor
  ): IO[Either[AccessOverviewContract.SupervisorAccessError, AppAccessOverview]] =
    supervisorAccess(requestActor) match
      case Left(accessError) => IO.pure(Left(accessError))
      case Right(supervisor) =>
        MarcelLog.line(runtime.name, "admin.access") *>
          runtime.currentDb.map(currentDb =>
            Right(AppAccessOverview.read(supervisor, access, scopeRegistry)(using currentDb))
          )

  private def withAdminAccess[A](runtime: Runtime[IO, ?, ?, ?], requestActor: RequestActor)(
      action: IO[A]
  ): IO[Either[AdminAccessContract.AdminAccessError, A]] =
    adminAccess(runtime, requestActor.actor).flatMap {
      case Left(accessError) => IO.pure(Left(accessError))
      case Right(_) => action.map(Right(_))
    }

  private def storedFile(
      req: Request[IO],
      rawPath: String,
      appName: Option[String],
      storage: Option[FileStorageBackend]
  ): IO[Response[IO]] =
    val requested = PercentEncoding.decode(rawPath).flatMap(StoredFileRef.fromKey(_).toOption)
    val served = (storage, requested) match
      case (None, _) | (_, None) => NotFound()
      case (Some(local: LocalFileStorage), Some(file)) =>
        // Keep StaticFile: it answers conditional requests (ETag, Last-Modified).
        StaticFile
          .fromPath(fs2.io.file.Path.fromNioPath(local.destination(file)), Some(req))
          .map(_.putHeaders("Cache-Control" -> "no-cache"))
          .getOrElseF(NotFound())
      case (Some(backend), Some(file)) => backendFileResponse(backend, file, appName)
    served.map(response =>
      val isShown =
        response.headers.get[`Content-Type`].exists(found => isShownInline(found.mediaType))
      if response.status != Status.Ok || isShown then response
      else response.putHeaders(`Content-Disposition`("attachment", Map.empty))
    )

  private def isShownInline(mediaType: MediaType): Boolean =
    val (main, sub) = (mediaType.mainType, mediaType.subType)
    val isXml = sub == "xml" || sub.endsWith("+xml")
    !isXml && (Set("image", "audio", "video").contains(main) ||
      Set(("application", "pdf"), ("text", "plain")).contains((main, sub)))

  private def backendFileResponse(
      storage: FileStorageBackend,
      file: StoredFileRef,
      appName: Option[String]
  ): IO[Response[IO]] =
    given ReadEffect = ReadEffect.grant
    val key = StoredFileRef.keyOf(file)
    // readStored_! blocks on the backend, so it must stay inside IO.blocking.
    IO.blocking(storage.readStored_!(file)).flatMap {
      case Left(PortFailure.Known(FileStorageError.NotFound)) => NotFound()
      case Left(failure) =>
        MarcelLog.line(appName, s"GET stored file $key -> 502 ($failure)") *>
          BadGateway(ClientFacingErrors.internalError.asJson)
      case Right(stored) =>
        IO.pure(
          Response[IO](Status.Ok)
            .withEntity(stored.bytes)(using EntityEncoder.byteArrayEncoder[IO])
            .putHeaders("Cache-Control" -> "no-cache", `Content-Type`(stored.mediaType))
        )
    }

  // Only the `?v=` that a static page wrote names fixed content.
  private def webAsset(
      req: Request[IO],
      webDir: fs2.io.file.Path,
      rawPath: String,
      staticPages: StaticPages
  ): IO[Response[IO]] =
    try
      val decodedPath =
        java.net.URLDecoder.decode(rawPath, java.nio.charset.StandardCharsets.UTF_8)
      val assetsRoot = webDir.toNioPath.resolve("assets").normalize()
      val dest = assetsRoot.resolve(decodedPath).normalize()
      if !dest.startsWith(assetsRoot) then NotFound()
      else
        (if Exp.on(Exp.Files) then StaticBytes.response(fs2.io.file.Path.fromNioPath(dest), req)
         else StaticFile.fromPath(fs2.io.file.Path.fromNioPath(dest), Some(req)))
          .map(response =>
            if req.params.get("v").exists(staticPages.assetVersions.get(decodedPath).contains) then
              response.putHeaders("Cache-Control" -> ImmutableAsset)
            else
              response.putHeaders(
                Option.when(!staticPages.isEmpty)(StaticPages.SharedCaching).toList,
                "Cache-Control" -> "no-cache"
              )
          )
          .getOrElseF(NotFound())
    catch case _: IllegalArgumentException => NotFound()

  // A `?v=` URL names one content version of the asset, so it never changes.
  private val ImmutableAsset = "public, max-age=31536000, immutable"

  private def shellAssetCaching(req: Request[IO]): String =
    if req.params.contains("v") then ImmutableAsset else "no-cache"

  private def revalidated(
      req: Request[IO],
      revised: RevisedBody,
      contentType: `Content-Type`
  ): IO[Response[IO]] =
    val tag = EntityTag(revised.revision.value)
    val isFresh = req.headers
      .get[`If-None-Match`]
      .flatMap(_.tags)
      .exists(_.exists(_.tag == tag.tag))
    val base =
      if isFresh then Response[IO](Status.NotModified)
      else
        Response[IO](Status.Ok)
          .withEntity(revised.body)(using EntityEncoder.stringEncoder[IO])
          .withContentType(contentType)
          .withAttribute(ResponseCompression.Prepared, revised)
    IO.pure(base.putHeaders(ETag(tag)).putHeaders("Cache-Control" -> "no-cache"))

  /** The renderer for one request. Today the resolution chain has a single active link (the app
    * default), but every rejection body already goes through it, so per-user locales land here and
    * nowhere else.
    */
  private def requestMessages(
      req: Request[IO],
      i18n: I18nCatalogs
  ): Messages =
    i18n.messages(LocaleResolution.resolve(req, i18n.locales))

  def routes[A](
      runtime: Runtime[IO, ?, ?, ?],
      schema: SchemaDoc,
      readPolicy: ReadPolicy.Aux[?, A],
      authContextEncoder: Encoder[A],
      appDefs: Map[EntityName, EntityDef[?]],
      access: DeclaredAccess,
      scopeRegistry: ScopeRegistry[?],
      adminJobsEnabled: Boolean,
      webDir: fs2.io.file.Path,
      ws: WebSocketBuilder2[IO],
      // Trailing with a default so framework-test callers (positional, ending at `ws`) keep the 30s
      // default; MarcelServer.run threads the app's clamped value.
      presenceTimeout: FiniteDuration = 30.seconds,
      // The per-app presence channel. `None` disables presence (test callers of `routes` that don't
      // exercise it); `MarcelServer.run` always passes `Some`.
      presence: Option[PresenceChannel] = None,
      // The merged framework+app translation catalogs. Trailing with a default so framework-test
      // callers keep compiling; `MarcelServer.run` always passes the loaded ones.
      i18n: I18nCatalogs = I18nCatalogs.empty(
        marcel.i18n.Locales.frameworkDefault
      ),
      servedIndex: ServedIndex,
      publicSite: Option[PublicSite] = None,
      serverPages: Option[ServerPages] = None,
      staticPages: StaticPages = StaticPages.none,
      shouldScreensReconnect: Signal[IO, Boolean] = Signal.constant(false)
  ): HttpRoutes[IO] =
    val dependencies = RouteDependencies(
      runtime,
      schema,
      readPolicy,
      authContextEncoder,
      appDefs,
      access,
      scopeRegistry,
      adminJobsEnabled,
      webDir,
      ws,
      presenceTimeout,
      presence,
      i18n,
      servedIndex,
      publicSite,
      serverPages,
      staticPages,
      WebhookGetHandshake(runtime),
      shouldScreensReconnect
    )
    val all = contractRoutes(dependencies) <+>
      staticPageRoutes(dependencies) <+>
      shellRoutes(dependencies) <+>
      synchronizedRoutes(dependencies) <+>
      queryRoutes(dependencies) <+>
      webhookRoutes(dependencies) <+>
      adminDataRoutes(dependencies) <+>
      adminJobListRoutes(dependencies) <+>
      adminEffectReconciliationRoutes(dependencies) <+>
      supervisorControlRoutes(dependencies) <+>
      clientErrorRoutes(dependencies) <+>
      adminJobActionRoutes(dependencies) <+>
      publicSiteRoutes(dependencies) <+>
      pageNavigationRoutes(dependencies)
    val commands = synchronizedRoutes(dependencies)
    val queries = queryRoutes(dependencies)
    val files = staticPageRoutes(dependencies) <+> shellRoutes(dependencies)
    Kleisli(req =>
      if !Exp.on(Exp.Routes) then all(req)
      else
        areaOf(req) match
          case RouteArea.Commands => commands(req)
          case RouteArea.Queries => queries(req)
          case RouteArea.Files => files(req)
          case RouteArea.Other => all(req)
    )

  private enum RouteArea derives CanEqual:
    case Commands, Queries, Files, Other

  // Each area holds every route that can answer its addresses.
  private def areaOf(req: Request[IO]): RouteArea =
    val segments = req.pathInfo.segments
    if segments.isEmpty then if req.method == Method.GET then RouteArea.Files else RouteArea.Other
    else
      segments(0).encoded match
        case "assets" if req.method == Method.GET => RouteArea.Files
        case "__marcel" if segments.sizeIs == 2 && req.method == Method.GET =>
          if ShellAsset.Served.unapply(segments(1).encoded).isDefined then RouteArea.Files
          else RouteArea.Other
        case "__marcel" if segments.sizeIs == 3 && req.method == Method.POST =>
          segments(1).encoded match
            case "commands" => RouteArea.Commands
            case "queries" => RouteArea.Queries
            case _ => RouteArea.Other
        case _ => RouteArea.Other

  private def skippingAuthRoutes(auth: HttpRoutes[IO], rest: HttpRoutes[IO]): HttpRoutes[IO] =
    val both = auth <+> rest
    Kleisli(req =>
      if Exp.on(Exp.Routes) && areaOf(req) != RouteArea.Other then rest(req) else both(req)
    )

  private final case class RouteDependencies[A](
      runtime: Runtime[IO, ?, ?, ?],
      schema: SchemaDoc,
      readPolicy: ReadPolicy.Aux[?, A],
      authContextEncoder: Encoder[A],
      appDefs: Map[EntityName, EntityDef[?]],
      access: DeclaredAccess,
      scopeRegistry: ScopeRegistry[?],
      adminJobsEnabled: Boolean,
      webDir: fs2.io.file.Path,
      ws: WebSocketBuilder2[IO],
      presenceTimeout: FiniteDuration,
      presence: Option[PresenceChannel],
      i18n: I18nCatalogs,
      servedIndex: ServedIndex,
      publicSite: Option[PublicSite],
      serverPages: Option[ServerPages],
      staticPages: StaticPages,
      handshakeWebhook: WebhookGetHandshake,
      shouldScreensReconnect: Signal[IO, Boolean]
  ):
    val authorizedProjection =
      new AuthorizedProjection(readPolicy, appDefs, runtime.runLiveQuery, runtime.migrations)

  private def contractRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    import dependencies.*
    AppServedContract.routes(
      List(
        SchemaContract.appSchema.serverLogicSuccess(_ =>
          MarcelLog.line(runtime.name, "query schema").as(schema)
        ),
        SupervisorControlContract.nextJob.serverLogicSuccess(_ =>
          JobScheduling
            .holdForNextJob(runtime.state.map(_.trackedJobs.pending))
            .map(NextJobResponse(_))
        )
      )
    ) <+> AppServedContract.actorRoutes(
      List(
        AccessOverviewContract.appAccess.serverLogic(
          appAccessOverview(runtime, access, scopeRegistry, _)
        ),
        SupervisorControlContract.nextWake.serverLogic(requestActor =>
          withAdminAccess(runtime, requestActor)(nextWake(runtime))
        ),
        SupervisorControlContract.resetJobDrainAfterWake.serverLogic(requestActor =>
          withAdminAccess(runtime, requestActor)(runtime.resetJobDrainAfterWake.void)
        ),
        SupervisorControlContract.resetPresenceAfterWake.serverLogic(requestActor =>
          withAdminAccess(runtime, requestActor)(
            MarcelLog.line(
              runtime.name,
              "admin.presence.wake-reset — zeroing presence counts after a microVM restore"
            ) *> IO(PresenceRegistry.resetCountsOnWake())
          )
        ),
        SupervisorControlContract.promotionStatus.serverLogic(requestActor =>
          withAdminAccess(runtime, requestActor)(runtime.promotionStatus.map(PromotionResponse(_)))
        ),
        SupervisorControlContract.promote.serverLogic(requestActor =>
          withAdminAccess(runtime, requestActor)(promote(runtime)).map(_.flatten)
        )
      )
    )

  private def promote(
      runtime: Runtime[IO, ?, ?, ?]
  ): IO[Either[PromotionFailedResponse, PromotionResponse]] =
    MarcelLog.line(runtime.name, "admin.promote") *>
      runtime.promote.map(
        _.left.map(PromotionFailedResponse.of).map(_ => PromotionResponse(PromotionStatus.Promoted))
      )

  private def nextWake(runtime: Runtime[IO, ?, ?, ?]): IO[NextWakeResponse] =
    runtime.state.flatMap { db =>
      val status = marcel.jobs.JobScheduling.supervisorStatus(db.trackedJobs.pending)
      MarcelLog
        .line(
          runtime.name,
          s"admin.next-wake nextWakeAt=${status.nextWakeAt} activeAttempts=${status.activeAttempts}"
        )
        .as(NextWakeResponse(status.nextWakeAt, status.activeAttempts))
    }

  private def staticPageRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    Kleisli { req =>
      val answer =
        if req.method == Method.GET then dependencies.staticPages.at(req.uri.path.renderString)
        else None
      answer.fold(OptionT.none[IO, Response[IO]])(page =>
        OptionT.liftF(page.flatMap {
          case StaticPages.Answer.Written(document) =>
            revalidated(req, document, `Content-Type`(MediaType.text.html, Charset.`UTF-8`))
              .map(_.putHeaders(StaticPages.SharedCaching))
          case StaticPages.Answer.NotReady(reason) =>
            IO.pure(
              Response[IO](Status.ServiceUnavailable)
                .withEntity(reason)(using EntityEncoder.stringEncoder[IO])
                .putHeaders("Refresh" -> "1", "Cache-Control" -> "no-store")
            )
        })
      )
    }

  private def shellRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    import dependencies.*
    HttpRoutes.of[IO] {

      case req @ GET -> Root => indexPage(req, publicPage(req, dependencies), dependencies)

      case req @ GET -> Root / "__marcel" / "i18n" =>
        revalidated(
          req,
          i18n.payload(LocaleResolution.resolve(req, i18n.locales)),
          `Content-Type`(MediaType.application.json)
        )

      case req @ GET -> Root / "__marcel" / "i18n" / fileName =>
        marcel.i18n.Locale
          .fromTag(fileName.stripSuffix(".json"))
          .flatMap(locale => i18n.catalogJson(locale))
          .fold(NotFound())(catalog =>
            revalidated(
              req,
              RevisedBody.of(catalog.noSpaces),
              `Content-Type`(MediaType.application.json)
            )
          )

      case req @ GET -> Root / ShellAsset.Directory / UiRuntime.fileName =>
        revalidated(req, UiRuntime.script, `Content-Type`(MediaType.text.javascript))
          .map(
            _.putHeaders(
              "Cache-Control" ->
                (if req.params.get("v").contains(UiRuntime.script.revision.value) then
                   ImmutableAsset
                 else "no-cache")
            )
          )

      case req @ GET -> Root / ShellAsset.Directory / ShellAsset.Served(asset) =>
        ShellAssetFile
          .response(asset, req, webDir)
          .map(_.putHeaders("Cache-Control" -> shellAssetCaching(req)))
          .getOrElseF(NotFound())

      case req
          if req.method == Method.GET &&
            req.uri.path.renderString.startsWith(StoredFileRoute.ServedPath) =>
        val rawPath = req.uri.path.renderString.stripPrefix(StoredFileRoute.ServedPath)
        storedFile(req, rawPath, runtime.name, runtime.fileStorage)

      case req
          if req.method == Method.GET &&
            req.uri.path.renderString.startsWith("/assets/") =>
        val rawPath = req.uri.path.renderString.stripPrefix("/assets/")
        webAsset(req, webDir, rawPath, staticPages)

    }

  // Keep last: it answers every HTML GET that no earlier route matched.
  private def pageNavigationRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    Kleisli { req =>
      val page = publicPage(req, dependencies)
      val isAnswered = req.method == Method.GET &&
        !Routes.isServerPath(req.pathInfo.renderString) &&
        (HtmlAcceptance.of(req) match
          case HtmlAcceptance.Named => true
          case HtmlAcceptance.Unnamed => page.isDefined
          case HtmlAcceptance.Refused => false)
      if isAnswered then OptionT.liftF(indexPage(req, page, dependencies)) else OptionT.none
    }

  private def publicPage(
      req: Request[IO],
      dependencies: RouteDependencies[?]
  ): Option[PublicSite#Page] =
    dependencies.publicSite.flatMap(_.pageAt(req.uri.path.renderString))

  private def publicSiteRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    dependencies.publicSite.fold(HttpRoutes.empty[IO])(site =>
      val xml = `Content-Type`(MediaType.application.xml, Charset.`UTF-8`)
      HttpRoutes.of[IO] {
        case req @ GET -> Root / "robots.txt" =>
          revalidated(
            req,
            RevisedBody.of(site.robots),
            `Content-Type`(MediaType.text.plain, Charset.`UTF-8`)
          )

        case req @ GET -> Root / "sitemap.xml" =>
          anonymousRows(dependencies).flatMap(rows =>
            revalidated(req, RevisedBody.of(site.sitemap(rows)), xml)
          )

        case req @ GET -> Root / PublicSite.PartNumber(number) =>
          anonymousRows(dependencies).flatMap(rows =>
            site
              .sitemapPart(number, rows)
              .fold(NotFound())(part => revalidated(req, RevisedBody.of(part), xml))
          )
      }
    )

  private def anonymousRows[A](dependencies: RouteDependencies[A]): IO[ViewerRows[A]] =
    import dependencies.*
    runtime.currentDb.map(anonymousRowsOf(readPolicy, appDefs))

  private def anonymousRowsOf[A](
      readPolicy: ReadPolicy.Aux[?, A],
      appDefs: Map[EntityName, EntityDef[?]]
  )(db: TypedDb[Any]): ViewerRows[A] = readPolicy.viewerRows(None, db, appDefs)

  private enum HtmlAcceptance:
    case Named
    // Link preview robots often accept anything, or do not say.
    case Unnamed
    case Refused

  private object HtmlAcceptance:
    def of(req: Request[IO]): HtmlAcceptance =
      req.headers.get[Accept].map(_.values.toList) match
        case None => Unnamed
        case Some(accepted) =>
          val (named, others) = accepted.partition(_.mediaRange match
            case mediaType: MediaType =>
              mediaType.mainType == "text" && mediaType.subType == "html"
            case _ => false)
          if named.exists(_.qValue.isAcceptable) then Named
          else if named.isEmpty && others.exists(other =>
              other.qValue.isAcceptable && other.mediaRange.satisfiedBy(MediaType.text.html)
            )
          then Unnamed
          else Refused

  private def indexPage[A](
      req: Request[IO],
      page: Option[PublicSite#Page],
      dependencies: RouteDependencies[A]
  ): IO[Response[IO]] =
    import dependencies.*
    servedIndex
      .page(LocaleResolution.resolve(req, i18n.locales))
      .flatMap(
        _.fold(NotFound())(index =>
          page
            .fold(IO.pure(index))(publicIndex(req, index, _, dependencies))
            .flatMap(
              revalidated(req, _, `Content-Type`(MediaType.text.html, Charset.`UTF-8`))
            )
        )
      )

  private def publicIndex[A](
      req: Request[IO],
      index: RevisedBody,
      page: PublicSite#Page,
      dependencies: RouteDependencies[A]
  ): IO[RevisedBody] =
    import dependencies.*
    val messages = requestMessages(req, i18n)
    for
      written <- serverPages.flatTraverse(_.pageAt(page.path, messages))
      described <- describedIndex(
        index,
        page,
        messages,
        written.fold(anonymousRows(dependencies).map(rows => rows.row(_)))(serverPage =>
          IO.pure(serverPage.rows.row(_))
        ),
        runtime.name
      )
    yield written
      .flatMap(serverPage => PublishedIndex.withRoot(described.body, serverPage.root))
      .fold(described)(RevisedBody.of)

  private def describedIndex(
      index: RevisedBody,
      page: PublicSite#Page,
      messages: Messages,
      anonymousRow: IO[RowKey => Option[EntityInstance]],
      appName: Option[String]
  ): IO[RevisedBody] =
    anonymousRow
      // It may wait for a page being drawn to read the same rows.
      .flatMap(readRow =>
        blockingAppCode(RevisedBody.of(page.writeInto(index.body, readRow, messages)))
      )
      // A read policy or a description that throws must not fail the page.
      .handleErrorWith(error =>
        MarcelLog
          .line(appName, s"public page ${page.path} served without its description: $error")
          .as(index)
      )

  private def synchronizedRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    val routes = commandRoutes(dependencies) <+> databaseRoutes(dependencies) <+>
      commitWebSocketRoutes(dependencies)
    Kleisli { req =>
      val isSyncRequest = req match
        case POST -> Root / "__marcel" / "commands" / _ => true
        case GET -> Root / "__marcel" / "db" => true
        case POST -> Root / "__marcel" / "db" => true
        case GET -> Root / "__marcel" / "ws" / "commits" => true
        case _ => false
      if !isSyncRequest then routes(req)
      else
        syncProtocol(req) match
          case Left(error) =>
            OptionT.liftF(
              invalidSyncRequest(req, error, dependencies.runtime.name, dependencies.i18n)
            )
          case Right(protocol) => routes(req.withAttribute(SyncProtocolKey, protocol))
    }

  private def commandRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    import dependencies.*
    HttpRoutes.of[IO] {

      // System handlers are reachable only through /__marcel/auth/ routes.
      case POST -> Root / "__marcel" / "commands" / cmdName
          if runtime.isSystemCommand(CommandName(cmdName)) =>
        MarcelLog.line(
          runtime.name,
          s"POST /__marcel/commands/$cmdName -> 404 (system handler not exposed)"
        ) *>
          NotFound(
            Json.obj(
              "error" -> Json.fromString(FrameworkErrors.UnknownCommand),
              "command" -> Json.fromString(cmdName)
            )
          )

      case req @ POST -> Root / "__marcel" / "commands" / cmdName =>
        InteractiveWriteRoute.answer(for
          _ <- MarcelLog.line(runtime.name, s"POST /__marcel/commands/$cmdName")
          input <-
            if usesPositionedSync(req) then
              req
                .attemptAs[SyncCommandRequest]
                .value
                .map(
                  _.left
                    .map(error => DecodingFailure(error.getMessage, Nil))
                    .map(value => (value.command, Some(value.bootstrap): Option[SyncCoverRequest]))
                )
            else
              req
                .attemptAs[CommandRequest]
                .value
                .map(
                  _.left
                    .map(error => DecodingFailure(error.getMessage, Nil))
                    .map(body => (body, None))
                )
          response <- input match
            case Left(error) => invalidSyncRequest(req, error, runtime.name, i18n)
            case Right((body, request)) =>
              if body.clientReqId.startsWith(WebhookClientReqIdPrefix) then
                MarcelLog.line(
                  runtime.name,
                  s"POST /__marcel/commands/$cmdName -> 400 (reserved clientReqId prefix)"
                ) *> BadRequest(
                  Json.obj(
                    "error" -> Json.fromString("RESERVED_CLIENT_REQ_ID"),
                    "message" -> Json.fromString(
                      s"clientReqId values starting with '$WebhookClientReqIdPrefix' are reserved " +
                        "for inbound webhook dedupe"
                    )
                  )
                )
              else invokeCommandResponse(dependencies, req, cmdName, body, request)
        yield response)
    }

  private def invokeCommandResponse[A](
      dependencies: RouteDependencies[A],
      req: Request[IO],
      commandName: String,
      body: CommandRequest,
      syncRequest: Option[SyncCoverRequest]
  ): IO[Response[IO]] =
    import dependencies.*
    val actor = AuthMiddleware.session(req).actor
    // Every page asks for a positioned sync; a script does not.
    val sender =
      if syncRequest.isDefined || body.signature.isDefined then ArgsSender.Page(body.signature)
      else ArgsSender.Program
    runtime
      .invokeByNameCommit(
        CommandName(commandName),
        body.args,
        actor,
        body.causation.map(CausationId(_)),
        ClientReqId(body.clientReqId),
        sender
      )
      .attempt
      .flatMap { result =>
        (result, syncRequest) match
          case (Left(CommandRejectedError(errors)), _) =>
            operationRejectedResponse(
              errors,
              requestMessages(req, i18n),
              isOutdatedPage = runtime
                .commandByName(CommandName(commandName))
                .exists(sender.hasOutdatedSignature)
            )
          case (_, Some(request)) =>
            syncCommandOutcomeResponse(dependencies, req, request, body.clientReqId, result)
          case (_, None) =>
            commandOutcomeResponse(
              runtime,
              requestMessages(req, i18n),
              readPolicy,
              appDefs,
              actor,
              body.clientReqId,
              result
            )
      }

  private def queryRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    import dependencies.*
    HttpRoutes.of[IO] {

      // Read-only query surface. No writer lock, no commit, no event log touch — just
      // prove → validate → run against a consistent snapshot, returning the typed result.
      case req @ POST -> Root / "__marcel" / "queries" / queryName =>
        for
          _ <- MarcelLog.line(runtime.name, s"POST /__marcel/queries/$queryName")
          body <- req.as[QueryRequest]
          actor = AuthMiddleware.session(req).actor
          resp <- runtime
            .invokeQueryByName(QueryName(queryName), body.args, actor)
            .attempt
            .flatMap {
              case Right(Right(result)) => Ok(QueryResponse(result).asJson)
              case Right(Left(errors)) =>
                operationRejectedResponse(errors, requestMessages(req, i18n))
              case Left(_: UnknownQueryError) =>
                NotFound(
                  Json.obj(
                    "error" -> Json.fromString(FrameworkErrors.UnknownQuery),
                    "query" -> Json.fromString(queryName)
                  )
                )
              case Left(err: MarcelError) => InternalServerError(err.asJson)
              case Left(err) =>
                // Unexpected throwable: the class and message name internals (SQL, paths,
                // provider URLs), so they go to the log and the client gets the fixed public
                // error.
                MarcelLog.line(
                  runtime.name,
                  s"POST /__marcel/queries/$queryName -> 500 (${ClientFacingErrors.describe(err)})"
                ) *> InternalServerError(ClientFacingErrors.internalError.asJson)
            }
        yield resp

    }

  private def webhookRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    import dependencies.*
    HttpRoutes.of[IO] {

      // Registration handshake, Meta style: an UNSIGNED `GET .../webhooks/<name>?hub.challenge=...`
      // the provider's dashboard makes before it will save the endpoint. It carries no delivery, so
      // it is answered here — no signature gate (Meta signs nothing on this call; the shared
      // verify token IS the credential), no dedupe key, nothing appended to the log, and the app
      // handler never sees it. The extractor claims the path only for webhooks that declare a
      // GET-answering challenge; a GET without the `hub.*` params then falls through to the same
      // `Response.notFound` the unmatched-route path produces, so no webhook — challenge-declaring
      // or not — answers a GET any differently than it did before.
      case req @ GET -> Root / "webhooks" / handshakeWebhook(hookName, challenge) =>
        val delivery = WebhookRequest.of(
          Array.emptyByteArray,
          req.headers.headers.map(h => h.name.toString -> h.value),
          req.uri.query.params
        )
        webhookChallengeResponse(
          runtime.name,
          s"GET /webhooks/$hookName",
          WebhookChallenge.answerGet(challenge, delivery)
        )(ordinaryRequest = IO.pure(Response.notFound[IO]))

      // Inbound webhooks: provider-facing, no JWT (the caller is Stripe/GitHub/..., not a user).
      // Authentication is the handler's declared signature verification, run over the RAW bytes
      // before anything else. Status mapping follows provider retry semantics: 401/400 = permanent
      // (don't retry), 5xx = transient (retry), 200 = delivered — with the 4xx/2xx bodies
      // overridable per handler (`rejected`/`accepted`).
      case req @ POST -> Root / "webhooks" / hookName =>
        runtime.webhookByName(WebhookName(hookName)) match
          case None =>
            MarcelLog.line(runtime.name, s"POST /webhooks/$hookName -> 404 (unknown webhook)") *>
              NotFound(
                Json.obj(
                  "error" -> Json.fromString("UNKNOWN_WEBHOOK"),
                  "webhook" -> Json.fromString(hookName)
                )
              )
          case Some(webhook) =>
            req.body.take(MaxWebhookBodyBytes + 1L).compile.to(Array).flatMap { bytes =>
              if bytes.length > MaxWebhookBodyBytes then
                MarcelLog.line(runtime.name, s"POST /webhooks/$hookName -> 413") *>
                  IO.pure(
                    Response[IO](Status.PayloadTooLarge).withEntity(
                      Json.obj(
                        "error" -> Json.fromString("PAYLOAD_TOO_LARGE"),
                        "maxBytes" -> Json.fromInt(MaxWebhookBodyBytes)
                      )
                    )
                  )
              else
                val delivery = WebhookRequest.of(
                  bytes,
                  req.headers.headers.map(h => h.name.toString -> h.value),
                  req.uri.query.params
                )
                AppCodeFailure.contained(webhook.verify.check(delivery)) match
                  case Left(WebhookVerifyError.MissingSecret(secretName)) =>
                    missingSecretResponse(
                      runtime.name,
                      s"POST /webhooks/$hookName",
                      secretName
                    )
                  case Left(WebhookVerifyError.InvalidSignature(detail)) =>
                    // Detail goes to the app log only — the response stays generic so the
                    // endpoint can't be used as a signature oracle.
                    MarcelLog.line(
                      runtime.name,
                      s"POST /webhooks/$hookName -> 401 ($detail)"
                    ) *>
                      IO.pure(
                        Response[IO](Status.Unauthorized).withEntity(
                          Json.obj("error" -> Json.fromString("INVALID_SIGNATURE"))
                        )
                      )
                  case Right(()) =>
                    // Slack signs its `url_verification` handshake like a real event, so it is
                    // answered AFTER verification but BEFORE dedupe: a handshake carries no
                    // delivery, so it gets no clientReqId, appends nothing, and never reaches the
                    // app handler. `NotAChallenge` (every webhook without a POST handshake, and
                    // every ordinary Slack event) continues on the untouched delivery path.
                    webhookChallengeResponse(
                      runtime.name,
                      s"POST /webhooks/$hookName",
                      WebhookChallenge.answerPost(
                        AppCodeFailure.contained(webhook.challenge),
                        delivery
                      )
                    )(ordinaryRequest =
                      webhookDeliveryResponse(runtime, webhook, hookName, delivery)
                    )
            }

    }

  private def databaseRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    import dependencies.*
    HttpRoutes.of[IO] {

      case req @ POST -> Root / "__marcel" / "db" if usesPositionedSync(req) =>
        given Encoder[A] = authContextEncoder
        req.attemptAs[SyncBootstrapRequest].value.flatMap {
          case Left(error) =>
            invalidSyncRequest(req, DecodingFailure(error.getMessage, Nil), runtime.name, i18n)
          case Right(request) =>
            observedPublication(runtime).flatMap { (observedAt, state) =>
              val subject = AuthMiddleware.session(req).subject
              runningSessionWork(runtime)(authorizedProjection.open(state, subject, request))
                .flatMap { opened =>
                  commandOutcomes(
                    dependencies,
                    request,
                    opened.baseline,
                    observedAt,
                    requestMessages(req, i18n)
                  )
                    .map { outcomes =>
                      val baseline =
                        authorizedProjection.withReceiptCoverage(opened.baseline, outcomes)
                      val bootstrap =
                        if baseline.covers == opened.baseline.covers then opened.bootstrap
                        else authorizedProjection.bootstrap(baseline, subject, request)
                      withCommandOutcomes(bootstrap, outcomes)
                    }
                }
                .flatMap(result => Ok(result.asJson))
            }
        }

      case req @ GET -> Root / "__marcel" / "db" :? DbSinceParam(since) =>
        val actor = AuthMiddleware.session(req).actor
        runtime.publishedState.flatMap { published =>
          val cursor = published.cursor
          def snapshotResponse(reason: String): IO[Response[IO]] =
            // `@unbounded` entities never ship whole: their rows reach the client through WS
            // slice subscriptions (and `?since=` catch-up patches for already-covered slices).
            val visibleDb =
              readPolicy
                .viewerRows(actor, published.db, appDefs)
                .ofEntities(entity => appDefs.get(entity).forall(!_.unbounded))
            val total = visibleDb.values.foldLeft(0)(_ + _.size)
            MarcelLog.line(
              runtime.name,
              s"query db.snapshot entities=${visibleDb.size} instances=$total " +
                s"cursor=${cursor.value} reason=$reason"
            ) *> Ok(DbSyncResponse.Snapshot(visibleDb, cursor).asJson)

          def deltaResponse(patch: DbPatch): IO[Response[IO]] =
            Ok(DbSyncResponse.Delta(patch).asJson)

          since.map(EventId(_)).filter(_.value.nonEmpty) match
            case None => snapshotResponse(reason = "full")
            case Some(_) if actor.isEmpty =>
              snapshotResponse(reason = "anonymous-with-cursor")
            case Some(base) if base == cursor =>
              // Common reconnect case: nothing missed. Skip the log read entirely.
              MarcelLog.line(runtime.name, s"query db.catchup empty cursor=${cursor.value}") *>
                deltaResponse(DbPatch.empty(cursor))
            case Some(base) =>
              runtime.eventsSince(base).flatMap {
                case None => snapshotResponse(reason = "unknown-cursor")
                // String `>` is sound because event ids are UUIDv7, whose canonical text sorts
                // lexicographically in time order — an invariant to preserve if event ids ever
                // change shape (e.g. when per-app storage moves to SQLite).
                case Some(_) if base.value > cursor.value =>
                  // The client's cursor is in the log but AHEAD of the snapshot we read (a commit
                  // landed between the two reads). Nothing the client doesn't already have.
                  deltaResponse(DbPatch.empty(base))
                case Some(rawTail) =>
                  // The log can also be ahead of the snapshot read (the file append happens
                  // before the in-memory cursor update) — classify only events the snapshot
                  // already covers; the rest reaches the client through the websocket.
                  val tail = rawTail.filter(_.envelope.id.value <= cursor.value)
                  val touched = touchedEntityNames(tail)
                  if touched.contains(migrationRecordEntity) then
                    snapshotResponse(reason = "migration-in-tail")
                  else if authFactsMayHaveChanged(
                      readPolicy,
                      actor,
                      published.db,
                      touched
                    )
                  then snapshotResponse(reason = "auth-facts-maybe-changed")
                  else
                    val patch = readPolicy
                      .asInstanceOf[ReadPolicy[Any]]
                      .catchUpPatch(actor, published.state, tail, base, appDefs)
                    val ups = patch.upserts.values.foldLeft(0)(_ + _.size)
                    val dels = patch.deletes.values.foldLeft(0)(_ + _.size)
                    MarcelLog.line(
                      runtime.name,
                      s"query db.catchup since=${base.value} tail=${tail.size} " +
                        s"upserts=$ups deletes=$dels cursor=${cursor.value}"
                    ) *> deltaResponse(patch)
              }
        }

      case req @ GET -> Root / "__marcel" / "db" / entity =>
        runtime.currentDb.flatMap { db =>
          val actor = AuthMiddleware.session(req).actor
          val entityName = EntityName(entity)
          val rows = readPolicy.viewerRows(actor, db, appDefs).of(entityName)
          MarcelLog.line(runtime.name, s"query db.entity name=$entity rows=${rows.size}") *>
            Ok(rows.asJson)
        }

      case req @ GET -> Root / "__marcel" / "db" / entity / ref =>
        runtime.currentDb.flatMap { db =>
          val actor = AuthMiddleware.session(req).actor
          val key = RowKey(EntityName(entity), Ref(ref))
          readPolicy.viewerRows(actor, db, appDefs).row(key) match
            case Some(inst) =>
              MarcelLog.line(runtime.name, s"query db.entity.ref entity=$entity ref=$ref hit=1") *>
                Ok(inst.asJson)
            case None =>
              MarcelLog.line(runtime.name, s"query db.entity.ref entity=$entity ref=$ref hit=0") *>
                NotFound()
        }

    }

  private def adminDataRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    import dependencies.*
    HttpRoutes.of[IO] {
      case req @ GET -> Root / "__marcel" / "admin" / "db" / entity :? AdminAtParam(at) +&
          AdminLimitParam(limit) +& AdminRowsCursorParam(cursor) =>
        requireAdminScope(runtime, req).flatMap {
          case Left(response) => IO.pure(response)
          case Right(_) =>
            OperatorEntityRowsQuery.from(limit, cursor) match
              case Left(OperatorEntityRowsQueryError.InvalidCursor) =>
                BadRequest(ErrorResponse("INVALID_CURSOR"))
              case Right(query) =>
                runtime
                  .operatorEntityRows(
                    appDefs,
                    EntityName(entity),
                    at.map(EventId(_)).filter(_.value.nonEmpty),
                    query
                  )
                  .flatMap(_.fold(NotFound())(Ok(_)))
        }

      case req @ GET -> Root / "__marcel" / "admin" / "events" :? AdminLimitParam(limit) +&
          AdminBeforeSeqParam(before) +& AdminTxnParam(txn) +& AdminEntityParam(entity) +&
          AdminRefParam(ref) =>
        requireAdminScope(runtime, req).flatMap {
          case Left(response) => IO.pure(response)
          case Right(_) =>
            runtime
              .durableEventPage(Runtime.OperatorEventLogQuery.from(limit, before, txn, entity, ref))
              .flatMap(Ok(_))
        }

      case req @ GET -> Root / "__marcel" / "admin" / "stats" =>
        requireAdminScope(runtime, req).flatMap {
          case Left(response) => IO.pure(response)
          case Right(_) => runtime.operatorStats.flatMap(Ok(_))
        }

      case req @ GET -> Root / "__marcel" / "admin" / "effect-traces" :? AdminLimitParam(limit) =>
        requireAdminScope(runtime, req).flatMap {
          case Left(response) => IO.pure(response)
          case Right(_) =>
            runtime.operatorEffectTraces(EffectTraceTailLimit.of(limit)).flatMap(Ok(_))
        }
    }

  private def adminJobListRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    import dependencies.*
    HttpRoutes.of[IO] { case req @ GET -> Root / "__marcel" / "admin" / "jobs" =>
      if !adminJobsEnabled then NotFound()
      else
        requireAdminScope(runtime, req).flatMap {
          case Left(resp) => IO.pure(resp)
          case Right(_) =>
            runtime.currentDb.flatMap { currentDb =>
              val db = currentDb.rawDb
              val jobs = db.trackedJobs.all.sortBy(_.updatedAt)(using newestFirst)
              val effects = trackedEffects(db).sortBy(_.updatedAt)(using newestFirst)
              val effectsById = effects.map(effect => effect.id -> effect).toMap
              val crons = activeCronRows(schema, db)
              val appEvents = appEventRows(db)
              MarcelLog.line(
                runtime.name,
                s"admin.jobs.list count=${jobs.size} crons=${crons.size} appEvents=${appEvents.size}"
              ) *>
                Ok(
                  Json.obj(
                    "jobs" -> jobs
                      .map(trackedJobAdminJson(runtime, _, effectsById, currentDb))
                      .asJson,
                    "effects" -> effects.map(trackedEffectAdminJson(runtime, _, currentDb)).asJson,
                    "crons" -> crons.asJson,
                    "appEvents" -> appEvents.asJson
                  )
                )
            }
        }

    }

  private def adminEffectReconciliationRoutes[A](
      dependencies: RouteDependencies[A]
  ): HttpRoutes[IO] =
    import dependencies.*
    HttpRoutes.of[IO] {
      case req @ POST -> Root / "__marcel" / "admin" / "effects" / effectId / "reconcile" =>
        if !adminJobsEnabled then NotFound()
        else
          requireAdminScope(runtime, req).flatMap {
            case Left(resp) => IO.pure(resp)
            case Right(actor) =>
              req.as[Json].attempt.flatMap {
                case Left(_) =>
                  BadRequest(
                    ReconcileEffectErrorResponse(ReconcileEffectRequestError.InvalidJson.code)
                  )
                case Right(json) =>
                  ReconcileEffectRequest.fromJson(json) match
                    case Left(error) =>
                      BadRequest(ReconcileEffectErrorResponse(error.code))
                    case Right(body) =>
                      val selected = body.resolution
                      runtime
                        .resolveParkedEffect(
                          RefTo[TrackedEffect](effectId),
                          selected,
                          body.explanation,
                          actor
                        )
                        .flatMap {
                          case Left(refusal @ OperatorResolution.Refusal.EffectNotFound) =>
                            NotFound(ErrorResponse(refusal.code))
                          case Left(refusal) => conflict(refusal.code)
                          case Right(resolved) =>
                            val executionJob = resolved match
                              case OperatorResolution.Resolved.Refired(job) => Some(job.value)
                              case OperatorResolution.Resolved.Settled |
                                  OperatorResolution.Resolved.Reconciling =>
                                None
                            Ok(ReconcileEffectResponse(ok = true, effectId, selected, executionJob))
                        }
              }
          }

    }

  private def supervisorControlRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    import dependencies.*
    HttpRoutes.of[IO] {

      // Atomic automatic-stop handshake. Closing worker
      // admission and the JobAttempted claim condition are ordered on the runtime writer lock, so
      // the supervisor can no longer observe idle and then race a fresh durable claim.
      case req @ POST -> Root / "__marcel" / "admin" / "jobs" / "drain-for-stop" =>
        requireAdminScope(runtime, req).flatMap {
          case Left(resp) => IO.pure(resp)
          case Right(_) =>
            req.as[DrainForStopRequest].attempt.flatMap {
              case Left(_) =>
                BadRequest(ErrorResponse("INVALID_DRAIN_REQUEST"))
              case Right(request) =>
                val parsed = for
                  waitMs = request.waitMs
                  holdMs = request.holdMs
                  horizonMs = request.imminentHorizonMs
                  _ <- Either.cond(waitMs >= 0L && waitMs <= 10_000L, (), "invalid waitMs")
                  _ <- Either.cond(
                    holdMs >= 1_000L && holdMs <= 300_000L,
                    (),
                    "invalid holdMs"
                  )
                  _ <- Either.cond(
                    horizonMs >= 0L && horizonMs <= 86_400_000L,
                    (),
                    "invalid imminentHorizonMs"
                  )
                yield (waitMs, holdMs, horizonMs)

                parsed match
                  case Left(message) =>
                    BadRequest(ErrorDetailResponse("INVALID_DRAIN_REQUEST", message))
                  case Right((waitMs, holdMs, horizonMs)) =>
                    runtime
                      .drainJobsForStop(
                        waitMs.millis,
                        holdMs.millis,
                        horizonMs.millis
                      )
                      .flatMap {
                        case marcel.jobs.JobScheduling.DrainForStopResult.Ready(next, until) =>
                          Ok(DrainReadyResponse("ready", next, until))
                        case marcel.jobs.JobScheduling.DrainForStopResult.Busy(active) =>
                          Ok(DrainBusyResponse("busy", active))
                        case marcel.jobs.JobScheduling.DrainForStopResult.Imminent(at) =>
                          Ok(DrainImminentResponse("imminent", at))
                        case marcel.jobs.JobScheduling.DrainForStopResult.Quiesced =>
                          Ok(DrainQuiescedResponse("quiesced"))
                      }
            }
        }

      // Not behind adminJobsEnabled: the supervisor needs it for every reload.
      case req @ POST -> Root / "__marcel" / "admin" / "quiesce" =>
        requireAdminScope(runtime, req).flatMap {
          case Left(resp) => IO.pure(resp)
          case Right(_) =>
            MarcelLog.line(
              runtime.name,
              "admin.quiesce — pausing writes + releasing S3 lease for a reload handoff"
            ) *> runtime.quiesce *> Ok(Json.obj("quiesced" -> Json.fromBoolean(true)))
        }

      // Gated like /quiesce. It may wait out the dead replacement's lease TTL.
      case req @ POST -> Root / "__marcel" / "admin" / "unquiesce" =>
        requireAdminScope(runtime, req).flatMap {
          case Left(resp) => IO.pure(resp)
          case Right(_) =>
            MarcelLog.line(
              runtime.name,
              "admin.unquiesce — re-acquiring S3 lease + resuming writes after a failed reload"
            ) *> runtime.unquiesce.flatMap {
              case true => Ok(Json.obj("quiesced" -> Json.fromBoolean(false)))
              case false =>
                ServiceUnavailable(
                  Json.obj(
                    "quiesced" -> Json.fromBoolean(true),
                    "error" -> Json.fromString(
                      "could not re-acquire the S3 lease — still quiesced (reads only)"
                    )
                  )
                )
            }
        }

      // Not behind adminJobsEnabled: the supervisor polls it for failures.
      case req @ GET -> Root / "__marcel" / "admin" / "incidents" :? IncidentsSinceParam(since) =>
        requireAdminScope(runtime, req).flatMap {
          case Left(resp) => IO.pure(resp)
          case Right(_) =>
            val (cursor, list) = runtime.incidents.since(since.getOrElse(0L))
            MarcelLog.line(
              runtime.name,
              s"admin.incidents since=${since.getOrElse(0L)} count=${list.size} cursor=$cursor"
            ) *>
              Ok(
                Json.obj(
                  "bootId" -> Json.fromString(runtime.incidents.bootId),
                  "cursor" -> Json.fromLong(cursor),
                  "incidents" -> list.asJson
                )
              )
        }

    }

  private def clientErrorRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    import dependencies.*
    HttpRoutes.of[IO] {

      // Client-side error boundary sink. A PLAIN
      // observability route, deliberately NEVER a command: nothing here may touch the event log
      // (principles #1/#3). Public (a crash can hit before login); flood-safe because the ring is
      // bounded + deduped and every field is truncated on record. Always 204 — the reporter is
      // fire-and-forget and must never trigger client retry loops.
      case req @ POST -> Root / "__marcel" / "client-error" =>
        req.as[ClientErrorReport].attempt.flatMap {
          case Left(_) => NoContent()
          case Right(report) =>
            val message = Option(report.message).filter(_.nonEmpty)
            val stack = report.stack.filter(_.nonEmpty)
            val url = report.url.filter(_.nonEmpty).getOrElse("client")
            message match
              case None => NoContent()
              case Some(msg) =>
                MarcelLog.line(runtime.name, s"client-error url=$url message=${msg.take(200)}") *>
                  IO(
                    runtime.incidents
                      .record(kind = "client", name = url, message = msg, detail = stack)
                  ) *> NoContent()
        }

    }

  private def adminJobActionRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    import dependencies.*
    HttpRoutes.of[IO] {
      case req @ POST -> Root / "__marcel" / "admin" / "jobs" / jobId / "cancel" =>
        if !adminJobsEnabled then NotFound()
        else
          requireAdminScope(runtime, req).flatMap {
            case Left(resp) => IO.pure(resp)
            case Right(actor) =>
              WallClock.now.flatMap { now =>
                cancelAdminJob(runtime, jobId, actor, now).flatMap {
                  case AdminJobCancellation.Cancelled =>
                    Ok(AdminJobActionResponse(ok = true, jobId = jobId).asJson)
                  case AdminJobCancellation.NotFound =>
                    NotFound(Json.obj("error" -> Json.fromString("JOB_NOT_FOUND")))
                  case AdminJobCancellation.AttemptInProgress =>
                    conflict("JOB_ATTEMPT_IN_PROGRESS")
                  case AdminJobCancellation.AlreadyTerminal => conflict("JOB_ALREADY_TERMINAL")
                  case AdminJobCancellation.EffectJobProtected =>
                    conflict("EFFECT_EXECUTION_USE_EFFECT_RECONCILIATION")
                }
              }
          }

    }

  private def commitWebSocketRoutes[A](dependencies: RouteDependencies[A]): HttpRoutes[IO] =
    import dependencies.*
    HttpRoutes.of[IO] {

      case req @ POST -> Root / "__marcel" / "admin" / "jobs" / jobId / "retry" =>
        if !adminJobsEnabled then NotFound()
        else
          requireAdminScope(runtime, req).flatMap {
            case Left(resp) => IO.pure(resp)
            case Right(_) =>
              retryAdminJob(runtime, jobId).flatMap {
                case AdminJobRetry.Retried(retriedJobId) =>
                  Ok(
                    AdminJobActionResponse(
                      ok = true,
                      jobId = jobId,
                      retriedJobId = Some(retriedJobId)
                    ).asJson
                  )
                case AdminJobRetry.NotFound =>
                  NotFound(Json.obj("error" -> Json.fromString("JOB_NOT_FOUND")))
                case AdminJobRetry.NotRetryable => conflict("JOB_NOT_RETRYABLE")
                case AdminJobRetry.HandlerUnregistered => conflict("JOB_HANDLER_UNREGISTERED")
                case AdminJobRetry.EffectJobProtected =>
                  conflict("EFFECT_EXECUTION_USE_EFFECT_RECONCILIATION")
              }
          }

      case req @ GET -> Root / "__marcel" / "ws" / "commits" =>
        // Auth via the `marcel-jwt` httpOnly cookie: the WS upgrade is an HTTP GET, so the browser
        // attaches the cookie automatically (no `?token=` in the URL). AuthMiddleware resolves the
        // actor from it; anonymous subscribers are still valid — ReadPolicy decides which rows, if
        // any, actor=None may see.
        //
        // Inbound frames are slice subscriptions for `@unbounded` entities
        // (`{"subscribe": <CoveringKey>}`). They're answered IN the outbound stream — a hydration
        // frame computed against the stream's current state — so patches and hydrations are
        // totally ordered within the connection and no client-side cursor buffering is needed.
        // The read policy re-checks admission on every commit.
        val subject = AuthMiddleware.session(req).subject
        // The server Ping doubles as the presence liveness probe. Cadence is derived from the app's
        // presenceTimeout (timeout/3, so a stale connection misses ≥1 Pong before it trips) but
        // capped at 25s so the idle-keepalive guarantee still holds for long timeouts, and floored
        // at 1s. The browser auto-Pongs at the protocol level (below throttled JS), so Pong silence
        // is the correct abrupt-death signal; the watchdog threshold is presenceTimeout itself.
        val pingEvery: FiniteDuration = (presenceTimeout / 3).min(25.seconds).max(1.second)
        MarcelLog.line(runtime.name, "ws.commits subscribe") *> {
          for
            // Bounded with drop-oldest so a flooding client caps its own per-connection memory
            // instead of allocating without bound. 256 is far beyond any real page; a dropped
            // legitimate subscription self-heals on the next reconnect (covers re-announce).
            subs <- Queue.circularBuffer[IO, CoveringKey](256)
            syncRequests <- Queue.bounded[IO, SyncSessionRequest](256)
            outCtl <- Queue.circularBuffer[IO, WebSocketFrame](16)
            // The subject this connection is bound to (+ a `closed` latch). Drives bind-at-most-once,
            // the unbind on close, and the announce×finalizer race guard.
            boundRef <- CatsRef.of[IO, ConnPresence](ConnPresence(None, false))
            // Per-connection fallback lock (used only when this route runs WITHOUT a presence channel —
            // tests / non-`run` entrypoints — where there are no cross-connection deltas to order).
            bindLock <- Semaphore[IO](1)
            // The lock every presence mutator (announce, presence-leave, onClose) of THIS connection
            // takes. When a presence channel exists it's the APP-WIDE lock, so transitions across ALL
            // connections are serialized with their delta enqueue as one unit (no cross-connection
            // delta reordering, no leaked count from an interleaved bind/unbind, and the `closed` latch
            // stays consistent between the receive and send fibers). Falls back to the per-connection
            // lock otherwise.
            presenceLock = presence.map(_.mutationLock).getOrElse(bindLock)
            now0 <- IO.monotonic
            lastPongRef <- CatsRef.of[IO, FiniteDuration](now0)
            // Tripped by the watchdog on Pong-silence; ends the send stream → onFinalize unbinds once.
            interrupt <- IO.deferred[Unit]
            keepAlive = Stream.awakeEvery[IO](pingEvery).as(WebSocketFrame.Ping())
            // Enqueue the transition onto the app-wide presence channel: `publish` offers to an
            // unbounded intake queue (never blocks this WS handler), and a single drainer fiber
            // forwards to each subscriber's own circular buffer IN ORDER. That keeps callers decoupled
            // from a wedged consumer (the drainer's fan-out never blocks — see PresenceChannel) and
            // preserves a subject's `true`/`false` order (a detached-fiber `.start` publish could
            // REORDER them, stranding it online).
            publishDelta = (subjectId: String, connected: Boolean) =>
              presence.fold(IO.unit)(_.publish(PresenceDelta(subjectId, connected)))
            // Presence watchdog: on Pong-silence past presenceTimeout (only once the connection has
            // announced) it trips the interrupt. Graceful close doesn't need it — the send stream
            // ends on its own and onFinalize still fires. Runs as a background stream via
            // `concurrently`, canceled when the send stream halts.
            watchdog = Stream
              .awakeEvery[IO](pingEvery)
              .evalMap { _ =>
                for
                  now <- IO.monotonic
                  last <- lastPongRef.get
                  bound <- boundRef.get.map(_.bound)
                  _ <- IO.whenA(bound.isDefined && (now - last) > presenceTimeout)(
                    interrupt.complete(()).void
                  )
                yield ()
              }
              .drain
            // Runs on ANY termination of the send stream — graceful close OR watchdog interrupt —
            // exactly once. Atomically latches `closed` and takes the bound subject, so a concurrent
            // announce either already ran (its subject is captured and unbound here) or sees `closed`
            // and no-ops. uncancelable so the captured unbind always completes.
            onClose = presenceLock.permit.use { _ =>
              boundRef.modify(st => (ConnPresence(None, closed = true), st.bound)).flatMap {
                case Some(b) =>
                  IO.uncancelable { _ =>
                    WallClock.now
                      .flatMap(now => IO(PresenceRegistry.unbind(b.subject, now, b.generation)))
                      .flatMap(was1to0 => IO.whenA(was1to0)(publishDelta(b.subject, false)))
                  } *> MarcelLog.line(runtime.name, "ws.commits presence unbound")
                case None => IO.unit
              }
            }
            isPositionedSync = usesPositionedSync(req)
            authorized =
              if isPositionedSync then
                positionedFrames(dependencies, subject, requestMessages(req, i18n), syncRequests)
              else authorizedFrames(runtime, readPolicy, appDefs, subject, subs, presence)
            frames =
              authorized
                .merge(keepAlive)
                .merge(Stream.fromQueueUnterminated(outCtl))
                .interruptWhen(interrupt.get.attempt)
                .interruptWhen(shouldScreensReconnect)
                .concurrently(watchdog)
                .onFinalize(onClose)
            receive =
              if isPositionedSync then
                positionedWebSocketReceive(
                  dependencies,
                  syncRequests,
                  outCtl,
                  boundRef,
                  presenceLock,
                  lastPongRef,
                  publishDelta
                )
              else
                commitWebSocketReceive(
                  runtime,
                  subs,
                  outCtl,
                  boundRef,
                  presenceLock,
                  lastPongRef,
                  publishDelta
                )
            resp <- HttpRequestLogging.webSocketResponse(req, ws.withFilterPingPongs(false))(
              _.build(send = frames, receive = receive)
            )
          yield resp
        }
    }

  private def commitWebSocketReceive(
      runtime: Runtime[IO, ?, ?, ?],
      subscriptions: Queue[IO, CoveringKey],
      outboundControl: Queue[IO, WebSocketFrame],
      boundSubject: CatsRef[IO, ConnPresence],
      presenceLock: Semaphore[IO],
      lastPong: CatsRef[IO, FiniteDuration],
      publishDelta: (String, Boolean) => IO[Unit]
  ): fs2.Pipe[IO, WebSocketFrame, Unit] =
    _.evalMap {
      // withFilterPingPongs(false) surfaces the browser's auto-Pongs here; each one proves the
      // socket is still alive and resets the watchdog clock.
      case WebSocketFrame.Pong(_) => IO.monotonic.flatMap(lastPong.set)
      case WebSocketFrame.Text(text, _) =>
        handleCommitTextFrame(
          runtime,
          text,
          subscriptions,
          outboundControl,
          boundSubject,
          presenceLock,
          publishDelta
        )
      case _ => IO.unit
    }

  private def handleCommitTextFrame(
      runtime: Runtime[IO, ?, ?, ?],
      text: String,
      subscriptions: Queue[IO, CoveringKey],
      outboundControl: Queue[IO, WebSocketFrame],
      boundSubject: CatsRef[IO, ConnPresence],
      presenceLock: Semaphore[IO],
      publishDelta: (String, Boolean) => IO[Unit]
  ): IO[Unit] =
    RequestJson.decode[ClientWebSocketFrame](text) match
      case Right(ClientWebSocketFrame.Ping) =>
        outboundControl.offer(
          WebSocketFrame.Text(ServerWebSocketFrame.Pong.asJson.noSpaces)
        )
      case Right(ClientWebSocketFrame.Subscribe(key)) => subscriptions.offer(key)
      case Right(ClientWebSocketFrame.PresenceAnnounce(secret)) =>
        announcePresence(
          runtime,
          secret,
          outboundControl,
          boundSubject,
          presenceLock,
          publishDelta
        )
      case Right(ClientWebSocketFrame.PresenceLeave) =>
        leavePresence(runtime, boundSubject, presenceLock, publishDelta)
      case Left(_) =>
        MarcelLog.line(runtime.name, s"ws.commits ignoring unrecognized inbound frame: $text")

  private def announcePresence(
      runtime: Runtime[IO, ?, ?, ?],
      secret: String,
      outboundControl: Queue[IO, WebSocketFrame],
      boundSubject: CatsRef[IO, ConnPresence],
      presenceLock: Semaphore[IO],
      publishDelta: (String, Boolean) => IO[Unit],
      rejectedFrame: WebSocketFrame =
        WebSocketFrame.Text(ServerWebSocketFrame.PresenceRejected.asJson.noSpaces)
  ): IO[Unit] =
    WallClock.now.flatMap { now =>
      IO(PresenceRegistry.claim(secret, now)).flatMap {
        case Some(subject) =>
          // Registry binding and its delta must share the leave/close lock.
          presenceLock.permit.use { _ =>
            boundSubject.get.flatMap { connectionPresence =>
              if connectionPresence.closed || connectionPresence.bound.exists(
                  _.subject == subject
                )
              then IO.unit
              else
                val unbindPrevious = connectionPresence.bound match
                  case Some(previous) =>
                    IO(
                      PresenceRegistry.unbind(
                        previous.subject,
                        now,
                        previous.generation
                      )
                    ).flatMap(wasOneToZero =>
                      IO.whenA(wasOneToZero)(publishDelta(previous.subject, false))
                    )
                  case None => IO.unit
                IO.uncancelable { _ =>
                  unbindPrevious *>
                    IO(PresenceRegistry.bind(subject)).flatMap { binding =>
                      IO.whenA(binding.was0to1)(publishDelta(subject, true)) *>
                        boundSubject.update(
                          _.copy(bound = Some(BoundSubject(subject, binding.generation)))
                        )
                    }
                } *> MarcelLog.line(runtime.name, "ws.commits presence bound")
            }
          }
        case None =>
          outboundControl.offer(
            rejectedFrame
          ) *> MarcelLog.line(runtime.name, "ws.commits presence-rejected")
      }
    }

  private def leavePresence(
      runtime: Runtime[IO, ?, ?, ?],
      boundSubject: CatsRef[IO, ConnPresence],
      presenceLock: Semaphore[IO],
      publishDelta: (String, Boolean) => IO[Unit]
  ): IO[Unit] =
    WallClock.now.flatMap { now =>
      // Clears `bound` but not `closed`: the socket stays open and a later announce may rebind.
      presenceLock.permit.use { _ =>
        boundSubject.get.flatMap(_.bound match
          case Some(subject) =>
            IO.uncancelable { _ =>
              IO(
                PresenceRegistry.unbind(
                  subject.subject,
                  now,
                  subject.generation
                )
              ).flatMap(wasOneToZero =>
                IO.whenA(wasOneToZero)(publishDelta(subject.subject, false))
              ) *> boundSubject.update(_.copy(bound = None))
            } *> MarcelLog.line(runtime.name, "ws.commits presence left")
          case None => IO.unit)
      }
    }

  private def invalidSyncRequest(
      req: Request[IO],
      error: JsonError,
      appName: Option[String],
      i18n: I18nCatalogs
  ): IO[Response[IO]] =
    val refusal =
      OperationError.Form(FrameworkErrors.InvalidSyncRequest, FrameworkCopy.invalidSyncRequest)
    MarcelLog.line(
      appName,
      s"${req.method} ${req.uri.path} -> 400 (invalid sync request: ${error.getMessage})"
    ) *> BadRequest(OperationRejectedBody.of(List(refusal), requestMessages(req, i18n)))

  private enum SyncProtocol:
    case Legacy, Positioned

  private val SyncProtocolKey = Key.newKey[SyncIO, SyncProtocol].unsafeRunSync()

  private def usesPositionedSync(req: Request[IO]): Boolean =
    req.attributes.lookup(SyncProtocolKey).contains(SyncProtocol.Positioned)

  private def syncProtocol(req: Request[IO]): Either[JsonError, SyncProtocol] =
    req.params.get("sync") match
      case None => Right(SyncProtocol.Legacy)
      case Some("2") => Right(SyncProtocol.Positioned)
      case Some(_) => Left(DecodingFailure("unsupported sync parameter; expected 2", Nil))

  private def syncCommandOutcomeResponse[A](
      dependencies: RouteDependencies[A],
      req: Request[IO],
      request: SyncCoverRequest,
      clientReqId: String,
      attempted: Either[Throwable, Commit]
  ): IO[Response[IO]] =
    import dependencies.*
    given Encoder[A] = authContextEncoder
    attempted match
      case Right(commit) =>
        val awaited = awaitedEffectsOf(commit)
        val causal = awaited match
          case Nil => IO.pure((commit, List.empty[AwaitedEffectReceipt]))
          case awaited =>
            awaitTrackedEffects(runtime, commit, awaited, requestMessages(req, i18n))
        for
          (causalCommit, effectReceipts) <- causal
          current <- runtime.publishedState
          response = authorizedProjection.command(
            current,
            AuthMiddleware.session(req).subject,
            causalCommit,
            ClientReqId(clientReqId),
            effectReceipts,
            request.covers
          )
          result <- Ok(response.asJson)
        yield result
      case Left(_) =>
        commandOutcomeResponse(
          runtime,
          requestMessages(req, i18n),
          readPolicy,
          appDefs,
          AuthMiddleware.session(req).actor,
          clientReqId,
          attempted
        )

  private type SyncSessionRequest =
    SyncClientFrame.Bootstrap | SyncClientFrame.Rebase | SyncClientFrame.Subscribe |
      SyncClientFrame.Watch | SyncClientFrame.Unwatch

  private type SyncInbound =
    PublishedCommit | SyncClientFrame.Rebase | SyncClientFrame.Subscribe | SyncClientFrame.Watch |
      SyncClientFrame.Unwatch | PresenceDelta

  // History reads block; keep session work off the compute pool.
  private def runningSessionWork[T <: RanSessionWork](
      runtime: Runtime[IO, ?, ?, ?]
  )(work: => T): IO[T] =
    blockingAppCode(work)
      .flatTap(_.incidents.traverse_ {
        case LiveQueryError(name, cause) => runtime.recordQueryThrow(name, cause)
        case HistoryReadError(key, failure) => runtime.recordHistoryFailure(key, failure)
      })

  private def observedPublication(
      runtime: Runtime[IO, ?, ?, ?]
  ): IO[(Instant, PublishedState)] =
    runtime.currentTransactionTime.flatMap(observedAt =>
      runtime.publishedState.map(observedAt -> _)
    )

  private def commandOutcomes[A](
      dependencies: RouteDependencies[A],
      request: SyncBootstrapRequest,
      baseline: AuthorizedBaseline[A],
      observedAt: Instant,
      messages: Messages
  ): IO[List[RecoveredCommand]] =
    CommandReceipts.recover(
      request.pendingCommandIds,
      baseline,
      observedAt,
      messages,
      dependencies.runtime,
      dependencies.authorizedProjection
    )

  private def withCommandOutcomes[A](
      bootstrap: SyncBootstrap[A],
      outcomes: List[RecoveredCommand]
  ): SyncBootstrap[A] = bootstrap match
    case SyncBootstrap.FullSnapshot(snapshot) =>
      SyncBootstrap.FullSnapshot(snapshot.copy(commandOutcomes = outcomes))
    case reuse: SyncBootstrap.ReuseCache[A] => reuse.copy(commandOutcomes = outcomes)

  private def recoverSyncFrames[A](
      dependencies: RouteDependencies[A],
      subject: Option[RefTo[User]],
      request: SyncBootstrapRequest,
      observedAt: Instant,
      messages: Messages,
      step: AuthorizedSessionStep[A]
  ): IO[AuthorizedSessionStep[A]] =
    val projection = dependencies.authorizedProjection
    commandOutcomes(dependencies, request, step.state, observedAt, messages).map { outcomes =>
      val baseline = projection.withReceiptCoverage(step.state, outcomes)
      val hasNewCoverage = baseline.covers != step.state.covers
      val frames = step.frames.map {
        case SyncServerFrame.Bootstrap(value) =>
          val bootstrap =
            if hasNewCoverage then projection.bootstrap(baseline, subject, request) else value
          SyncServerFrame.Bootstrap(withCommandOutcomes(bootstrap, outcomes))
        case SyncServerFrame.Rebase(generation, snapshot) =>
          val covered = if hasNewCoverage then projection.snapshot(baseline) else snapshot
          SyncServerFrame.Rebase(generation, covered.copy(commandOutcomes = outcomes))
        case frame => frame
      }
      step.copy(state = baseline, frames = frames)
    }

  private def positionedFrames[A](
      dependencies: RouteDependencies[A],
      subject: Option[RefTo[User]],
      messages: Messages,
      requests: Queue[IO, SyncSessionRequest]
  ): Stream[IO, WebSocketFrame] =
    import dependencies.*
    given Encoder[A] = authContextEncoder
    val projection = authorizedProjection
    val presenceSubscription = presence match
      case Some(channel) => Stream.resource(channel.subscribe).map(_.covaryOutput[SyncInbound])
      case None => Stream.emit(Stream.empty.covaryAll[IO, SyncInbound])
    presenceSubscription.flatMap { presenceEvents =>
      Stream
        .repeatEval(requests.take)
        .collectFirst { case SyncClientFrame.Bootstrap(request) =>
          request
        }
        .flatMap { bootstrap =>
          Stream.resource(runtime.subscribePublished(256)).flatMap { publications =>
            Stream
              .eval(
                observedPublication(runtime).flatMap { (observedAt, published) =>
                  runningSessionWork(runtime)(
                    projection.openSession(
                      published,
                      subject,
                      bootstrap,
                      presence.map(_ => PresenceRegistry.online)
                    )
                  ).flatMap(
                    recoverSyncFrames(dependencies, subject, bootstrap, observedAt, messages, _)
                  )
                }
              )
              .flatMap { opened =>
                val incoming = publications
                  .covaryOutput[SyncInbound]
                  .merge(
                    Stream.fromQueueUnterminated(requests).collect[SyncInbound] {
                      case request @ SyncClientFrame.Rebase(_, _) => request
                      case request @ SyncClientFrame.Subscribe(_, _) => request
                      case request @ SyncClientFrame.Watch(_) => request
                      case request @ SyncClientFrame.Unwatch(_) => request
                    }
                  )
                  .merge(presenceEvents)
                val ongoing = incoming
                  .evalMapAccumulate(opened.state) { (state, event) =>
                    def run(input: AuthorizedSessionInput): IO[AuthorizedSessionStep[A]] =
                      runningSessionWork(runtime)(
                        projection.sessionStep(
                          state,
                          subject,
                          input,
                          presence.map(_ => PresenceRegistry.online)
                        )
                      )
                    val delivered = event match
                      case publication: PublishedCommit =>
                        run(AuthorizedSessionInput.Publication(publication))
                      case SyncClientFrame.Rebase(generation, request) =>
                        observedPublication(runtime).flatMap { (observedAt, current) =>
                          run(
                            AuthorizedSessionInput
                              .Rebase(generation, current, request.covers, request.watchedKeys)
                          )
                            .flatMap(
                              recoverSyncFrames(
                                dependencies,
                                subject,
                                request,
                                observedAt,
                                messages,
                                _
                              )
                            )
                        }
                      case SyncClientFrame.Subscribe(generation, key) =>
                        run(AuthorizedSessionInput.Subscribe(generation, key))
                      case SyncClientFrame.Watch(key) => run(AuthorizedSessionInput.Watch(key))
                      case SyncClientFrame.Unwatch(key) => run(AuthorizedSessionInput.Unwatch(key))
                      case delta: PresenceDelta =>
                        run(AuthorizedSessionInput.Presence(delta.subjectId, delta.connected))
                    delivered.map(step => (step.state, step))
                  }
                  .map((_, step) => step)
                (Stream.emit(opened) ++ ongoing)
                  .flatMap(step => Stream.emits(step.frames))
                  .map(frame => WebSocketFrame.Text(frame.asJson.noSpaces))
              }
          }
        }
    }

  private def positionedWebSocketReceive[A](
      dependencies: RouteDependencies[A],
      requests: Queue[IO, SyncSessionRequest],
      outbound: Queue[IO, WebSocketFrame],
      bound: CatsRef[IO, ConnPresence],
      presenceLock: Semaphore[IO],
      lastPong: CatsRef[IO, FiniteDuration],
      publishDelta: (String, Boolean) => IO[Unit]
  ): fs2.Pipe[IO, WebSocketFrame, Unit] =
    import dependencies.*
    given Encoder[A] = authContextEncoder
    _.evalMap {
      case WebSocketFrame.Pong(_) => IO.monotonic.flatMap(lastPong.set)
      case WebSocketFrame.Text(text, _) =>
        RequestJson.decode[SyncClientFrame](text) match
          case Right(SyncClientFrame.Ping) =>
            outbound.offer(
              WebSocketFrame.Text((SyncServerFrame.Pong: SyncServerFrame[A]).asJson.noSpaces)
            )
          case Right(SyncClientFrame.PresenceAnnounce(secret)) =>
            announcePresence(
              runtime,
              secret,
              outbound,
              bound,
              presenceLock,
              publishDelta,
              WebSocketFrame.Text(
                (SyncServerFrame.PresenceRejected: SyncServerFrame[A]).asJson.noSpaces
              )
            )
          case Right(SyncClientFrame.PresenceLeave) =>
            leavePresence(runtime, bound, presenceLock, publishDelta)
          case Right(request @ SyncClientFrame.Bootstrap(_)) => requests.offer(request)
          case Right(request @ SyncClientFrame.Rebase(_, _)) => requests.offer(request)
          case Right(request @ SyncClientFrame.Subscribe(_, _)) => requests.offer(request)
          case Right(request @ SyncClientFrame.Watch(_)) => requests.offer(request)
          case Right(request @ SyncClientFrame.Unwatch(_)) => requests.offer(request)
          case Left(error) =>
            MarcelLog.line(runtime.name, s"ws.sync invalid frame: ${error.getMessage}")
      case _ => IO.unit
    }

  private def commandResponse(
      appName: Option[String],
      readPolicy: ReadPolicy[?],
      appDefs: Map[EntityName, EntityDef[?]],
      actor: Option[RefTo[User]],
      clientReqId: String,
      result: Either[Throwable, Commit],
      effects: Option[Json]
  ): IO[Response[IO]] =
    result match
      case Right(commit) =>
        val txn = commit.events.headOption.map(_.envelope.txn.value).getOrElse("")
        val patch = readPolicy.patchForCommit(actor, commit, appDefs)
        val base = List(
          "txn" -> Json.fromString(txn),
          "clientReqId" -> Json.fromString(clientReqId),
          "patch" -> patch.asJson
        )
        Ok(Json.obj(base ++ effects.map("effects" -> _).toList*))
      case Left(err: UnknownCommandError) =>
        NotFound(err.asJson)
      case Left(err: WriterError) =>
        UnprocessableContent(err.asJson)
      case Left(err: MarcelError) =>
        InternalServerError(err.asJson)
      case Left(err) =>
        // Same posture as the query path: diagnostics to the log, a fixed public error on the wire.
        MarcelLog.line(appName, s"command failed -> 500 (${ClientFacingErrors.describe(err)})") *>
          InternalServerError(ClientFacingErrors.internalError.asJson)

  /** Hard cap on inbound webhook bodies. Providers deliver small JSON payloads (Stripe events are a
    * few KB); 1 MB is generous headroom while keeping a rogue caller from buffering unbounded bytes
    * into the process.
    */
  private val MaxWebhookBodyBytes: Int = 1024 * 1024

  // Caller-minted webhook IDs would poison verified delivery dedupe.
  private val WebhookClientReqIdPrefix: String = "webhook:"

  private def webhookResponse(result: WebhookResult): IO[Response[IO]] =
    val status = Status.fromInt(result.status).getOrElse(Status.InternalServerError)
    IO.pure(Response[IO](status).withEntity(result.body))

  /** A declared secret the webhook surface needs is not bound — misconfiguration, not an attack, so
    * it is a 500: the provider (or the dashboard's "verify" button) keeps retrying and succeeds
    * once the admin binds it. Shared by the signature gate and the registration-challenge gate,
    * which fail the same way for the same reason.
    */
  private def missingSecretResponse(
      appName: Option[String],
      route: String,
      secretName: String
  ): IO[Response[IO]] =
    MarcelLog.line(appName, s"$route -> 500 (secret $secretName not bound)") *>
      IO.pure(
        Response[IO](Status.InternalServerError).withEntity(
          Json.obj("error" -> Json.fromString(FrameworkErrors.MissingSecret))
        )
      )

  /** The verified-delivery path of `POST /webhooks/<name>`: derive the redelivery dedupe key, run
    * the handler on the command write path, and shape the provider-facing response (2xx delivered,
    * 4xx permanent, 5xx transient). Lifted out of the route so the route body stays a parse ->
    * verify -> call sequence.
    */
  private def webhookDeliveryResponse(
      runtime: Runtime[IO, ?, ?, ?],
      webhook: WebhookHandler[?, ?],
      hookName: String,
      delivery: WebhookRequest
  ): IO[Response[IO]] =
    val clientReqId = AppCodeFailure.contained(webhook.dedupeKey(delivery)) match
      case Some(key) => ClientReqId(s"$WebhookClientReqIdPrefix$hookName:$key")
      case None => ClientReqId.fresh()
    MarcelLog.line(
      runtime.name,
      s"POST /webhooks/$hookName clientReqId=${clientReqId.value}"
    ) *>
      runtime
        .invokeWebhook(WebhookName(hookName), delivery, clientReqId)
        .attempt
        .flatMap {
          case Right(_) => webhookResponse(AppCodeFailure.contained(webhook.accepted))
          // Framework integrity rejection, NOT a handler outcome: the same dedupe
          // key arrived with a DIFFERENT body, so nothing ran and nothing was
          // committed. Fixed 409, outside the reach of the handler's `rejected`
          // override — an always-200 override must not tell the provider a
          // conflicting delivery was accepted.
          case Left(CommandRejectedError(errors))
              if errors
                .exists {
                  case OperationError.Defect(DefectCode.ClientReqIdConflict, _) => true
                  case _ => false
                } =>
            MarcelLog.line(
              runtime.name,
              s"POST /webhooks/$hookName -> 409 (clientReqId conflict)"
            ) *>
              IO.pure(
                Response[IO](Status.Conflict).withEntity(
                  Json.obj(
                    "error" -> Json.fromString(FrameworkErrors.ClientReqIdConflict),
                    "message" -> Json.fromString(
                      "a delivery with this event id was already received " +
                        "with a different body"
                    )
                  )
                )
              )
          case Left(CommandRejectedError(errors)) =>
            webhookResponse(AppCodeFailure.contained(webhook.rejected(errors)))
          case Left(WriteRefusal(response)) => IO.pure(response)
          case Left(thr) =>
            // Transient failure (handler threw / storage error): nothing was
            // persisted, 5xx makes the provider redeliver and re-run the handler.
            MarcelLog.line(
              runtime.name,
              s"POST /webhooks/$hookName -> 500 " +
                s"(${thr.getClass.getSimpleName}: ${thr.getMessage})"
            ) *>
              IO.pure(
                Response[IO](Status.InternalServerError).withEntity(
                  Json.obj("error" -> Json.fromString("WEBHOOK_HANDLER_FAILED"))
                )
              )
        }

  /** Path-segment extractor for the registration-handshake GET. Matches only when a registered
    * webhook declares a challenge that answers a GET, so the route is claimed exclusively by
    * handshake-capable webhooks; the route body then answers a non-handshake GET with the same
    * `Response.notFound` an unmatched route would have produced.
    */
  private final class WebhookGetHandshake(runtime: Runtime[IO, ?, ?, ?]):
    def unapply(hookName: String): Option[(String, WebhookChallenge)] =
      runtime
        .webhookByName(WebhookName(hookName))
        .map(webhook => AppCodeFailure.contained(webhook.challenge))
        .filter(WebhookChallenge.canAnswerGet)
        .map(challenge => (hookName, challenge))

  /** Maps a registration-handshake verdict to its response.
    *
    * `NotAChallenge` runs `ordinaryRequest` — the route continues exactly as it would without any
    * challenge declared. The rejection detail goes to the app log only: the body stays generic so
    * the endpoint can't be used as a verify-token oracle, the same rule signature verification
    * follows. The provider expects the challenge value echoed as `text/plain`.
    */
  private def webhookChallengeResponse(
      appName: Option[String],
      route: String,
      outcome: WebhookChallengeOutcome
  )(ordinaryRequest: => IO[Response[IO]]): IO[Response[IO]] =
    outcome match
      case WebhookChallengeOutcome.NotAChallenge => ordinaryRequest
      case WebhookChallengeOutcome.Answer(body) =>
        MarcelLog.line(appName, s"$route -> 200 (registration challenge answered)") *>
          IO.pure(
            Response[IO](Status.Ok).withEntity(body)(using EntityEncoder.stringEncoder[IO])
          )
      case WebhookChallengeOutcome.Rejected(detail) =>
        // Authorization verdict: the presented credential is wrong.
        MarcelLog.line(appName, s"$route -> 403 ($detail)") *>
          IO.pure(
            Response[IO](Status.Forbidden).withEntity(
              Json.obj("error" -> Json.fromString("CHALLENGE_REJECTED"))
            )
          )
      case WebhookChallengeOutcome.Malformed(detail) =>
        // The caller already authenticated (Slack signs its handshake) and then sent a payload we
        // cannot echo — a bad request, not a refused credential.
        MarcelLog.line(appName, s"$route -> 400 ($detail)") *>
          IO.pure(
            Response[IO](Status.BadRequest).withEntity(
              Json.obj("error" -> Json.fromString("CHALLENGE_MALFORMED"))
            )
          )
      case WebhookChallengeOutcome.MissingSecret(secretName) =>
        missingSecretResponse(appName, route, secretName)

  private def commandOutcomeResponse(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      readPolicy: ReadPolicy[?],
      appDefs: Map[EntityName, EntityDef[?]],
      actor: Option[RefTo[User]],
      clientReqId: String,
      attempted: Either[Throwable, Commit]
  ): IO[Response[IO]] =
    attempted match
      case Right(commit) =>
        awaitedEffectsOf(commit) match
          case Nil =>
            commandResponse(
              runtime.name,
              readPolicy,
              appDefs,
              actor,
              clientReqId,
              Right(commit),
              effects = None
            )
          case awaited =>
            awaitTrackedEffects(runtime, commit, awaited, messages).flatMap {
              case (combined, effects) =>
                commandResponse(
                  runtime.name,
                  readPolicy,
                  appDefs,
                  actor,
                  clientReqId,
                  Right(combined),
                  effects = Some(effects.asJson.deepDropNullValues)
                )
            }
      case Left(WriteRefusal(response)) => IO.pure(response)
      case Left(err) =>
        commandResponse(
          runtime.name,
          readPolicy,
          appDefs,
          actor,
          clientReqId,
          Left(err),
          None
        )

  private def operationRejectedResponse(
      errors: List[OperationError],
      messages: Messages,
      isOutdatedPage: Boolean = false
  ): IO[Response[IO]] =
    val body = OperationRejectedBody.of(errors, messages)
    val status =
      if errors.exists(e => OperationError.code(e) == FrameworkErrors.RequiresLogin) then
        Status.Unauthorized
      else if errors.exists(_.isInstanceOf[OperationError.Permission]) then Status.Forbidden
      else Status.UnprocessableContent
    IO.pure(
      Response[IO](status = status)
        .withEntity(
          if isOutdatedPage then OutdatedPageRejectedBody(body.errors).asJson else body.asJson
        )
        .withAttribute(OperationRejectedBody.errorsKey, errors)
    )

  private val migrationRecordEntity: EntityName = MarcelEntity.of[MigrationRecord].name

  // Scope changes are auth facts; catch-up checks them via buildAuthContext.
  private def touchedEntityNames(tail: List[Event]): Set[EntityName] =
    tail.iterator.flatMap {
      case _: (Event.UserScopesGranted | Event.UserScopesRevoked) => None
      case event => Projection.changedRows(event).map(_.entity)
    }.toSet

  /** Catch-up serves a delta only when the tail provably left the viewer's auth facts alone.
    * `buildAuthContext` is an opaque app lambda, so the check records which ENTITIES it reads
    * against current state (via [[TrackingDb]]) and intersects that read set with the tail's
    * touched entities.
    *
    * Sound at entity granularity by the same read-set argument as the optimistic command path: the
    * at-cursor and current build traces read the same rows up to their first divergence, the
    * diverging read is steered by a row that differs between the two states, and every differing
    * row belongs to a touched entity — so that read's entity is in the CURRENT trace's read set
    * too, and the intersection is non-empty. Conservative in practice: any user-row write forces
    * the snapshot fallback for logged-in viewers (the build hydrates the actor through the `user`
    * entity); row-level refinement is possible if reconnect traffic ever makes that matter.
    */
  private def authFactsMayHaveChanged(
      policy: ReadPolicy[?],
      actor: Option[RefTo[User]],
      current: TypedDb[Any],
      touched: Set[EntityName]
  ): Boolean =
    if touched.isEmpty then false
    else
      // A throwing buildAuthContext falls back to a snapshot.
      scala.util
        .Try {
          val tracking = new TrackingDb(current)
          val _ = policy.asInstanceOf[ReadPolicy[Any]].buildAuthContextFor(actor, tracking.db)
          tracking.sawWholeDb || touched.exists(tracking.readSet.contains)
        }
        .getOrElse(true)

  // A row older than its entity's cutoff needs another cover to reach a patch.
  private final case class WsConnState[A](
      view: SessionView[A],
      covered: CoverState,
      latestCutoffs: Map[EntityName, Instant]
  )

  /** The three inbound sources multiplexed into the outbound fold: commit patches, slice
    * subscriptions, and presence deltas. Presence rides the same fold so its visibility filter
    * reads the connection's current authorized state.
    */
  private enum WsInbound:
    case FromCommit(publication: PublishedCommit)
    case FromSub(key: CoveringKey)
    case FromPresence(delta: PresenceDelta)

  private def authorizedFrames[A](
      runtime: Runtime[IO, ?, ?, ?],
      policy: ReadPolicy.Aux[?, A],
      defs: Map[EntityName, EntityDef[?]],
      subject: Option[RefTo[User]],
      subs: Queue[IO, CoveringKey],
      presenceChan: Option[PresenceChannel]
  ): Stream[IO, WebSocketFrame] =
    // Register the presence subscription BEFORE the snapshot below reads `PresenceRegistry.online` —
    // `ch.subscribe`'s Resource registers the connection's buffer on acquisition, so a delta in the
    // subscribe→snapshot gap is buffered and applied idempotently on top of the snapshot (rather than
    // lost). Same subscribe-before-snapshot discipline the commit stream uses.
    val presenceSub: Stream[IO, Stream[IO, WsInbound]] =
      presenceChan match
        case Some(ch) =>
          Stream.resource(ch.subscribe).map(_.map(WsInbound.FromPresence(_)))
        case None => Stream.emit(Stream.empty.covaryAll[IO, WsInbound])
    presenceSub.flatMap(presence =>
      authorizedFramesInner(runtime, policy, defs, subject, subs, presenceChan, presence)
    )

  private def authorizedFramesInner[A](
      runtime: Runtime[IO, ?, ?, ?],
      policy: ReadPolicy.Aux[?, A],
      defs: Map[EntityName, EntityDef[?]],
      subject: Option[RefTo[User]],
      subs: Queue[IO, CoveringKey],
      presenceChan: Option[PresenceChannel],
      presence: Stream[IO, WsInbound]
  ): Stream[IO, WebSocketFrame] =
    // Subscribe to the commit topic BEFORE reading the snapshot. Snapshot-then-subscribe leaves an
    // event-loss window: a commit published between the snapshot read and the subscription would
    // reach neither the initial state nor the stream, so the client silently never sees it (and a
    // test that appends right after connecting flakes — exposed once per-app storage moved to
    // SQLite, whose heavier boot/scheduling widens the window). Subscribing first closes it; a
    // commit that lands in the small overlap is in both the snapshot and the stream, but
    // re-applying its (self-contained, commit-local) patch is idempotent on the client.
    Stream.resource(runtime.subscribePublished()).flatMap { commitStream =>
      Stream.eval(runtime.publishedState).flatMap { published =>
        val initial =
          WsConnState(
            SessionView.at(published, subject, policy, defs),
            CoverState.empty,
            Map.empty
          )
        Stream.eval(CatsRef.of[IO, WsConnState[A]](initial)).flatMap { stateRef =>
          // Presence snapshot on (re)connect: the subjects this connection can see that are online
          // right now. The client RESETS its presence view from this (never applies deltas over
          // stale state), then applies in-order deltas from the same socket.
          val snapshotStream: Stream[IO, WebSocketFrame] =
            if presenceChan.isDefined then
              val onlineVisible =
                PresenceRegistry.online.filter(id => initial.view.rows.containsId(Ref(id)))
              Stream.emit(
                WebSocketFrame.Text(
                  ServerWebSocketFrame
                    .PresenceSnapshot(PresenceSnapshotFrame(onlineVisible))
                    .asJson
                    .noSpaces
                )
              )
            else Stream.empty
          snapshotStream ++ commitStream
            .map(WsInbound.FromCommit(_))
            .merge(Stream.fromQueueUnterminated(subs).map(WsInbound.FromSub(_)))
            .merge(presence)
            .evalMap {
              case WsInbound.FromCommit(publication) =>
                stateRef.modify { st =>
                  val (view, change) = st.view.advance(publication, subject, policy, defs)
                  val filtered =
                    AuthorizedProjection.filterPartialPatch(
                      change.patch,
                      publication.commit,
                      st.covered,
                      st.latestCutoffs,
                      defs
                    )
                  val patchFrame =
                    // Even when authorization/slice filtering removes every row, a durable commit
                    // still advances the browser's event-log cursor. Omitting that frame makes the
                    // next visible commit appear to have a gap and forces an unnecessary resync.
                    // The cursor-only patch reveals no row or event payload.
                    if filtered.isEmpty && filtered.baseCursor == filtered.cursor then Nil
                    else List(ServerWebSocketFrame.CommitPatch(filtered).asJson)
                  // Keep the client's presence set scoped to what it may currently see, on BOTH edges
                  // of a visibility change in this commit:
                  //   - GAIN: a subject whose row just became visible AND is online → emit `true`
                  //     (its live delta may have been merged ahead of this commit and dropped by the
                  //     FromPresence scope check while the row was still invisible).
                  //   - LOSS: a subject whose row just became invisible/deleted → emit `false`
                  //     UNCONDITIONALLY (not gated on global online) so the client prunes it. Gating on
                  //     `isOnline` would miss a subject that went offline AND lost visibility in the
                  //     same commit (its `false` delta was dropped by the scope check) → stale id.
                  // Both are idempotent on the client (`false` for an unknown id is a no-op delete).
                  val presenceJson = (id: String, connected: Boolean) =>
                    ServerWebSocketFrame
                      .PresenceDelta(PresenceDeltaFrame(id, connected))
                      .asJson
                  val presenceFrames =
                    change.gained.iterator
                      .map(_.ref.value)
                      .filter(PresenceRegistry.isOnline)
                      .map(presenceJson(_, true))
                      .toList ++
                      change.lost.iterator
                        .map(_.ref.value)
                        .map(presenceJson(_, false))
                        .toList
                  (st.copy(view = view), patchFrame ++ presenceFrames)
                }
              case WsInbound.FromSub(key) =>
                stateRef.modify { st =>
                  // Defensive normalization — the framework client clamps before subscribing, so
                  // these only fire for hand-crafted frames: an unbounded `Latest(n)` would sort +
                  // serialize the entity's entire visible collection inside this connection's
                  // fiber (starving every other frame), and `n <= 0` would record a cutoff of 0
                  // (everything flows) for a window that hydrated nothing.
                  val normalized = key.asSlice.flatMap[CoveringKey.Slice] {
                    case CoveringKey.Latest(e, n) if n > CoveringKey.MaxLatestWindow =>
                      Some(CoveringKey.Latest(e, CoveringKey.MaxLatestWindow))
                    case CoveringKey.Latest(_, n) if n <= 0 => None
                    case k => Some(k)
                  }
                  normalized
                    .flatMap(k => defs.get(k.entityName).filter(_.unbounded).map(_ => k)) match
                    case None =>
                      // Unknown entity, not @unbounded, or a nonsense window — ignore.
                      (st, Nil)
                    case Some(k) =>
                      val (upserts, exhausted, cutoff) =
                        AuthorizedProjection.hydrationRows(st.view.rows, k)
                      val payload = ServerWebSocketFrame
                        .Hydration(HydrationFrame(k, exhausted, upserts))
                        .asJson
                      val nextCutoffs = cutoff.fold(st.latestCutoffs)(
                        AuthorizedProjection.withOldestCutoff(st.latestCutoffs, k.entityName, _)
                      )
                      (
                        st.copy(
                          covered = st.covered.add(k, exhausted),
                          latestCutoffs = nextCutoffs
                        ),
                        List(payload)
                      )
                }
              case WsInbound.FromPresence(delta) =>
                // Scope by the connection's CURRENT authorized state (read-only): it receives a
                // subject's presence iff it can see that subject's row.
                stateRef.get.map { st =>
                  if st.view.rows.containsId(Ref(delta.subjectId)) then
                    List(
                      ServerWebSocketFrame
                        .PresenceDelta(
                          PresenceDeltaFrame(delta.subjectId, delta.connected)
                        )
                        .asJson
                    )
                  else Nil
                }
            }
            .flatMap(payloads => Stream.emits(payloads))
            .map(payload => WebSocketFrame.Text(payload.noSpaces))
        }
      }
    }

  private def warmUpMimeCatalogBeforeServingAssets: IO[Unit] =
    IO.blocking(MediaType.forExtension("js")).void

  private def timedPhase(appName: Option[String], phase: String)(work: IO[Unit]): IO[Unit] =
    work.timed.flatMap((duration, _) =>
      MarcelLog.line(appName, s"boot-timing: phase=$phase duration_ms=${duration.toMillis}")
    )

  /** Serves an app; under [[Promotion.AtBoot]] it listens only once its boot state is canonical.
    * `viewsJar` replaces the views packaged with the app. `haltProcess` runs when an app that must
    * boot again does not end soon after its `fatalWriteSignal`.
    */
  def run[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      webDir: fs2.io.file.Path = fs2.io.file.Path("./web"),
      host: Host = host"0.0.0.0",
      port: Port = port"8080",
      httpSecurity: HttpSecurityEnv = HttpSecurityEnv.fromProcessEnv,
      indexRequirement: IndexRequirement,
      promotion: Promotion,
      viewsJar: Option[JPath],
      haltProcess: IO[Unit] = IO.unit
  ): Resource[IO, org.http4s.server.Server] =
    for
      _ <- Resource.eval(
        IO.raiseWhen(
          opts.machine.isDefined && (opts.s3EventLog.isEmpty || promotion != Promotion.AtBoot)
        )(IllegalStateException("machine needs an s3EventLog and Promotion.AtBoot"))
      )
      bootT0 <- Resource.eval(IO.monotonic)
      // Load catalogs before Runtime.create supplies them to effect handlers.
      i18nCatalogs <- Resource.eval(
        I18nCatalogs
          .load(webDir.toNioPath, opts.locales, opts.sourceCopy)
          .flatMap(
            _.fold(
              error => IO.raiseError(new IllegalStateException(error.render)),
              IO.pure
            )
          )
      )
      i18nT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=i18n-load duration_ms=${(i18nT1 - bootT0).toMillis}"
        )
      )
      servedIndex <- Resource.eval(
        ServedIndex
          .settle(webDir.toNioPath, i18nCatalogs.locales, indexRequirement, opts.appPublicUrl)
          .flatMap(
            _.fold(error => IO.raiseError(new IllegalStateException(error.toString)), IO.pure)
          )
      )
      // The home page check must run before the first write to the log.
      runtimePromotion = opts.machine.fold(promotion)(_ => Promotion.OnRequest)
      runtime <- Runtime.create(opts.copy(i18n = i18nCatalogs), runtimePromotion)
      runtimeT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=runtime-create duration_ms=${(runtimeT1 - i18nT1).toMillis} " +
            s"elapsed_ms=${(runtimeT1 - bootT0).toMillis}"
        )
      )
      presenceIntake <- Resource.eval(Queue.unbounded[IO, PresenceDelta])
      presenceSubs <- Resource.eval(CatsRef.of[IO, Map[Long, PresenceSub]](Map.empty))
      presenceSubIds <- Resource.eval(CatsRef.of[IO, Long](0L))
      _ <- Stream
        .repeatEval(presenceIntake.take.flatMap { delta =>
          presenceSubs.get.flatMap(_.toList.traverse_ { case (id, sub) =>
            sub.queue.tryOffer(delta).flatMap {
              case true => IO.unit
              case false =>
                presenceSubs.update(_ - id) *> sub.overflow.complete(()).attempt.void
            }
          })
        })
        .compile
        .drain
        .background
      // Register before the snapshot to buffer intervening presence deltas.
      presenceSubscribe = Resource
        .make(
          for
            id <- presenceSubIds.getAndUpdate(_ + 1)
            q <- Queue.bounded[IO, PresenceDelta](PresenceSubBuffer)
            overflow <- IO.deferred[Unit]
            _ <- presenceSubs.update(_.updated(id, PresenceSub(q, overflow)))
          yield (id, q, overflow)
        ) { case (id, _, _) => presenceSubs.update(_ - id) }
        .map { case (_, q, overflow) =>
          val raiseOnOverflow: Stream[IO, PresenceDelta] =
            Stream.exec(overflow.get) ++ Stream.raiseError[IO](PresenceSubscriberLagged)
          Stream.fromQueueUnterminated(q).merge(raiseOnOverflow)
        }
      _ <- Stream
        .awakeEvery[IO](1.minute)
        .evalMap(_ => WallClock.now.flatMap(now => IO(PresenceRegistry.sweep(now))))
        .compile
        .drain
        .background
      presenceMutationLock <- Resource.eval(Semaphore[IO](1))
      failureBudget <- Resource.eval(PasswordLoginFailureBudgetLimiter.create)
      passwordResets <- Resource.eval(PasswordResets.create(runtime, opts))
      invitationAcceptance = InvitationAcceptance.create(runtime, opts)
      signedInAccess = SignedInAccess.create(runtime, opts)
      managedPeople = ManagedPeople.create(runtime, opts)
      presenceChannel = PresenceChannel(
        presenceSubscribe,
        presenceIntake.offer,
        presenceMutationLock
      )
      _ <- Resource.eval(
        IO.whenA(httpSecurity.rejectedAllowedOriginEntries.nonEmpty)(
          MarcelLog.line(
            runtime.name,
            s"WARN ${HttpSecurityEnv.EnvAllowedOrigins}: ignoring " +
              s"${httpSecurity.rejectedAllowedOriginEntries.size} unparseable " +
              s"entr${
                  if httpSecurity.rejectedAllowedOriginEntries.sizeIs == 1 then "y" else "ies"
                } " +
              s"(${httpSecurity.rejectedAllowedOriginEntries.mkString(", ")}) — " +
              "each must be scheme://host[:port]"
          )
        )
      )
      schema = schemaDoc(opts)
      visibilityDefs = Runtime.entityDefsByName(opts.entities)
      _ <- Resource.eval(warmUpMimeCatalogBeforeServingAssets)
      publicSite = PublicSite.of(opts.publicPages, opts.appPublicUrl)
      replaceableViews <- Resource.eval(viewsJar.traverse(ServerPages.replaceableViews))
      staticPages <- Resource.eval(
        StaticPages
          .settle(
            webDir.toNioPath,
            opts.publicPages,
            replaceableViews,
            servedIndex,
            publicSite,
            i18nCatalogs.default
          )
          .flatMap(
            _.fold(error => IO.raiseError(new IllegalStateException(error.toString)), IO.pure)
          )
      )
      anonymousReads = ServerPages.AnonymousReads(
        runtime.publishedState,
        state => anonymousRowsOf(opts.readPolicy, visibilityDefs)(state.db),
        runtime.admitLiveQuery
      )
      serverPages <- Option
        .when(opts.publicPages.hasAppPages)(replaceableViews)
        .flatTraverse {
          case Some(views) => ServerPages.of(opts.name, views, anonymousReads).map(Some(_))
          case None => ServerPages.packaged(opts.name, anonymousReads)
        }
      handoff <- opts.machine.traverse(machine =>
        WriterHandoff.create(
          opts.name,
          machine,
          WriterHandoff.Writer(
            isWriter = runtime.promotionStatus.map(_ == PromotionStatus.Promoted),
            pauseJobs = runtime.pauseJobs,
            quiesce = runtime.quiesce,
            takeBack = runtime.takeBack,
            liveLease = runtime.liveLease,
            statusOf = OtherMachine(_, opts.authConfig.secret).handoffStatus,
            endProcess = WriterHandoff.endProcess(opts.fatalWriteSignal, haltProcess)
          ),
          opts.authConfig.secret
        )
      )
      appFor = (ws: WebSocketBuilder2[IO]) =>
        // Reject cross-origin writes before parsing credentials.
        secureApp(
          security = httpSecurity,
          inner = OriginGuard(httpSecurity.allowedOrigins, runtime.name)(
            AuthMiddleware(opts.authConfig, runtime.currentDb)(
              skippingAuthRoutes(
                marcel.auth.AuthRoutes.routes(
                  runtime,
                  opts.authConfig,
                  webDir,
                  opts.readPolicy,
                  opts.authContextEncoder,
                  opts.scopeRegistry,
                  opts.hasAuthenticatedCommands,
                  opts.firstAdminScopes,
                  failureBudget,
                  httpSecurity.trustedProxyHops,
                  passwordResets,
                  invitationAcceptance,
                  signedInAccess,
                  managedPeople,
                  i18nCatalogs,
                  staticPages.signedInPath
                ),
                routes(
                  runtime,
                  schema,
                  opts.readPolicy,
                  opts.authContextEncoder,
                  visibilityDefs,
                  opts.access,
                  opts.scopeRegistry,
                  opts.adminJobsEnabled,
                  webDir,
                  ws,
                  opts.presenceTimeout,
                  Some(presenceChannel),
                  i18nCatalogs,
                  servedIndex,
                  publicSite,
                  serverPages,
                  staticPages,
                  handoff.fold(Signal.constant[IO, Boolean](false))(_.shouldScreensReconnect)
                )
              )
            )
          )
        )
      routesT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=server-route-setup " +
            s"duration_ms=${(routesT1 - runtimeT1).toMillis}"
        )
      )
      _ <- Resource.eval(opts.machine.traverse_ { machine =>
        val check = HomePageCheck.of(opts.name, machine, opts.authConfig.secret, runtime.liveLease)
        timedPhase(opts.name, "home-page-check")(
          WebSocketBuilder2[IO].flatMap(ws => check.requireServing(appFor(ws)))
        ) *> timedPhase(opts.name, "promotion")(Runtime.promoteOrRaise(runtime))
      })
      _ <- Resource.eval(IO(ExpSwitch.start()))
      bindT0 <- Resource.eval(IO.monotonic)
      server <- NettyServer.serve(
        host,
        port,
        direct = directAnswers(
          runtime,
          opts,
          httpSecurity,
          servedIndex,
          i18nCatalogs,
          visibilityDefs,
          webDir
        )
      ) { ws =>
        val logged: HttpApp[IO] => HttpApp[IO] = HttpRequestLogging(
          HttpRequestLogging.ServerName.App,
          message => MarcelLog.line(None, message)
        )
        val served = handoff.fold(logged)(handoff => handoff(_, logged))(appFor(ws))
        onQueryThreads(served)
      }
      serverT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=http-bind duration_ms=${(serverT1 - bindT0).toMillis} " +
            s"total_ms=${(serverT1 - bootT0).toMillis}"
        )
      )
    yield server

  /** Measurement only: the least each request can cost without http4s. `None` leaves it to http4s.
    */
  private def directAnswers[AuthContext, CPorts, EPorts](
      runtime: Runtime[IO, AuthContext, CPorts, EPorts],
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      security: HttpSecurityEnv,
      index: ServedIndex,
      i18n: I18nCatalogs,
      appDefs: Map[EntityName, EntityDef[?]],
      webDir: fs2.io.file.Path
  ): HttpExchanges.Direct =
    import io.netty.handler.codec.http.{
      DefaultFullHttpResponse,
      EmptyHttpHeaders,
      FullHttpResponse,
      HttpHeaders,
      HttpResponseStatus,
      HttpVersion as NettyVersion
    }
    val assets = webDir.toNioPath.resolve("assets").normalize()

    def text(headers: HttpHeaders, name: String): Option[String] =
      Option(headers.get(name)).map(_.trim).filter(_.nonEmpty)
    def first(list: String): String = list.split(',').headOption.map(_.trim).getOrElse(list)

    def isAllowed(headers: HttpHeaders): Boolean =
      val scheme = text(headers, "X-Forwarded-Proto").map(first).getOrElse("http")
      OriginPolicy.decide(
        OriginCheck(
          isStateChanging = true,
          RequestCredential.SessionCookie,
          text(headers, "Origin"),
          text(headers, "Referer"),
          text(headers, "X-Forwarded-Host")
            .map(first)
            .orElse(text(headers, "Host"))
            .flatMap(WebOrigin.of(scheme, _))
        ),
        security.allowedOrigins
      ) == OriginDecision.Allow

    def response(
        id: String,
        bytes: Array[Byte],
        contentType: String,
        more: (String, String)*
    ): FullHttpResponse =
      val headers = FastHttp.freshHeaders()
      more.foreach((name, value) => headers.add(name, value): Unit)
      headers
        .add("Content-Type", contentType)
        .add("Content-Security-Policy", security.contentSecurityPolicy)
        .add("X-Content-Type-Options", "nosniff")
        .add("Referrer-Policy", "no-referrer")
        .add("X-Marcel-Request-Id", id)
        .add("Connection", "keep-alive")
        .add("Content-Length", bytes.length): Unit
      DefaultFullHttpResponse(
        NettyVersion.HTTP_1_1,
        HttpResponseStatus.OK,
        io.netty.buffer.Unpooled.wrappedBuffer(bytes),
        headers,
        EmptyHttpHeaders.INSTANCE
      )

    def logged(method: String, path: String)(
        run: String => IO[FullHttpResponse]
    ): IO[FullHttpResponse] = IO.defer {
      val id = HttpRequestLogging.randomId.toString
      val fields = s"server=app request_id=$id method=$method path=$path"
      val startedAt = System.nanoTime()
      def line(end: String) =
        MarcelLog.line(
          None,
          s"in-response $fields $end duration_ms=${(System.nanoTime() - startedAt) / 1000000}"
        )
      MarcelLog.line(None, s"in-request $fields") *>
        run(id)
          .onCancel(line("outcome=aborted"))
          .redeemWith(
            error => line("outcome=error") *> IO.raiseError(error),
            answer => line(s"status=${answer.status.code}").as(answer)
          )
    }

    def json(value: Json): Array[Byte] = value.noSpaces.getBytes("UTF-8")
    val JsonType = "application/json"

    HttpExchanges.Direct { (head, body) =>
      val path = head.uri
      val headers = head.headers
      val method = head.method.name
      val cookies = headers.getAll("Cookie")
      val token: Option[String] | Null =
        if headers.contains("Authorization") || cookies.size > 1 then null
        else if cookies.isEmpty then None
        else AuthMiddleware.simpleCookie(cookies.get(0))
      if token == null then None
      else if method == "GET" then
        if path == "/" then
          Some(logged(method, path) { id =>
            index.page(i18n.locales.default).map { found =>
              val page = found.get
              val isGzip = text(headers, "Accept-Encoding").exists(_.contains("gzip"))
              val bytes = if isGzip then page.gzipped else page.bytes
              response(
                id,
                bytes.toArraySlice.values,
                "text/html; charset=UTF-8",
                (List(
                  "Cache-Control" -> "no-cache",
                  "Vary" -> "Accept-Encoding",
                  "ETag" -> s"W/\"${page.revision.value}\""
                ) ++ Option.when(isGzip)("Content-Encoding" -> "gzip"))*
              )
            }
          })
        else
          val file =
            if path.startsWith("/assets/") && FastHttp.plainTarget(path) != null then
              Some(assets.resolve(path.stripPrefix("/assets/")).normalize())
                .filter(_.startsWith(assets))
            else if path.startsWith("/__marcel/app.js") then
              Some(webDir.toNioPath.resolve("app.js.br"))
            else None
          file.map(found =>
            logged(method, path)(id =>
              IO.blocking {
                val attributes = java.nio.file.Files
                  .readAttributes(found, classOf[java.nio.file.attribute.BasicFileAttributes])
                response(
                  id,
                  java.nio.file.Files.readAllBytes(found),
                  "application/octet-stream",
                  "Cache-Control" -> "no-cache",
                  "ETag" -> s"\"${attributes.lastModifiedTime.toMillis}-${attributes.size}\""
                )
              }
            )
          )
      else if method != "POST" || (token.isDefined && !isAllowed(headers)) then None
      else if path.startsWith("/__marcel/queries/") then
        val name = path.stripPrefix("/__marcel/queries/")
        io.circe.jawn.parseByteBuffer(body.toByteBuffer).flatMap(_.as[QueryRequest]).toOption.map {
          input =>
            QueryThreads.serve(logged(method, path) { id =>
              MarcelLog.line(runtime.name, s"POST $path") *>
                runtime.currentDb.flatMap { db =>
                  val actor = AuthMiddleware.sessionFor(opts.authConfig, db, token).actor
                  runtime.invokeQueryByName(QueryName(name), input.args, actor).map {
                    case Right(result) => response(id, json(QueryResponse(result).asJson), JsonType)
                    case Left(errors) => throw IllegalStateException(errors.toString)
                  }
                }
            })
        }
      else if path.startsWith("/__marcel/commands/") then
        val name = path.stripPrefix("/__marcel/commands/")
        io.circe.jawn
          .parseByteBuffer(body.toByteBuffer)
          .flatMap(_.as[CommandRequest])
          .toOption
          .filterNot(_ => runtime.isSystemCommand(CommandName(name)))
          .map { input =>
            logged(method, path) { id =>
              (MarcelLog.line(runtime.name, s"POST $path") *>
                runtime.currentDb.flatMap { db =>
                  val actor = AuthMiddleware.sessionFor(opts.authConfig, db, token).actor
                  runtime
                    .invokeByNameCommit(
                      CommandName(name),
                      input.args,
                      actor,
                      input.causation.map(CausationId(_)),
                      ClientReqId(input.clientReqId),
                      ArgsSender.Program
                    )
                    .map { commit =>
                      val patch = opts.readPolicy.patchForCommit(actor, commit, appDefs)
                      response(
                        id,
                        json(
                          Json.obj(
                            "txn" -> Json.fromString(commit.events.head.envelope.txn.value),
                            "clientReqId" -> Json.fromString(input.clientReqId),
                            "patch" -> patch.asJson
                          )
                        ),
                        JsonType
                      )
                    }
                }).attempt.timeoutAndForget(InteractiveWrite.Deadline).rethrow
            }
          }
      else None
    }

  // Queries only: commands and static files cost more CPU when moved.
  private[marcel] def onQueryThreads(app: HttpApp[IO]): HttpApp[IO] = Kleisli { request =>
    if request.pathInfo.startsWith(path"/__marcel/queries") then
      QueryThreads.serve(app.run(request))
    else app.run(request)
  }

  /** Outermost HTTP layers: optional CORS, [[ResponseCompression]], [[ConnectionReuse]] and the
    * security headers every response carries. The policy itself (defaults and their env overrides)
    * is parsed at the boundary — see [[HttpSecurityEnv]] — and always passed in explicitly, so this
    * layer has no ambient-env behavior of its own.
    */
  private[marcel] def secureApp(
      inner: HttpRoutes[IO],
      security: HttpSecurityEnv
  ): HttpApp[IO] =
    val csp = security.contentSecurityPolicy
    val baseRoutes =
      if security.corsAllowAll then CORS.policy.withAllowOriginAll(inner)
      else inner
    val routed = baseRoutes.orNotFound
    val base: HttpApp[IO] = Kleisli { request =>
      routed.run(request).handleErrorWith {
        // Auth and admin writes share the admission gate; keep refusals retryable.
        case WriteRefusal(response) => IO.pure(response)
        case error => IO.raiseError(error)
      }
    }
    val fixed = List(
      Header.Raw(CIString("Content-Security-Policy"), csp),
      Header.Raw(CIString("X-Content-Type-Options"), "nosniff"),
      Header.Raw(CIString("Referrer-Policy"), "no-referrer")
    )
    ConnectionReuse(ResponseCompression(base)).map(response =>
      if Exp.on(Exp.Convert) then response.withHeaders(FastHttp.put(response.headers, fixed))
      else
        response.putHeaders(
          "Content-Security-Policy" -> csp,
          "X-Content-Type-Options" -> "nosniff",
          "Referrer-Policy" -> "no-referrer"
        )
    )
