package marcel.jobs

import java.time.Instant

import io.circe.{Decoder, Json}
import marcel.async.*
import marcel.core.*
import marcel.read.*
import marcel.effects.{
  ConvergentWriteEffect,
  GaveUp,
  IdempotentWriteEffect,
  LocalCompletion,
  RetryPolicy
}
import scala.annotation.unused

abstract class JobHandler[-S, -Ports, J] private[marcel] (val jobType: String)(using
    val decoder: Decoder[J]
):

  /** Raw handlers are framework/test infrastructure. App handlers select a public data-semantic
    * subclass, making the timing decision part of registration rather than an implementation
    * accident. The internal fallback recognizes only the actual built-in jobs: an app job is still
    * an app job even if its author chose the reserved-looking `__marcel.` prefix.
    */
  private[marcel] def dataMode: PersistedAsyncDataMode =
    if BuiltInJobTypes.All.contains(jobType) then PersistedAsyncDataMode.BuiltInJob
    else PersistedAsyncDataMode.CapturedAtRequest

  private[marcel] def acceptsPersistedDataMode(mode: PersistedAsyncDataMode): Boolean =
    mode == dataMode ||
      // Built-in jobs requested before data modes existed persist CapturedAtRequest.
      (BuiltInJobTypes.All.contains(jobType) && mode == PersistedAsyncDataMode.CapturedAtRequest)

  /** Maximum writes this handler may perform when no end-user principal caused the job. Empty is
    * the safe default. Actor-originated attempts always use current app WriteRules instead.
    */
  def systemWriteScope: AsyncWriteScope = AsyncWriteScope.none

  private[marcel] def systemWriteScopeFromJson(
      payload: Json,
      db: TypedDb[Any]
  ): AsyncWriteScope =
    val _ = (payload, db)
    systemWriteScope

  /** Built-in delay and cron jobs execute an already-authorized persisted capability; app handlers
    * cannot opt into this bypass.
    */
  private[marcel] def preservesPersistedSystemScope: Boolean = false

  def retryPolicy: RetryPolicy = RetryPolicy.default

  def startedDrafts(job: J, ctx: JobCtx)(using db: TypedDb[S]): List[EventDraft] = Nil

  /** What an attempt that stopped before this handler ran settles; framework drafts only. */
  private[marcel] def uninvokedSettlement(
      @unused job: J,
      @unused ctx: JobCtx,
      @unused failure: PreInvocationFailure,
      @unused failedAt: Instant
  )(using @unused db: TypedDb[S]): UninvokedSettlement =
    UninvokedSettlement.Bookkeeping(Nil)

  def retryAt(
      @unused job: J,
      ctx: JobCtx,
      finishedAt: Instant
  )(using @unused db: TypedDb[S]): Option[Instant] =
    retryPolicy.nextRetryAt(ctx.attemptNumber, finishedAt)

  def failedDrafts(
      job: J,
      ctx: JobCtx,
      error: JobError,
      finishedAt: Instant,
      retryAt: Option[Instant]
  )(using db: TypedDb[S]): List[EventDraft] = Nil

  /** App-authored drafts for a TERMINAL failure (no retry scheduled) — compensation events that
    * move the requesting flow's state machine forward. Kept separate from `failedDrafts` on
    * purpose: the worker degrades gracefully when the failure batch is rejected at append time by
    * retrying with the operational `failedDrafts` only — terminal-state bookkeeping (e.g.
    * `EffectAttemptFailed`) must never be lost to an invalid app-authored compensation draft.
    */
  def terminalFailureDrafts(
      job: J,
      ctx: JobCtx,
      error: JobError,
      finishedAt: Instant
  )(using db: TypedDb[S]): List[EventDraft] = Nil

  def succeededDrafts(job: J, ctx: JobCtx, finishedAt: Instant)(using
      db: TypedDb[S]
  ): List[EventDraft] = Nil

  private[marcel] def handleTrackedFromJson(
      job: TrackedJob,
      ctx: JobCtx,
      ports: Ports,
      db: TypedDb[Any]
  )(using IdempotentWriteEffect): JobRun

  final def startedDraftsFromJson(
      payload: Json,
      ctx: JobCtx,
      db: TypedDb[Any]
  ): Either[JobError, List[EventDraft]] =
    decoder.decodeJson(payload) match
      case Left(err) =>
        Left(JobError.Permanent(s"payload decode failed for $jobType: ${err.getMessage}"))
      case Right(job) =>
        given TypedDb[S] = db.as[S]
        Right(startedDrafts(job, ctx))

  private[marcel] final def uninvokedSettlementFromJson(
      payload: Json,
      ctx: JobCtx,
      failure: PreInvocationFailure,
      failedAt: Instant,
      db: TypedDb[Any]
  ): Either[JobError, UninvokedSettlement] =
    decoder.decodeJson(payload) match
      case Left(err) =>
        Left(JobError.Permanent(s"payload decode failed for $jobType: ${err.getMessage}"))
      case Right(job) =>
        given TypedDb[S] = db.as[S]
        Right(uninvokedSettlement(job, ctx, failure, failedAt))

  final def retryAtFromJson(
      payload: Json,
      ctx: JobCtx,
      finishedAt: Instant,
      db: TypedDb[Any]
  ): Either[JobError, Option[Instant]] =
    decoder.decodeJson(payload) match
      case Left(err) =>
        Left(JobError.Permanent(s"payload decode failed for $jobType: ${err.getMessage}"))
      case Right(job) =>
        given TypedDb[S] = db.as[S]
        Right(retryAt(job, ctx, finishedAt))

  final def failedDraftsFromJson(
      payload: Json,
      ctx: JobCtx,
      error: JobError,
      finishedAt: Instant,
      retryAt: Option[Instant],
      db: TypedDb[Any]
  ): Either[JobError, List[EventDraft]] =
    decoder.decodeJson(payload) match
      case Left(err) =>
        Left(JobError.Permanent(s"payload decode failed for $jobType: ${err.getMessage}"))
      case Right(job) =>
        given TypedDb[S] = db.as[S]
        Right(failedDrafts(job, ctx, error, finishedAt, retryAt))

  /** How a provider-phase failure closes the job's effect attempt. Only a handler whose run can end
    * in [[JobRun.ProviderPhase]] answers; every other handler fails permanently.
    */
  private[marcel] def providerFailureClosingFromJson(
      payload: Json,
      ctx: JobCtx,
      error: JobError,
      finishedAt: Instant,
      retryAt: Option[Instant],
      db: TypedDb[Any]
  ): Either[JobError, EffectOutcome.Failed.Closing] =
    val _ = (payload, ctx, error, finishedAt, retryAt, db)
    Left(JobError.Permanent(s"$jobType has no provider phase"))

  /** The drafts of the hook the job's effect runs as `closing` settles it; only an effect's carrier
    * answers.
    */
  private[marcel] def closingHookFromJson(
      @unused payload: Json,
      @unused ctx: JobCtx,
      @unused closing: EffectOutcome.Failed.Closing,
      @unused db: TypedDb[Any]
  ): Either[JobError, List[EventDraft]] =
    Left(JobError.Permanent(s"$jobType has no provider phase"))

  /** Framework-owned subset of preparation drafts that must survive rejection of app-authored
    * `onSkipped` drafts. The job's own skip lifecycle is the safe generic default; built-in jobs
    * extend this set with their related framework lifecycle.
    */
  private[marcel] def mandatoryStartedDrafts(
      drafts: List[EventDraft],
      ctx: JobCtx
  ): List[EventDraft] =
    drafts.collect {
      case draft: EventDraft.JobSkipped if draft.trackedJobId == ctx.trackedJobId => draft
    }

  private[marcel] def terminalFailureDraftsFromJson(
      payload: Json,
      ctx: JobCtx,
      error: JobError,
      finishedAt: Instant,
      db: TypedDb[Any]
  ): Either[JobError, List[EventDraft]] =
    decoder.decodeJson(payload) match
      case Left(err) =>
        Left(JobError.Permanent(s"payload decode failed for $jobType: ${err.getMessage}"))
      case Right(job) =>
        given TypedDb[S] = db.as[S]
        Right(terminalFailureDrafts(job, ctx, error, finishedAt))

  final def succeededDraftsFromJson(
      payload: Json,
      ctx: JobCtx,
      finishedAt: Instant,
      db: TypedDb[Any]
  ): Either[JobError, List[EventDraft]] =
    decoder.decodeJson(payload) match
      case Left(err) =>
        Left(JobError.Permanent(s"payload decode failed for $jobType: ${err.getMessage}"))
      case Right(job) =>
        given TypedDb[S] = db.as[S]
        Right(succeededDrafts(job, ctx, finishedAt))

/** A job whose attempt is one `handle` call; a read conflict re-runs the whole call. */
abstract class SingleStepJobHandler[-S, -Ports, J] private[marcel] (handledJobType: String)(using
    Decoder[J]
) extends JobHandler[S, Ports, J](handledJobType):

  def handle(job: J, ctx: JobCtx, ports: Ports)(using
      db: TypedDb[S],
      cap: IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]]

  final def handleFromJson(
      payload: Json,
      ctx: JobCtx,
      ports: Ports,
      db: TypedDb[Any]
  )(using IdempotentWriteEffect): Either[JobError, List[EventDraft]] =
    decoder.decodeJson(payload) match
      case Left(err) =>
        Left(JobError.Permanent(s"payload decode failed for $jobType: ${err.getMessage}"))
      case Right(job) =>
        given TypedDb[S] = db.as[S]
        handle(job, ctx, ports)

  final override private[marcel] def handleTrackedFromJson(
      job: TrackedJob,
      ctx: JobCtx,
      ports: Ports,
      db: TypedDb[Any]
  )(using IdempotentWriteEffect): JobRun =
    JobRun.wholeJob(handleFromJson(job.payload, ctx, ports, db))

/** Captured job: the request is the execution input. Current state may suppress it, but cannot
  * replace its input.
  */
abstract class CapturedJobHandler[-S, -Ports, J <: JobRequested, Result](using
    val meta: JobRequestedMeta[J]
) extends SingleStepJobHandler[S, Ports, J](meta.jobType)(using meta.decoder):

  require(
    meta.dataMode == JobDataMode.CapturedAtRequest,
    s"${meta.jobType} handler requires JobRequested.captured"
  )

  final override private[marcel] def dataMode: PersistedAsyncDataMode = meta.persistedDataMode
  final override private[marcel] def acceptsPersistedDataMode(
      mode: PersistedAsyncDataMode
  ): Boolean = meta.acceptsPersistedDataMode(mode)

  def currentGuard(
      @scala.annotation.unused job: J
  )(using @scala.annotation.unused db: TypedDb[S]): CurrentGuard = CurrentGuard.Proceed

  def execute(job: J, ctx: JobCtx, ports: Ports)(using
      IdempotentWriteEffect
  ): Either[JobError, Result]

  def onSucceeded(job: J, ctx: JobCtx, result: Result)(using db: TypedDb[S]): List[EventDraft]

  def onSkipped(job: J, reason: String)(using db: TypedDb[S]): List[EventDraft]

  final override def startedDrafts(job: J, ctx: JobCtx)(using
      db: TypedDb[S]
  ): List[EventDraft] =
    currentGuard(job) match
      case CurrentGuard.Proceed => Nil
      case CurrentGuard.Skip(reason) =>
        val appDrafts =
          AppCodeFailure.caught(onSkipped(job, reason)) match
            case Right(drafts) => drafts
            case Left(error) =>
              System.err.println(
                s"[marcel] async hook failed job=$jobType hook=onSkipped error=${error.getClass.getName}: ${error.getMessage}"
              )
              Nil
        EventDraft.JobSkipped(ctx.trackedJobId, reason, ctx.startedAt) :: appDrafts

  final override def handle(job: J, ctx: JobCtx, ports: Ports)(using
      db: TypedDb[S],
      cap: IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]] =
    execute(job, ctx, ports).map(result => onSucceeded(job, ctx, result))

/** Materialize-once job: `prepare` may read current state once; retries decode the persisted
  * prepared payload and never recompute it.
  */
abstract class MaterializedJobHandler[-S, -Ports, J <: JobRequested, Prepared, Result](using
    val meta: JobRequestedMeta[J]
) extends JobHandler[S, Ports, J](meta.jobType)(using meta.decoder):

  require(
    meta.dataMode == JobDataMode.MaterializeOnceAtExecution,
    s"${meta.jobType} handler requires JobRequested.materialized"
  )

  final override private[marcel] def dataMode: PersistedAsyncDataMode = meta.persistedDataMode
  final override private[marcel] def acceptsPersistedDataMode(
      mode: PersistedAsyncDataMode
  ): Boolean = meta.acceptsPersistedDataMode(mode)

  def prepare(job: J)(using db: TypedDb[S]): Preparation[Prepared, String]

  def execute(prepared: Prepared, ctx: JobCtx, ports: Ports)(using
      IdempotentWriteEffect
  ): Either[JobError, Result]

  def onSucceeded(job: J, ctx: JobCtx, prepared: Prepared, result: Result)(using
      db: TypedDb[S]
  ): List[EventDraft]

  def onSkipped(job: J, reason: String)(using db: TypedDb[S]): List[EventDraft]

  final override def startedDrafts(job: J, ctx: JobCtx)(using
      db: TypedDb[S]
  ): List[EventDraft] =
    val tracked = db.rawDb
      .getOrElse(EntityName("trackedJob"), Map.empty)
      .get(ctx.trackedJobId.toRef)
      .flatMap(TrackedJobCodec.decodeFromMap(_).toOption)
    if tracked.exists(_.preparedPayload.nonEmpty) then Nil
    else
      prepare(job) match
        case Preparation.Ready(value) =>
          val codec = meta.preparedCodec.getOrElse(
            throw new IllegalStateException(s"${meta.jobType} has no prepared codec")
          )
          val json = codec.encode(value)
          List(
            EventDraft.JobMaterialized(
              ctx.trackedJobId,
              json,
              codec.version,
              codec.schemaFingerprint,
              AsyncPayloadFingerprint(json),
              ctx.startedAt
            )
          )
        case Preparation.Skip(reason) =>
          val appDrafts =
            AppCodeFailure.caught(onSkipped(job, reason)) match
              case Right(drafts) => drafts
              case Left(error) =>
                System.err.println(
                  s"[marcel] async hook failed job=${meta.jobType} hook=onSkipped error=${error.getClass.getName}: ${error.getMessage}"
                )
                Nil
          EventDraft.JobSkipped(ctx.trackedJobId, reason, ctx.startedAt) :: appDrafts
        case Preparation.Fail(reason) => throw JobPreparationFailed(reason)

  final override private[marcel] def handleTrackedFromJson(
      tracked: TrackedJob,
      ctx: JobCtx,
      ports: Ports,
      db: TypedDb[Any]
  )(using IdempotentWriteEffect): JobRun = JobRun.wholeJob:
    for
      job <- meta.decoder
        .decodeJson(tracked.payload)
        .left
        .map(err =>
          JobError.Permanent(s"payload decode failed for ${meta.jobType}: ${err.getMessage}")
        )
      json <- tracked.preparedPayload.toRight(
        JobError.Permanent(s"${meta.jobType} has no persisted prepared payload")
      )
      _ <- Either.cond(
        tracked.preparedPayloadFingerprint.contains(AsyncPayloadFingerprint(json)),
        (),
        JobError.Permanent(s"${meta.jobType} prepared payload fingerprint mismatch")
      )
      codec <- meta.preparedCodec.toRight(
        JobError.Permanent(s"${meta.jobType} has no prepared codec")
      )
      storedVersion <- tracked.preparedVersion.toRight(
        JobError.Permanent(s"${meta.jobType} has no prepared version")
      )
      storedFingerprint <- tracked.preparedSchemaFingerprint.toRight(
        JobError.Permanent(s"${meta.jobType} has no prepared schema fingerprint")
      )
      prepared <- codec
        .decodeVersioned(storedVersion, storedFingerprint, json)
        .left
        .map(err => JobError.Permanent(s"prepared payload decode failed for ${meta.jobType}: $err"))
      result <- execute(prepared.asInstanceOf[Prepared], ctx, ports)
    yield
      given TypedDb[S] = db.as[S]
      onSucceeded(job, ctx, prepared.asInstanceOf[Prepared], result)

/** What one handler invocation ran, which decides what a read conflict re-runs. */
private[marcel] enum JobRun:
  /** The whole job ran; a read conflict re-runs it. */
  case WholeJob(result: Either[JobError, List[EventDraft]])

  /** Only the provider phase ran; a read conflict recomputes the local completion. */
  case ProviderPhase(result: Either[JobError, LocalCompletion])

  case Reconciliation(decide: (settledAt: Instant) => ReconciliationStep)

private[marcel] object JobRun:
  def wholeJob(run: => Either[JobError, List[EventDraft]]): JobRun = WholeJob(caught(run))

  def providerPhase(run: => Either[JobError, LocalCompletion]): JobRun =
    ProviderPhase(caught(run))

  private def caught[A](run: => Either[JobError, A]): Either[JobError, A] =
    try run
    catch case thrown: Throwable => Left(JobError.thrown(thrown))

/** Latest job: every attempt derives fresh input. `execute` may read and make convergent writes,
  * whose public methods require an explicit `sourceVersion` parameter.
  */
abstract class LatestJobHandler[-S, -Ports, J <: JobRequested, Prepared, Result](using
    val meta: JobRequestedMeta[J]
) extends SingleStepJobHandler[S, Ports, J](meta.jobType)(using meta.decoder):

  require(
    meta.dataMode == JobDataMode.LatestAtEachAttempt,
    s"${meta.jobType} handler requires JobRequested.latest"
  )

  final override private[marcel] def dataMode: PersistedAsyncDataMode = meta.persistedDataMode
  final override private[marcel] def acceptsPersistedDataMode(
      mode: PersistedAsyncDataMode
  ): Boolean = meta.acceptsPersistedDataMode(mode)

  def prepare(job: J)(using db: TypedDb[S]): Preparation[Prepared, String]

  def execute(prepared: Prepared, ctx: JobCtx, ports: Ports)(using
      ConvergentWriteEffect
  ): Either[JobError, Result]

  def onSucceeded(job: J, ctx: JobCtx, prepared: Prepared, result: Result)(using
      db: TypedDb[S]
  ): List[EventDraft]

  def onSkipped(job: J, reason: String)(using db: TypedDb[S]): List[EventDraft]

  final override def handle(job: J, ctx: JobCtx, ports: Ports)(using
      db: TypedDb[S],
      cap: IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]] =
    prepare(job) match
      case Preparation.Ready(prepared) =>
        given ConvergentWriteEffect =
          ConvergentWriteEffect(cap.idempotencyKey)
        execute(prepared, ctx, ports).map(result => onSucceeded(job, ctx, prepared, result))
      case Preparation.Skip(reason) =>
        val appDrafts =
          AppCodeFailure.caught(onSkipped(job, reason)) match
            case Right(drafts) => drafts
            case Left(error) =>
              System.err.println(
                s"[marcel] async hook failed job=${meta.jobType} hook=onSkipped error=${error.getClass.getName}: ${error.getMessage}"
              )
              Nil
        Right(
          EventDraft.JobSkipped(ctx.trackedJobId, reason, ctx.startedAt) :: appDrafts
        )
      case Preparation.Fail(reason) => Left(JobError.Permanent(reason))

private final case class JobPreparationFailed(override val getMessage: String)
    extends RuntimeException(getMessage)

private[marcel] enum PreInvocationFailure:
  case ActorRejected(message: String)

  case Unrunnable(cause: JobError)

  def error: JobError.Permanent = this match
    case ActorRejected(message) => JobError.Permanent(message)
    case Unrunnable(permanent: JobError.Permanent) => permanent
    case Unrunnable(other) => JobError.Permanent(other.message)

  def skippedHookReason: String = s"its hook did not run: ${error.message}"

  def blockedLookup: GaveUp = this match
    case _: ActorRejected => GaveUp.PrincipalGone
    case _: Unrunnable => GaveUp.CannotRunLookup

private[marcel] enum UninvokedSettlement:
  /** Framework drafts that end no effect attempt; they commit with the attempt's claim. */
  case Bookkeeping(drafts: List[EventDraft])

  case Outcome(outcome: EffectOutcome)
