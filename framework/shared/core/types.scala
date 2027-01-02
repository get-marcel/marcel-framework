package marcel.core

import marcel.async.{JobPrincipal, PersistedAsyncDataMode}
import marcel.codec.{ArgsSignature, SensitiveArgFields}
import marcel.effects.{
  AutoReconciliationStart,
  EffectDeliveryMode,
  EffectReconciliationResolution,
  ManualParkReason,
  ReconciliationFinding,
  TrackedEffect
}
import marcel.entity.{
  ComparedArguments,
  Conflict,
  ConflictDecision,
  ConflictFacts,
  MarcelEntity,
  Patch,
  StoredFileRef,
  User
}
import marcel.forms.{FieldConstraint, FileContent, MarcelValidator, ValidationCode, ValidationError}
import marcel.jobs.{CarrierClose, TrackedJob}
import marcel.macros.EventDraftMacro
import marcel.policy.{AccessCtx, AccessRule, PermissionScope}
import marcel.read.{CommittedLog, CommittedState, SpecName, TypedDb, UnstorableRecord}
import marcel.rules.{Transitions, WorkflowDef}
import marcel.sync.PublicationSpan
import marcel.values.{DateInterval, DateTimeInterval, IntervalEnd, MonthInterval, TimeOfDayInterval}
import marcel.policy.EntityRecordPolicy

import java.time.Instant

import io.circe.Json
import io.circe.syntax.*
import marcel.effects.{Clock, ReadEffect}
import marcel.i18n.{CopyText, FrameworkCopy, Message, Messages, Translated}
import scala.annotation.publicInBinary
import scala.concurrent.duration.FiniteDuration
import scala.concurrent.duration.DurationInt

final case class EventEnvelope(
    id: EventId,
    t: Instant,
    txn: TxnId,
    causation: Option[CausationId] = None
)

/** Unforgeable token sealing the scope-grant drafts. Minted only by the framework: the `ScopeGrant`
  * capability (after evaluating the app's `userScopesGrantedBy` rule and the handler's declared
  * budget) and migration/system paths. App code cannot construct one, so a scope-granting draft
  * cannot be hand-built — and the writer re-validates inside the lock anyway (registry membership +
  * grant rule), so a deserialized or reflective proof gains nothing. (`private[marcel]` includes
  * subpackages, so code declaring `package marcel.x` could technically construct one — which is
  * exactly why the writer, not the proof, is the enforcement floor.)
  */
final class ScopeGrantProof private[marcel] ()

// Every EventDraft case that drafts an EffectLifecycleEvent extends it.
private[marcel] sealed trait EffectLifecycleDraft:
  def trackedEffectId: RefTo[TrackedEffect]

// Every lifecycle draft that closes one provider attempt extends it.
private[marcel] sealed trait EffectAttemptClosingDraft extends EffectLifecycleDraft:
  def attemptNumber: Int

enum EventDraft:
  case EntityCreated(
      entity: EntityName,
      data: Map[String, Json],
      refOverride: Option[RefTarget[?]] = None
  )
  case FieldUpdated(
      entity: EntityName,
      ref: Ref,
      data: Map[String, Json],
      /** Audit label when this update IS a workflow transition (set by handlers via
        * `<Entity>.<transition>.draft(id)`; `None` for plain field updates). Copied verbatim onto
        * the persisted event.
        */
      transition: Option[String] = None
  )
  case EntityDeleted(entity: EntityName, ref: Ref)

  /** Grant scopes to a user — constructible only through a `ScopeGrant` capability (see
    * `ScopeGrantProof`). Carries the delta, not the whole set: projection unions into
    * `User.scopes`, so concurrent grants of different scopes cannot wipe each other.
    */
  case ScopesGranted(user: RefTo[User], scopes: Set[PermissionScope], proof: ScopeGrantProof)

  /** Revoke scopes from a user — same sealing and delta semantics as `ScopesGranted`. */
  case ScopesRevoked(user: RefTo[User], scopes: Set[PermissionScope], proof: ScopeGrantProof)

  /** Request that the framework enqueue an async effect (an `EffectRequested` case class). The
    * runtime, inside `append`'s atomic section, mints a fresh `RefTo[TrackedEffect]` and translates
    * this draft into a persisted `Event.EffectRequested`. For provider-idempotent delivery its
    * value is also persisted as the stable provider key; at-most-once delivery carries no key. Apps
    * never construct this directly — they emit the case class and the implicit conversion in
    * `EffectRequested` builds the draft.
    *
    * The draft carries no id and no envelope — both come from the runtime so that emission from any
    * source (command handler, migration `run`, future scheduler) flows through one mint path.
    */
  private[marcel] case EffectRequested(
      effectType: String,
      payload: Json,
      context: List[Ref],
      deliveryMode: EffectDeliveryMode,
      dataMode: PersistedAsyncDataMode = PersistedAsyncDataMode.CapturedAtRequest,
      awaitedForMs: Option[Long] = None
  )

  private[marcel] case FileUploadRequested(file: StoredFileRef, content: FileContent)

  /** Produce an app-defined domain event. The runtime persists this as `Event.AppEventProduced` and
    * enqueues built-in durable event handling work for subscribed handlers.
    */
  case AppEventProduced(eventType: String, payload: Json, context: List[Ref])

  /** Request durable background work. The runtime mints the `TrackedJob` id when the draft is
    * appended. `runAt` controls delayed execution; use the current commit timestamp for immediate
    * work.
    */
  private[marcel] case JobRequested(
      jobType: String,
      payload: Json,
      context: List[Ref],
      runAt: Instant,
      groupKey: String = "",
      priority: Int = 0,
      dataMode: PersistedAsyncDataMode = PersistedAsyncDataMode.CapturedAtRequest
  )

  /** Schedule one or more drafts to be appended in the future. The runtime persists this as a
    * built-in durable job; when `runAt` is due, the framework job handler appends `drafts` in the
    * same transaction as `JobSucceeded`.
    */
  case DelayedEmission(
      drafts: List[EventDraft],
      runAt: Instant,
      groupKey: String = "",
      priority: Int = 0
  )

  /** Schedule one or more drafts after a relative delay. The runtime turns `delayMs` into an
    * absolute `runAt` inside the append transaction, so command handlers can say "10.days from now"
    * without reading the clock themselves.
    */
  case DelayedEmissionAfter(
      drafts: List[EventDraft],
      delayMs: Long,
      groupKey: String = "",
      priority: Int = 0
  )

  /** Schedule recurring emission of `drafts`. `remainingRuns = None` means unbounded recurrence;
    * `Some(n)` means at most `n` executions including the first one. Tempid handling differs from
    * one-shot delayed emission in one direction: sentinels referencing rows created by the
    * SCHEDULING batch are resolved into the template at scheduling time (every execution then
    * points at that same row), while tempids minted by the template itself are preserved and
    * reminted fresh on every execution (a create the cron performs each run gets a new id).
    */
  case CronScheduled(
      drafts: List[EventDraft],
      firstRunAt: Instant,
      intervalMs: Long,
      remainingRuns: Option[Int] = None,
      groupKey: String = "",
      priority: Int = 0
  )

  /** Schedule recurring emission using a relative first delay. The runtime turns `firstDelayMs`
    * into the first absolute `runAt` when the draft is appended.
    */
  case CronScheduledAfter(
      drafts: List[EventDraft],
      firstDelayMs: Long,
      intervalMs: Long,
      remainingRuns: Option[Int] = None,
      groupKey: String = "",
      priority: Int = 0
  )

  private[marcel] case EffectAttempted(
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      executionJobId: RefTo[TrackedJob],
      executionAttemptNumber: Int,
      startedAt: Instant
  ) extends EventDraft, EffectLifecycleDraft
  private[marcel] case EffectMaterialized(
      trackedEffectId: RefTo[TrackedEffect],
      preparedPayload: Json,
      preparedVersion: Int,
      schemaFingerprint: String,
      payloadFingerprint: String,
      materializedAt: Instant
  ) extends EventDraft, EffectLifecycleDraft
  private[marcel] case EffectSkipped(
      trackedEffectId: RefTo[TrackedEffect],
      reason: String,
      skippedAt: Instant
  ) extends EventDraft, EffectLifecycleDraft
  private[marcel] case EffectAttemptSucceeded(
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      finishedAt: Instant,
      carrierClose: Option[CarrierClose] = None,
      isParkRepairSuperseded: Boolean = false
  ) extends EventDraft, EffectAttemptClosingDraft
  private[marcel] case EffectLocalCompletionRejected(
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      reason: String,
      rejectedAt: Instant
  ) extends EventDraft, EffectLifecycleDraft
  private[marcel] case EffectAttemptFailed(
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      error: String,
      finishedAt: Instant,
      retryAt: Option[Instant],
      outcomeUnknown: Boolean,
      knownError: Option[Json] = None,
      carrierClose: Option[CarrierClose] = None
  ) extends EventDraft, EffectAttemptClosingDraft
  private[marcel] case EffectDispatchFailed(
      trackedEffectId: RefTo[TrackedEffect],
      reason: String,
      failedAt: Instant,
      knownError: Option[Json] = None
  ) extends EventDraft, EffectLifecycleDraft
  private[marcel] case EffectNeedsManualReconciliation(
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      parkReason: ManualParkReason,
      reason: String,
      detectedAt: Instant,
      carrierClose: Option[CarrierClose] = None
  ) extends EventDraft, EffectAttemptClosingDraft
  private[marcel] case EffectReconciliationResolved(
      trackedEffectId: RefTo[TrackedEffect],
      resolution: EffectReconciliationResolution,
      explanation: String,
      resolvedBy: RefTo[User],
      resolvedAt: Instant,
      isParkRepairSuperseded: Boolean = false
  ) extends EventDraft, EffectLifecycleDraft
  private[marcel] case EffectAutoReconciliationStarted(
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      start: AutoReconciliationStart,
      reason: String,
      startedAt: Instant,
      carrierClose: Option[CarrierClose] = None
  ) extends EventDraft, EffectAttemptClosingDraft
  private[marcel] case EffectReconciled(
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      finding: ReconciliationFinding,
      reconciledAt: Instant,
      carrierClose: Option[CarrierClose] = None
  ) extends EventDraft, EffectAttemptClosingDraft
  private[marcel] case JobAttempted(
      trackedJobId: RefTo[TrackedJob],
      attemptNumber: Int,
      workerId: Option[String],
      startedAt: Instant,
      leaseUntil: Option[Instant]
  )
  private[marcel] case JobMaterialized(
      trackedJobId: RefTo[TrackedJob],
      preparedPayload: Json,
      preparedVersion: Int,
      schemaFingerprint: String,
      payloadFingerprint: String,
      materializedAt: Instant
  )
  private[marcel] case JobSkipped(
      trackedJobId: RefTo[TrackedJob],
      reason: String,
      skippedAt: Instant
  )
  private[marcel] case JobSucceeded(
      trackedJobId: RefTo[TrackedJob],
      attemptNumber: Int,
      finishedAt: Instant
  )
  private[marcel] case JobFailed(
      trackedJobId: RefTo[TrackedJob],
      attemptNumber: Int,
      error: String,
      finishedAt: Instant,
      retryAt: Option[Instant]
  )
  private[marcel] case JobCancelled(
      trackedJobId: RefTo[TrackedJob],
      reason: String,
      cancelledAt: Instant
  )

object EventDraft:
  private[marcel] def containsInternal(draft: EventDraft): Boolean =
    draft match
      case _: EffectLifecycleDraft | _: EventDraft.JobAttempted | _: EventDraft.JobMaterialized |
          _: EventDraft.JobSkipped | _: EventDraft.JobSucceeded | _: EventDraft.JobFailed |
          _: EventDraft.JobCancelled =>
        true
      case EventDraft.DelayedEmission(drafts, _, _, _) =>
        drafts.exists(containsInternal)
      case EventDraft.DelayedEmissionAfter(drafts, _, _, _) =>
        drafts.exists(containsInternal)
      case EventDraft.CronScheduled(drafts, _, _, _, _, _) =>
        drafts.exists(containsInternal)
      case EventDraft.CronScheduledAfter(drafts, _, _, _, _, _) =>
        drafts.exists(containsInternal)
      case _ =>
        false

  private[marcel] def containsInternal(drafts: List[EventDraft]): Boolean =
    drafts.exists(containsInternal)

  /** Typed entry for `EntityCreated`. The target entity `A` is given explicitly; the input shape
    * `B` is inferred from the value. The macro validates at compile time that `B`'s fields exactly
    * match `A`'s non-framework fields (id/createdAt/updatedAt are framework-managed and excluded).
    * The runtime mints the id and timestamps.
    *
    * Returns a `Created[A]` — both the `EventDraft.EntityCreated` and a preview value of the entity
    * as it will exist post-append. Common usage patterns:
    *
    * {{{
    * // Only the draft (most common): destructure and take `.draft`.
    * val Created(_, draft) = EventDraft.createEntity[Project](NewProject(...))
    *
    * // Need the entity too (find-or-create): destructure and use both.
    * val Created(project, projectDraft) = EventDraft.createEntity[Project](NewProject(...))
    * val taskDraft = EventDraft.createEntity[Task](NewTask(projectId = project.id)).draft
    * }}}
    *
    * The preview's `entity.id` is a tempid; `substituteTempids` resolves it to a real UUIDv7 before
    * persistence. Pass `project.id` to a sibling draft in the same batch and substitution links the
    * two — the framework guarantees the parent and child end up referencing the same minted ref.
    *
    * Returns a builder so `[A]` can be specified alone and `[B]` inferred from the value at
    * `apply`. Scala 3's overload-resolution can't take just one of two type params on a single
    * call; the builder gives that ergonomics.
    */
  def createEntity[A]: CreateEntityBuilder[A] = new CreateEntityBuilder[A]

  final class CreateEntityBuilder[A]:
    inline def apply[B](value: B): Created[A] =
      ${ EventDraftMacro.createEntityImpl[A, B]('value, '{ None }) }
    inline def apply[B](value: B, refOverride: Option[RefTarget[A]]): Created[A] =
      ${ EventDraftMacro.createEntityImpl[A, B]('value, 'refOverride) }
    inline def validated[B](value: B): Either[List[ValidationError], Created[A]] =
      ${ EventDraftMacro.createEntityValidatedImpl[A, B]('value, '{ None }) }
    inline def validated[B](
        value: B,
        refOverride: Option[RefTarget[A]]
    ): Either[List[ValidationError], Created[A]] =
      ${ EventDraftMacro.createEntityValidatedImpl[A, B]('value, 'refOverride) }

  /** One `FieldUpdated` carrying only the fields `patch` sets or clears. The writer rejects it with
    * `MISSING_REF` when the row no longer exists.
    */
  def updateEntity[S](patch: Patch[S]): EventDraft =
    FieldUpdated(patch.schema.entityDef.name, patch.ref.toRef, patch.fields)

  /** Typed shorthand for `EntityDeleted`: target entity is implicit via `EntityDef[A]`, and the ref
    * is required to be `RefTo[A]` — passing the wrong target's ref is a compile error.
    */
  inline def deleteEntity[A](ref: RefTo[A])(using ed: EntityDef[A]): EventDraft =
    EntityDeleted(ed.name, ref.toRef)

  def emitAt(draft: EventDraft, runAt: Instant): EventDraft =
    DelayedEmission(List(draft), runAt)

  def emitAt(drafts: List[EventDraft], runAt: Instant): EventDraft =
    DelayedEmission(drafts, runAt)

  def emitAfter(draft: EventDraft, delay: FiniteDuration): EventDraft =
    require(delay.toMillis > 0, "emitAfter delay must be positive")
    DelayedEmissionAfter(List(draft), delay.toMillis)

  def emitAfter(drafts: List[EventDraft], delay: FiniteDuration): EventDraft =
    require(delay.toMillis > 0, "emitAfter delay must be positive")
    DelayedEmissionAfter(drafts, delay.toMillis)

  private[marcel] def cron(
      drafts: List[EventDraft],
      firstRunAt: Instant,
      intervalMs: Long,
      remainingRuns: Option[Int] = None,
      groupKey: String = "",
      priority: Int = 0
  ): EventDraft =
    require(intervalMs > 0, "Cron interval must be positive")
    require(remainingRuns.forall(_ > 0), "Cron remainingRuns must be positive when provided")
    CronScheduled(drafts, firstRunAt, intervalMs, remainingRuns, groupKey, priority)

  private[marcel] def cronAfter(
      drafts: List[EventDraft],
      firstDelay: FiniteDuration,
      interval: FiniteDuration,
      remainingRuns: Option[Int] = None,
      groupKey: String = "",
      priority: Int = 0
  ): EventDraft =
    require(firstDelay.toMillis > 0, "Cron firstDelay must be positive")
    require(interval.toMillis > 0, "Cron interval must be positive")
    require(remainingRuns.forall(_ > 0), "Cron remainingRuns must be positive when provided")
    CronScheduledAfter(
      drafts,
      firstDelay.toMillis,
      interval.toMillis,
      remainingRuns,
      groupKey,
      priority
    )

object Cron:
  private val MinInterval: FiniteDuration = 1.minute

  def every(
      interval: FiniteDuration,
      remainingRuns: Option[Int] = None,
      groupKey: String = "",
      priority: Int = 0
  )(
      drafts: EventDraft*
  ): EventDraft =
    require(
      interval >= MinInterval,
      "cron interval must be >= 1 minute — if you are polling for a known instant, schedule it once with EventDraft.emitAt instead (see the scheduling skill)"
    )
    require(remainingRuns.forall(_ > 0), "Cron remainingRuns must be positive when provided")
    EventDraft.CronScheduledAfter(
      drafts.toList,
      firstDelayMs = interval.toMillis,
      intervalMs = interval.toMillis,
      remainingRuns = remainingRuns,
      groupKey = groupKey,
      priority = priority
    )

  def startingAfter(
      firstDelay: FiniteDuration,
      every: FiniteDuration,
      remainingRuns: Option[Int] = None,
      groupKey: String = "",
      priority: Int = 0
  )(drafts: EventDraft*): EventDraft =
    require(firstDelay.toMillis > 0, "Cron firstDelay must be positive")
    require(
      every >= MinInterval,
      "cron interval must be >= 1 minute — if you are polling for a known instant, schedule it once with EventDraft.emitAt instead (see the scheduling skill)"
    )
    require(remainingRuns.forall(_ > 0), "Cron remainingRuns must be positive when provided")
    EventDraft.CronScheduledAfter(
      drafts.toList,
      firstDelayMs = firstDelay.toMillis,
      intervalMs = every.toMillis,
      remainingRuns = remainingRuns,
      groupKey = groupKey,
      priority = priority
    )

object BuiltInJobTypes:
  val EffectExecution: String = "__marcel.EffectExecution"
  val EffectReconciliation: String = "__marcel.EffectReconciliation"
  val EventHandling: String = "__marcel.EventHandling"
  val DelayedEmission: String = "__marcel.DelayedEmission"
  val CronExecution: String = "__marcel.CronExecution"
  val TemporalRuleExecution: String = "__marcel.TemporalRuleExecution"
  val All: Set[String] = Set(
    EffectExecution,
    EffectReconciliation,
    EventHandling,
    DelayedEmission,
    CronExecution,
    TemporalRuleExecution
  )

// Every Event case that changes a TrackedEffect after its request extends it.
private[marcel] sealed trait EffectLifecycleEvent:
  def trackedEffectId: RefTo[TrackedEffect]

enum Event:
  case EntityCreated(
      eventEnvelope: EventEnvelope,
      entity: EntityName,
      ref: Ref,
      data: Map[String, Json],
      version: Version
  )
  case FieldUpdated(
      eventEnvelope: EventEnvelope,
      entity: EntityName,
      ref: Ref,
      data: Map[String, Json],
      version: Version,
      /** Name of the declared workflow transition this update performed, when the write came from a
        * transition command. Makes "who approved, when" a log query instead of bespoke logging.
        */
      transition: Option[String] = None
  )
  case EntityDeleted(eventEnvelope: EventEnvelope, entity: EntityName, ref: Ref, version: Version)
  case CommandInvoked(
      eventEnvelope: EventEnvelope,
      name: CommandName,
      args: Map[String, Json],
      actor: Option[RefTo[User]],
      clientReqId: ClientReqId,
      private[marcel] val compared: Option[ComparedArguments] = None
  )
  case CommandRejected(
      eventEnvelope: EventEnvelope,
      name: CommandName,
      args: Map[String, Json],
      actor: Option[RefTo[User]],
      errors: List[OperationError],
      clientReqId: ClientReqId
  )

  /** Scopes granted to a user. Carries the delta (not the whole set) so intent survives in the log
    * — projection unions into `User.scopes`. Emitted only via the `ScopeGrant` capability or
    * migration/system paths; the writer validates registry membership and the app's declared
    * `userScopesGrantedBy` rule on every append.
    */
  case UserScopesGranted(
      eventEnvelope: EventEnvelope,
      userId: RefTo[User],
      scopes: Set[PermissionScope]
  )

  /** Scopes revoked from a user — delta semantics, projection diffs `User.scopes`. */
  case UserScopesRevoked(
      eventEnvelope: EventEnvelope,
      userId: RefTo[User],
      scopes: Set[PermissionScope]
  )

  /** Persisted form of an async effect intent. Created by the runtime when an
    * `EventDraft.EffectRequested` flows through `append` — the runtime mints `trackedEffectId`,
    * derives the optional provider key from the declared delivery mode, and copies the
    * effectType/payload/context off the draft. Projection creates a corresponding `TrackedEffect`
    * row with status=Queued.
    */
  case EffectRequested(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      effectType: String,
      deliveryMode: EffectDeliveryMode,
      providerIdempotencyKey: Option[String],
      payload: Json,
      context: List[Ref],
      principal: JobPrincipal,
      dataMode: PersistedAsyncDataMode = PersistedAsyncDataMode.CapturedAtRequest,
      /** Copied off the draft: `Some(t)` means the command route holds the HTTP response until this
        * effect is terminal or `t` ms elapse. Request-scoped UX metadata; harmless in the log and
        * useful in the effect trace.
        */
      awaitedForMs: Option[Long] = None
  )

  case EffectMaterialized(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      preparedPayload: Json,
      preparedVersion: Int,
      schemaFingerprint: String,
      payloadFingerprint: String,
      materializedAt: Instant
  ) extends Event, EffectLifecycleEvent

  case EffectSkipped(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      reason: String,
      skippedAt: Instant
  ) extends Event, EffectLifecycleEvent

  case AppEventProduced(
      eventEnvelope: EventEnvelope,
      eventType: String,
      payload: Json,
      context: List[Ref]
  )

  /** Worker claimed the effect and is about to call the handler. Appends a new `EffectAttempt` row
    * to `TrackedEffect.attempts` with `outcome = None`, sets status=Attempting. If the process
    * crashes between this event and the outcome event, the attempt stays open. Boot re-fires a
    * provider-idempotent attempt with its stable key, but parks an at-most-once attempt for
    * reconciliation without provider IO.
    */
  case EffectAttempted(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      executionJobId: RefTo[TrackedJob],
      executionAttemptNumber: Int,
      startedAt: Instant
  ) extends Event, EffectLifecycleEvent

  /** Worker's handler returned `Right(events)`. Closes the open attempt with `Succeeded`,
    * transitions status to terminal `Sent`. Returned domain events normally append in the same
    * worker transaction; if writer validation rejects them, a framework-only transaction pairs this
    * event with `EffectLocalCompletionRejected` instead. `carrierClose` names the carrier attempt
    * that produced the success. Live writes always name it; older logs may omit it and close the
    * carrier with a separate job event. `isParkRepairSuperseded` ends the repair mark of the park a
    * late success leaves; without it, the mark stays.
    */
  case EffectAttemptSucceeded(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      finishedAt: Instant,
      carrierClose: Option[CarrierClose] = None,
      isParkRepairSuperseded: Boolean = false
  ) extends Event, EffectLifecycleEvent

  /** The provider outcome is durably settled, but app-authored local completion or terminal
    * compensation drafts were rejected. This event is appended in the same transaction as the
    * framework lifecycle settlement and never changes the provider outcome. It is a durable repair
    * signal that does not schedule another provider call.
    */
  case EffectLocalCompletionRejected(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      reason: String,
      rejectedAt: Instant
  ) extends Event, EffectLifecycleEvent

  /** `knownError` is the known error that ended the attempt, encoded with the effect's error codec;
    * absent for every other failure. `carrierClose` names the carrier attempt that produced a
    * terminal failure, or the carrier attempt lost with its ended carrier. A retry under an active
    * carrier names none.
    */
  case EffectAttemptFailed(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      error: String,
      finishedAt: Instant,
      retryAt: Option[Instant],
      outcomeUnknown: Boolean,
      knownError: Option[Json] = None,
      carrierClose: Option[CarrierClose] = None
  ) extends Event, EffectLifecycleEvent

  /** Dispatch was rejected before Marcel opened a provider attempt, for example because the
    * effect's preserved causal actor was deleted or disabled, or `prepare` failed with a known
    * error. Moves the effect directly to terminal `Failed` without fabricating provider-attempt
    * history.
    */
  case EffectDispatchFailed(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      reason: String,
      failedAt: Instant,
      knownError: Option[Json] = None
  ) extends Event, EffectLifecycleEvent

  /** An attempt may have reached the provider, so the effect must not be blindly re-fired. Closes
    * the open `attemptNumber` as unknown, follows that attempt's failure in the same batch, or
    * parks a queued or retrying effect after an earlier attempt's unknown outcome. `carrierClose`
    * names the carrier attempt that parked it.
    */
  case EffectNeedsManualReconciliation(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      parkReason: ManualParkReason,
      reason: String,
      detectedAt: Instant,
      carrierClose: Option[CarrierClose] = None
  ) extends Event, EffectLifecycleEvent

  /** Append-only operator decision resolving a parked ambiguous outcome. `isParkRepairSuperseded`
    * ends the park's repair mark; without it, the mark stays.
    */
  case EffectReconciliationResolved(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      resolution: EffectReconciliationResolution,
      explanation: String,
      resolvedBy: RefTo[User],
      resolvedAt: Instant,
      isParkRepairSuperseded: Boolean = false
  ) extends Event, EffectLifecycleEvent

  /** The effect is `AutoReconciling` its unknown attempt `attemptNumber`. Its writer must request
    * the reconciliation job in the same batch.
    */
  case EffectAutoReconciliationStarted(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      start: AutoReconciliationStart,
      reason: String,
      startedAt: Instant,
      carrierClose: Option[CarrierClose] = None
  ) extends Event, EffectLifecycleEvent

  case EffectReconciled(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      finding: ReconciliationFinding,
      reconciledAt: Instant,
      carrierClose: Option[CarrierClose] = None
  ) extends Event, EffectLifecycleEvent

  case JobRequested(
      eventEnvelope: EventEnvelope,
      trackedJobId: RefTo[TrackedJob],
      jobType: String,
      payload: Json,
      context: List[Ref],
      runAt: Instant,
      groupKey: String,
      priority: Int,
      principal: JobPrincipal,
      dataMode: PersistedAsyncDataMode = PersistedAsyncDataMode.CapturedAtRequest,
      originalJobId: Option[RefTo[TrackedJob]] = None
  )
  case JobMaterialized(
      eventEnvelope: EventEnvelope,
      trackedJobId: RefTo[TrackedJob],
      preparedPayload: Json,
      preparedVersion: Int,
      schemaFingerprint: String,
      payloadFingerprint: String,
      materializedAt: Instant
  )
  case JobSkipped(
      eventEnvelope: EventEnvelope,
      trackedJobId: RefTo[TrackedJob],
      reason: String,
      skippedAt: Instant
  )
  case JobAttempted(
      eventEnvelope: EventEnvelope,
      trackedJobId: RefTo[TrackedJob],
      attemptNumber: Int,
      workerId: Option[String],
      startedAt: Instant,
      leaseUntil: Option[Instant]
  )
  case JobLeaseRenewed(
      eventEnvelope: EventEnvelope,
      trackedJobId: RefTo[TrackedJob],
      attemptNumber: Int,
      workerId: String,
      previousLeaseUntil: Instant,
      renewedAt: Instant,
      leaseUntil: Instant
  )
  case JobSucceeded(
      eventEnvelope: EventEnvelope,
      trackedJobId: RefTo[TrackedJob],
      attemptNumber: Int,
      finishedAt: Instant
  )
  case JobFailed(
      eventEnvelope: EventEnvelope,
      trackedJobId: RefTo[TrackedJob],
      attemptNumber: Int,
      error: String,
      finishedAt: Instant,
      retryAt: Option[Instant]
  )
  case JobCancelled(
      eventEnvelope: EventEnvelope,
      trackedJobId: RefTo[TrackedJob],
      reason: String,
      cancelledAt: Instant
  )

object Event:
  extension (event: Event)
    // complexity-allow: one flat case per Event variant.
    def envelope: EventEnvelope = event match
      case EntityCreated(eventEnvelope, _, _, _, _) => eventEnvelope
      case FieldUpdated(eventEnvelope, _, _, _, _, _) => eventEnvelope
      case EntityDeleted(eventEnvelope, _, _, _) => eventEnvelope
      case CommandInvoked(eventEnvelope, _, _, _, _, _) => eventEnvelope
      case CommandRejected(eventEnvelope, _, _, _, _, _) => eventEnvelope
      case UserScopesGranted(eventEnvelope, _, _) => eventEnvelope
      case UserScopesRevoked(eventEnvelope, _, _) => eventEnvelope
      case EffectRequested(eventEnvelope, _, _, _, _, _, _, _, _, _) => eventEnvelope
      case EffectMaterialized(eventEnvelope, _, _, _, _, _, _) => eventEnvelope
      case EffectSkipped(eventEnvelope, _, _, _) => eventEnvelope
      case AppEventProduced(eventEnvelope, _, _, _) => eventEnvelope
      case EffectAttempted(eventEnvelope, _, _, _, _, _) => eventEnvelope
      case EffectAttemptSucceeded(eventEnvelope, _, _, _, _, _) => eventEnvelope
      case EffectLocalCompletionRejected(eventEnvelope, _, _, _, _) => eventEnvelope
      case EffectAttemptFailed(eventEnvelope, _, _, _, _, _, _, _, _) => eventEnvelope
      case EffectDispatchFailed(eventEnvelope, _, _, _, _) => eventEnvelope
      case EffectNeedsManualReconciliation(eventEnvelope, _, _, _, _, _, _) => eventEnvelope
      case EffectReconciliationResolved(eventEnvelope, _, _, _, _, _, _) => eventEnvelope
      case EffectAutoReconciliationStarted(eventEnvelope, _, _, _, _, _, _) => eventEnvelope
      case EffectReconciled(eventEnvelope, _, _, _, _, _) => eventEnvelope
      case JobRequested(eventEnvelope, _, _, _, _, _, _, _, _, _, _) => eventEnvelope
      case JobMaterialized(eventEnvelope, _, _, _, _, _, _) => eventEnvelope
      case JobSkipped(eventEnvelope, _, _, _) => eventEnvelope
      case JobAttempted(eventEnvelope, _, _, _, _, _) => eventEnvelope
      case JobLeaseRenewed(eventEnvelope, _, _, _, _, _, _) => eventEnvelope
      case JobSucceeded(eventEnvelope, _, _, _) => eventEnvelope
      case JobFailed(eventEnvelope, _, _, _, _, _) => eventEnvelope
      case JobCancelled(eventEnvelope, _, _, _) => eventEnvelope
    // complexity-allow: one flat case per Event variant.
    def refOf: Ref = event match
      case EntityCreated(_, _, r, _, _) => r
      case FieldUpdated(_, _, r, _, _, _) => r
      case EntityDeleted(_, _, r, _) => r
      case CommandInvoked(eventEnvelope, _, _, _, _, _) => Ref(eventEnvelope.id.value)
      case CommandRejected(eventEnvelope, _, _, _, _, _) => Ref(eventEnvelope.id.value)
      case UserScopesGranted(_, userId, _) => userId.toRef
      case UserScopesRevoked(_, userId, _) => userId.toRef
      // Effect-lifecycle events all point at the same TrackedEffect row.
      case EffectRequested(_, teId, _, _, _, _, _, _, _, _) => teId.toRef
      case EffectMaterialized(_, teId, _, _, _, _, _) => teId.toRef
      case EffectSkipped(_, teId, _, _) => teId.toRef
      case AppEventProduced(eventEnvelope, _, _, _) => Ref(eventEnvelope.id.value)
      case EffectAttempted(_, teId, _, _, _, _) => teId.toRef
      case EffectAttemptSucceeded(_, teId, _, _, _, _) => teId.toRef
      case EffectLocalCompletionRejected(_, teId, _, _, _) => teId.toRef
      case EffectAttemptFailed(_, teId, _, _, _, _, _, _, _) => teId.toRef
      case EffectDispatchFailed(_, teId, _, _, _) => teId.toRef
      case EffectNeedsManualReconciliation(_, teId, _, _, _, _, _) => teId.toRef
      case EffectReconciliationResolved(_, teId, _, _, _, _, _) => teId.toRef
      case EffectAutoReconciliationStarted(_, teId, _, _, _, _, _) => teId.toRef
      case EffectReconciled(_, teId, _, _, _, _) => teId.toRef
      case JobRequested(_, jobId, _, _, _, _, _, _, _, _, _) => jobId.toRef
      case JobMaterialized(_, jobId, _, _, _, _, _) => jobId.toRef
      case JobSkipped(_, jobId, _, _) => jobId.toRef
      case JobAttempted(_, jobId, _, _, _, _) => jobId.toRef
      case JobLeaseRenewed(_, jobId, _, _, _, _, _) => jobId.toRef
      case JobSucceeded(_, jobId, _, _) => jobId.toRef
      case JobFailed(_, jobId, _, _, _, _) => jobId.toRef
      case JobCancelled(_, jobId, _, _) => jobId.toRef

/** Referential-integrity policy for a single ref field. Applied at write time: when the runtime
  * sees an `EntityDeleted` for the *target* of a ref, this policy decides what happens to the
  * referrers (entities holding the ref).
  *
  *   - `Cascade` — referrers are deleted in the same batch (recursively).
  *   - `Restrict` — the batch is rejected with `OperationError.Reference(FrameworkErrors.RefsExist,
  *     ...)`.
  *   - `Nullify` — the ref field on each referrer is set to JSON null (the domain `None` for an
  *     `Option[RefTo[T]]`). Only valid on optional refs; the macro rejects `Nullify` on a required
  *     `RefTo[T]` at compile time.
  *
  * Defaults are inferred from field optionality by the `MarcelEntity` macro: required refs default
  * to `Restrict` (safe — matches SQL FK default); optional refs default to `Nullify` (the type
  * already admits absence). Override per-field with the class-level annotation
  * `@onDelete("fieldName", OnDelete.Cascade)`.
  *
  * The hand-built `FieldDef.Ref(...)` constructor default is `Restrict` for safety; the macro never
  * relies on this default and always passes the inferred policy explicitly.
  *
  * Naming: spelled `OnDeleteRule` (not `OnDelete`) so it doesn't collide on case-insensitive
  * filesystems with the annotation class `onDelete` (which is what users write at the use site).
  */
enum OnDeleteRule:
  case Cascade, Restrict, Nullify

object OnDeleteRule:
  private[marcel] def defaultFor(required: Boolean): OnDeleteRule =
    if required then Restrict else Nullify

  private[marcel] def wireName(rule: OnDeleteRule): String = rule match
    case Cascade => "cascade"
    case Restrict => "restrict"
    case Nullify => "nullify"

  given io.circe.Encoder[OnDeleteRule] = io.circe.Encoder[String].contramap(wireName)

  given io.circe.Decoder[OnDeleteRule] = io.circe
    .Decoder[String]
    .emap(raw =>
      values
        .find(wireName(_) == raw)
        .toRight(s"unknown OnDeleteRule: '$raw' (expected cascade|restrict|nullify)")
    )

/** Whether a numeric field holds only whole numbers, as `Int` and `Long` do. */
enum NumberKind:
  case Integer, Decimal

/** An interval kind stores its type's `{"start", "end"}` wire form; the writer rejects what that
  * type's decoder rejects, such as an end that is not after the start.
  */
enum FieldDef:
  /** Whether a stored record must carry a non-null value for the field. */
  def required: Boolean

  // complexity-allow: keep one case per FieldDef variant.
  /** What a record that lacks the field reads as; `None` when the field has no default. */
  def defaultValue: Option[io.circe.Json] = this match
    case Str(_, default) => default.map(_.asJson)
    case Num(_, _, default) => default.flatMap(io.circe.Json.fromDouble)
    case Bool(_, default) => default.map(_.asJson)
    case DateOnly(_, default) => default.map(_.asJson)
    case DateTime(_, default) => default.map(_.asJson)
    case Money(_, _, default) => default.map(_.asJson)
    case Duration(_, default) => default.map(_.asJson)
    case DateTimeInterval(_, default) => default.map(_.asJson)
    case DateInterval(_, _, default) => default.map(_.asJson)
    case MonthInterval(_, _, default) => default.map(_.asJson)
    case TimeOfDayInterval(_, default) => default.map(_.asJson)
    case Enum(_, _, _, default) => default.map(_.asJson)
    case Ref(_, _, _) | File(_) | Json(_) => None

  case Str(required: Boolean, default: Option[String] = None)
  case Num(required: Boolean, kind: NumberKind, default: Option[Double] = None)
  case Bool(required: Boolean, default: Option[Boolean] = None)
  case DateOnly(required: Boolean, default: Option[String] = None)
  case DateTime(required: Boolean, default: Option[Long] = None)
  case Money(required: Boolean, currency: String, default: Option[Long] = None)

  /** Whole milliseconds; the unit a person reads it in belongs to the page. */
  case Duration(required: Boolean, default: Option[Long] = None)

  case DateTimeInterval(required: Boolean, default: Option[marcel.values.DateTimeInterval] = None)

  /** `end` is the end a person names, which the field's Scala type fixes. */
  case DateInterval(
      required: Boolean,
      end: IntervalEnd,
      default: Option[marcel.values.DateInterval] = None
  )

  case MonthInterval(
      required: Boolean,
      end: IntervalEnd,
      default: Option[marcel.values.MonthInterval] = None
  )
  case TimeOfDayInterval(required: Boolean, default: Option[marcel.values.TimeOfDayInterval] = None)

  /** `enumName` is the Scala enum's SIMPLE type name (`"BookingStatus"`). It is what schema-driven
    * form rendering needs to look up translated option labels (`enums.<enumName>.<case>` in the
    * translation catalog) instead of showing raw case names.
    */
  case Enum(
      required: Boolean,
      enumName: EnumName,
      values: List[String],
      default: Option[String] = None
  )
  case Ref(required: Boolean, entity: EntityName, onDelete: OnDeleteRule = OnDeleteRule.Restrict)

  /** A `StoredFileRef` field; its JSON is the file's storage key as a string. */
  case File(required: Boolean)

  /** Escape hatch for nested/structured data the framework doesn't model structurally — case-class
    * payloads, sealed-trait sum types with associated data, lists of nested values, raw JSON blobs.
    * Storage is opaque to the writer: any non-null `Json` value passes type-check. The case class's
    * `derives MarcelCodec` (or other circe codec) does the round-trip; missing fields surface at
    * decode time, not at write time.
    *
    * The `MarcelEntity` macro emits this as a fallback when the field's Scala type doesn't match
    * any structural variant above AND has `Encoder[T]`/`Decoder[T]` in scope. Means apps get nested
    * data "for free" by writing the case class normally — no explicit `FieldDef.Json` mention at
    * the use site.
    *
    * Tradeoffs vs the structural variants:
    *   - No schema-level migration support (`addField` / `renameField` on a JSON-typed field's
    *     internals doesn't exist; the case class itself moves as a whole on `removeField` /
    *     `renameField`).
    *   - No defaults (Json has no useful zero — `null` is the absence signal already).
    *   - No write-time validation beyond "is some JSON value present"; payload shape errors only
    *     surface at decode time. Acceptable for framework-internal use (e.g.
    *     `TrackedEffect.payload` holding heterogeneous effect-request payloads); app authors should
    *     prefer structural variants when the schema is regular.
    *   - Not indexable by query extensions (`db.find(_.field.contains(...))` won't see inside).
    */
  case Json(required: Boolean)

/** Schema definition for a single entity, type-parametrized over the Scala case class that models
  * the entity's data. Carries the circe `Decoder[A]` / `Encoder[A]` so query methods can move
  * between JSON storage and typed values without callers re-supplying a decoder.
  *
  * Not a case class because the `using` parameter list (decoder/encoder) breaks structural equality
  * — circe codecs aren't sensibly comparable. The class form keeps EntityDef[A] usable as an opaque
  * "schema handle" that can be passed to `db.all(ed)`, `db.find(ed, ref)`, etc.
  *
  * The entity's CURRENT version (for stamping on writes and driving lazy migration on read) is NOT
  * carried here — it lives in `MigrationRegistry`, derived from the count of evolutions targeting
  * the entity. Keeps `derives MarcelEntity` ignorant of versioning.
  */
/** Names of the three framework-managed fields on a derived entity. Always present on entities
  * built via `derives MarcelEntity` — the macro validates the case class declares them. `None` on
  * raw `EntityDef[Json]` constructed manually (test fixtures, dynamic admin paths).
  *
  * The values at these fields are NOT user data — the runtime overwrites them at every write:
  *   - `id` is set to the event envelope's ref;
  *   - `createdAt` is set on EntityCreated and frozen forever after;
  *   - `updatedAt` is bumped on every EntityCreated and FieldUpdated.
  */
final case class FrameworkFieldNames(id: String, createdAt: String, updatedAt: String)

/** A composite uniqueness constraint on an entity: the listed `fields` must be jointly unique
  * across all instances of the entity. Single-field uniqueness is `UniqueKey(List(field))`.
  *
  * Postgres-default NULL semantics: a row where any field of the key is missing or null is skipped
  * from the uniqueness check (so multiple absent rows do not collide).
  *
  * `normalized = true` folds string values before comparison (trim + lowercase), so `"Bob@x.com "`
  * and `"bob@x.com"` collide. Normalization affects only the conflict check — the stored value
  * keeps its original casing. Declared via `@uniqueKeysNormalized(...)`. Both kinds compare the
  * value that the app reads: `"Bob@x.com"` in the log of an `Email` is `"bob@x.com"`.
  */
final case class UniqueKey(fields: List[String], normalized: Boolean = false)

final class EntityDef[A](
    val name: EntityName,
    val fields: Map[String, FieldDef],
    val frameworkFields: Option[FrameworkFieldNames] = None,
    val uniqueness: List[UniqueKey] = Nil,
    val fieldConstraints: Map[String, List[FieldConstraint]] = Map.empty,
    /** System entities are framework-owned. They're hidden from admin UIs and command handlers
      * cannot emit events touching them — only internal framework paths can (e.g. boot-time
      * migration runner). Default `false`; set via the `@systemEntity` annotation on a
      * `derives MarcelEntity` case class.
      */
    val system: Boolean = false,
    val validator: MarcelValidator[A] = MarcelValidator.none[A],
    /** Lifecycle state machine for this entity's enum status field, if the companion declares a
      * `given Transitions[A, Status]`. The writer enforces edge legality, terminal freeze, and
      * initial state on every write path that touches the field.
      */
    val workflow: Option[WorkflowDef] = None,
    /** The typed counterpart of `workflow` — same state machine, but carrying the per-transition
      * `AccessRule`s and guards (which the string-level `WorkflowDef` cannot). Handlers that opt in
      * consume its specs (`<Entity>.<transition>.command`); the UI derives enabled-action buttons.
      * `None` when the EntityDef was built by hand (tests, dynamic admin paths) even if `workflow`
      * is set — the writer only needs `workflow`.
      */
    val transitionsTyped: Option[Transitions[A, ?]] = None,
    /** Name of the entity's `@ownedBy` owner field, when declared. The field is framework-managed
      * (stamped from the txn actor on create, immutable via update paths) and anchors the
      * `WriteRule.ownedBy` row-level write authorization. `None` for entities without ownership.
      */
    val ownership: Option[String] = None,
    /** True for `@unbounded` entities: the client never holds the full collection — rows hydrate
      * slice-by-slice over the WS, `GET /__marcel/db` snapshots exclude the entity, and the client
      * `TypedDb` API is narrowed to slice accessors. Server-side reads are unaffected.
      */
    val unbounded: Boolean = false,
    /** True for `@ephemeral` entities: live-only state that flows through the projection +
      * broadcast + ReadPolicy exactly like a normal entity, but whose events are NEVER appended to
      * the durable log. The in-memory projection holds the current rows (queries read it, never the
      * log), so it is lost on every restart/reload/hibernation — that is the contract. The runtime
      * skips `writer.append` for events touching ephemeral entities (and for the `CommandInvoked`
      * bookkeeping of a command that only touches ephemeral entities), and ephemeral-only commits
      * do not advance the durable cursor. Set via the `@ephemeral` annotation; a durable entity may
      * NOT hold a `RefTo` to an ephemeral one (compile error — the ref would dangle after restart).
      */
    val ephemeral: Boolean = false,
    recordPolicy0: Option[EntityRecordPolicy] = None,
    /** The class whose code names these codecs; None for a definition made by hand. */
    private[marcel] val definedIn: Option[Class[?]] = None
)(using val decoder: io.circe.Decoder[A], val encoder: io.circe.Encoder[A]):

  @publicInBinary private[marcel] def derivedIn(definer: Class[?]): EntityDef[A] =
    copy(definedIn = Some(definer))

  private def copy(
      fields: Map[String, FieldDef] = this.fields,
      recordPolicy: EntityRecordPolicy = this.recordPolicy,
      definedIn: Option[Class[?]] = this.definedIn
  ): EntityDef[A] =
    new EntityDef[A](
      name = name,
      fields = fields,
      frameworkFields = frameworkFields,
      uniqueness = uniqueness,
      fieldConstraints = fieldConstraints,
      system = system,
      validator = validator,
      workflow = workflow,
      transitionsTyped = transitionsTyped,
      ownership = ownership,
      unbounded = unbounded,
      ephemeral = ephemeral,
      recordPolicy0 = Some(recordPolicy),
      definedIn = definedIn
    )

  private[marcel] def isReference(field: String): Boolean = fields.get(field).exists {
    case _: FieldDef.Ref => true
    case _ => false
  }

  val recordPolicy: EntityRecordPolicy =
    recordPolicy0.getOrElse(EntityRecordPolicy.currentState(name, durable = !ephemeral))

  def withRecordPolicy(policy: EntityRecordPolicy): EntityDef[A] =
    require(
      policy.entity == name,
      s"record policy for ${policy.entity.value} applied to ${name.value}"
    )
    require(
      policy.durable == !ephemeral,
      s"record policy durability for ${name.value} does not match compiled entity: " +
        s"contract durable=${policy.durable}, code ephemeral=$ephemeral"
    )
    val referencePolicies = policy.references.map(value => value.field -> value).toMap
    val effectiveFields = fields.map { case (fieldName, field) =>
      val effective = (field, referencePolicies.get(fieldName)) match
        case (FieldDef.Ref(required, target, _), Some(reference)) =>
          FieldDef.Ref(required, target, reference.onDelete)
        case _ => field
      fieldName -> effective
    }
    copy(fields = effectiveFields, recordPolicy = policy)

object EntityDef:
  def apply[A](
      name: EntityName,
      fields: Map[String, FieldDef],
      frameworkFields: Option[FrameworkFieldNames] = None,
      uniqueness: List[UniqueKey] = Nil,
      fieldConstraints: Map[String, List[FieldConstraint]] = Map.empty,
      system: Boolean = false,
      validator: MarcelValidator[A] = MarcelValidator.none[A],
      workflow: Option[WorkflowDef] = None,
      transitionsTyped: Option[Transitions[A, ?]] = None,
      ownership: Option[String] = None,
      unbounded: Boolean = false,
      ephemeral: Boolean = false,
      recordPolicy: Option[EntityRecordPolicy] = None
  )(using io.circe.Decoder[A], io.circe.Encoder[A]): EntityDef[A] =
    new EntityDef[A](
      name,
      fields,
      frameworkFields,
      uniqueness,
      fieldConstraints,
      system,
      validator,
      workflow,
      transitionsTyped,
      ownership,
      unbounded,
      ephemeral,
      recordPolicy
    )

  /** Apps with `derives MarcelEntity` automatically get `given EntityDef[A]` in scope via this
    * inline given. Lets `EventDraft.createEntity(value)` and friends resolve the entity definition
    * without an explicit using clause at the call site.
    *
    * Lives in EntityDef's companion (not MarcelEntity's) because Scala 3 implicit search for
    * `EntityDef[A]` looks at EntityDef's companion — not MarcelEntity's. Apps that construct
    * EntityDef manually still provide their own given as needed.
    */
  inline given derivedFromMarcelEntity[A](using m: MarcelEntity[A]): EntityDef[A] = m.entityDef

type EntityInstance = Map[String, Json]

/** Entity rows keyed by entity name and ref.
  *
  * `RawDb` is the full projected database in this same shape. Other contracts, such as
  * `DbPatch.upserts`, use `DbRows` when they carry only a partial slice of rows.
  */
type DbRows = Map[EntityName, Map[Ref, EntityInstance]]

/** Raw, schema-agnostic projection: nested maps keyed by entity name and ref. The actual JSONL log
  * projects into this shape; the framework's storage / projection / writer / lens all operate on
  * `RawDb` because they don't (and can't) know any specific app's Schema.
  *
  * App-author code rarely sees `RawDb` directly — handlers receive `TypedDb[Schema]` and queries
  * happen through `db.<label>` (e.g. `db.users.find(...)`) or `db.view[A]`. Reach for `RawDb` only
  * inside the framework or escape-hatch paths (e.g. inspecting all entities generically).
  */
type RawDb = DbRows

/** Structural marker placed on every case class derived via `MarcelEntity`. The framework macro
  * validates that every `derives MarcelEntity` case class also `extends Entity[Self]`, so framework
  * code can read `entity.id` generically (without going through the `MarcelEntity` typeclass) when
  * it only needs the entity's ref.
  *
  * The case class's own `id: RefTo[Self]` field structurally satisfies the trait's abstract `def
  * id` — no extra ceremony needed. Coexists with the `MarcelEntity[A]` typeclass (which carries the
  * full `EntityDef[A]` schema, codec, etc.); the trait is the cheap structural side, the typeclass
  * is the heavyweight schema side.
  */
trait Entity[Self]:
  def id: RefTo[Self]

/** Returned by `EventDraft.createEntity[A](value)` and `X.create(NewX(...))`. Bundles the
  * `EntityCreated` draft with a synthetic "preview" of the entity as it will exist post-append.
  *
  * The preview's framework fields are placeholders: `entity.id` is the tempid wrapped as `RefTo[A]`
  * (or the `refOverride` the caller passed); `createdAt`/`updatedAt` are
  * [[Created.PlaceholderTimestamp]] (`Instant.EPOCH`). The runtime stamps the real timestamps from
  * the event envelope at append. Don't read timestamps off `created.entity`; read "now" from
  * `ports.clock`.
  */
final case class Created[A](entity: A, draft: EventDraft)

object Created:
  /** Deterministic sentinel stamped on the preview's `createdAt`/`updatedAt`. Epoch on purpose: if
    * app code mistakenly persists a preview timestamp, it surfaces loudly as 1970 instead of a
    * plausible wall-clock value that silently bypasses `ports.clock`.
    */
  val PlaceholderTimestamp: Instant = Instant.EPOCH

  /** Deterministic sentinel stamped on the preview's `@ownedBy` owner field (the input shape cannot
    * carry the owner — the runtime stamps it from the txn actor at append; the optimistic client
    * stamps it from the logged-in viewer). Reading the owner off `created.entity` inside a handler
    * returns this sentinel — read the `actor` parameter instead. Deliberately impossible-looking so
    * an accidentally persisted preview owner surfaces loudly.
    */
  val PlaceholderOwnerId: String = "owner:placeholder"

/** Returned by `entity.update(transform)`. Bundles the patched entity (as it will exist post-write)
  * with the `FieldUpdated` draft holding only the changed fields. `entity.id` and
  * `entity.createdAt` are carried over from the input; `entity.updatedAt` is a placeholder — the
  * runtime stamps a fresh timestamp on append. Same caveat as `Created` for re-reading from `db`.
  */
final case class Updated[A](entity: A, draft: EventDraft)

/** Materialized entity row from `db.<view>.all` and friends: the typed `value`, its `ref`, and the
  * framework timestamps read off the underlying JSON instance. Distinct from the `Entity[Self]`
  * structural marker trait above — this is the record returned by query extensions, not a base type
  * for case classes.
  */
final case class EntityRecord[T](
    ref: Ref,
    value: T,
    createdAt: Instant = Instant.EPOCH,
    updatedAt: Instant = Instant.EPOCH
)

object EntityRecord:
  val CreatedAtField: String = "_createdAt"
  val UpdatedAtField: String = "_updatedAt"
  val frameworkFieldNames: Set[String] = Set(CreatedAtField, UpdatedAtField)

  extension [T](es: List[EntityRecord[T]])
    def byRef: Map[Ref, T] = es.map(e => e.ref -> e.value).toMap

final case class Commit(
    events: List[Event],
    before: RawDb,
    after: RawDb,
    baseCursor: EventId,
    cursor: EventId,
    private[marcel] val publication: Option[PublicationSpan] = None,
    private[marcel] val log: Option[CommittedLog] = None
):
  private[marcel] def beforeState: CommittedState = CommittedState(before, baseCursor, log)
  private[marcel] def afterState: CommittedState = CommittedState(after, cursor, log)
  private[marcel] def beforeDb: TypedDb[Any] = beforeState.db
  private[marcel] def afterDb: TypedDb[Any] = afterState.db

object Commit:
  private[marcel] def between(
      events: List[Event],
      before: CommittedState,
      after: CommittedState
  ): Commit =
    Commit(events, before.rows, after.rows, before.cursor, after.cursor, log = after.log)

abstract class MarcelError(val code: String, val message: String) extends RuntimeException(message)

object MarcelError:
  final case class Generic(override val code: String, override val message: String)
      extends MarcelError(code, message)

  given io.circe.Encoder[MarcelError] = io.circe.Encoder.instance { e =>
    Json.obj("code" -> Json.fromString(e.code), "message" -> Json.fromString(e.message))
  }

  given [E <: MarcelError]: io.circe.Encoder[E] =
    summon[io.circe.Encoder[MarcelError]].contramap(identity)

  given io.circe.Decoder[MarcelError] = io.circe.Decoder.instance { c =>
    for
      code <- c.get[String]("code")
      message <- c.get[String]("message")
    yield Generic(code, message)
  }

/** A structural rejection from the writer. The user-facing half is `userMessage`, a
  * locale-independent [[Message]]; the `String` handed to [[MarcelError]] is its English rendering,
  * which is what a log line and `getMessage` want.
  */
sealed abstract class WriterError(c: String, val userMessage: Message)
    extends MarcelError(c, Messages.source(userMessage))

object WriterError:
  final case class InvalidEffectLifecycle(ref: Ref, reason: String)
      extends WriterError(
        FrameworkErrors.InvalidEffectLifecycle,
        Message(FrameworkCopy.effectLifecycleInvalid, "ref" -> ref.value, "reason" -> reason)
      )

  final case class InvalidJobLifecycle(ref: Ref, reason: String)
      extends WriterError(
        FrameworkErrors.InvalidJobLifecycle,
        Message(FrameworkCopy.jobLifecycleInvalid, "ref" -> ref.value, "reason" -> reason)
      )

  case object EmptyEffectReconciliationExplanation
      extends WriterError(
        FrameworkErrors.EmptyEffectReconciliationExplanation,
        Message(FrameworkCopy.effectReconciliationExplanationEmpty)
      )

  final case class InvalidEffectReconciliationState(ref: Ref, state: String)
      extends WriterError(
        FrameworkErrors.EffectNotNeedsManualReconciliation,
        Message(
          FrameworkCopy.effectNotNeedsManualReconciliation,
          "ref" -> ref.value,
          "state" -> state
        )
      )

  final case class UnknownEntity(entity: EntityName)
      extends WriterError(
        FrameworkErrors.UnknownEntity,
        Message(FrameworkCopy.unknownEntityName, "entity" -> entity.value)
      )

  final case class MissingRef(entity: EntityName, ref: Ref)
      extends WriterError(
        FrameworkErrors.MissingRef,
        Message(FrameworkCopy.missingRef, "entity" -> entity.value, "ref" -> ref.value)
      )

  final case class RefAlreadyExists(entity: EntityName, ref: Ref)
      extends WriterError(
        FrameworkErrors.RefAlreadyExists,
        Message(FrameworkCopy.refAlreadyExists, "entity" -> entity.value, "ref" -> ref.value)
      )

  final case class UnknownField(entity: EntityName, field: String)
      extends WriterError(
        FrameworkErrors.UnknownField,
        Message(FrameworkCopy.unknownFieldIn, "entity" -> entity.value, "field" -> field)
      )

  final case class RequiredFieldMissing(entity: EntityName, field: String)
      extends WriterError(
        FrameworkErrors.RequiredFieldMissing,
        Message(FrameworkCopy.requiredFieldMissingIn, "entity" -> entity.value, "field" -> field)
      )

  final case class TypeMismatch(field: String, reason: TypeMismatchReason)
      extends WriterError(FrameworkErrors.TypeMismatch, reason.message(field))

  /** Why a field's stored JSON was refused. Each case renders one whole framework sentence. */
  enum TypeMismatchReason:
    case Text, Number, TrueOrFalse, CalendarDate, EpochMillis, Cents, Milliseconds, StoredFileKey
    case EpochMillisLooksLikeSeconds(received: Long)
    case EpochMillisOutOfRange(received: Long)
    case CentsOutOfRange(received: Long)

    // complexity-allow: one flat case per reason; each renders one sentence.
    def message(field: String): Message = this match
      case Text => Message(FrameworkCopy.fieldMustBeText, "field" -> field)
      case Number => Message(FrameworkCopy.fieldMustBeNumber, "field" -> field)
      case TrueOrFalse => Message(FrameworkCopy.fieldMustBeTrueOrFalse, "field" -> field)
      case CalendarDate => Message(FrameworkCopy.fieldMustBeCalendarDate, "field" -> field)
      case EpochMillis => Message(FrameworkCopy.fieldMustBeEpochMillis, "field" -> field)
      case Cents => Message(FrameworkCopy.fieldMustBeCents, "field" -> field)
      case Milliseconds => Message(FrameworkCopy.fieldMustBeMilliseconds, "field" -> field)
      case StoredFileKey => Message(FrameworkCopy.fieldMustBeStoredFileKey, "field" -> field)
      case EpochMillisLooksLikeSeconds(received) =>
        Message(
          FrameworkCopy.fieldEpochMillisLooksLikeSeconds,
          "field" -> field,
          "value" -> received
        )
      case EpochMillisOutOfRange(received) =>
        Message(FrameworkCopy.fieldEpochMillisOutOfRange, "field" -> field, "value" -> received)
      case CentsOutOfRange(received) =>
        Message(FrameworkCopy.fieldCentsOutOfRange, "field" -> field, "value" -> received)

  final case class InvalidEnumValue(field: String, allowed: List[String])
      extends WriterError(
        FrameworkErrors.InvalidEnumValue,
        Message(
          FrameworkCopy.fieldMustBeOneOf,
          "field" -> field,
          "allowed" -> allowed.mkString(", ")
        )
      )

  final case class RefNotFound(field: String, ref: String, targetEntity: EntityName)
      extends WriterError(
        FrameworkErrors.RefNotFound,
        Message(
          FrameworkCopy.refTargetNotFound,
          "field" -> field,
          "entity" -> targetEntity.value
        )
      )

  final case class EmptyScopeMutation(user: Ref)
      extends WriterError(
        FrameworkErrors.EmptyScopeMutation,
        Message(FrameworkCopy.emptyScopeMutation, "user" -> user.value)
      )

  final case class UnknownScope(scope: PermissionScope)
      extends WriterError(
        FrameworkErrors.UnknownScope,
        Message(FrameworkCopy.unknownScope, "scope" -> scope.value)
      )

  final case class SystemEntityNotWritable(entity: EntityName)
      extends WriterError(
        FrameworkErrors.SystemEntityNotWritable,
        Message(FrameworkCopy.systemEntityNotWritable, "entity" -> entity.value)
      )

  /** The payload carries the framework-managed id field with a value that disagrees with the
    * event's ref. The framework owns id (the projection always pins it to the ref), so applying
    * this payload would silently discard the value — reject loudly instead, since a divergent id is
    * almost certainly a caller bug.
    */
  final case class FrameworkIdMismatch(
      entity: EntityName,
      field: String,
      ref: Ref,
      payloadId: String
  ) extends WriterError(
        FrameworkErrors.FrameworkIdMismatch,
        Message(
          FrameworkCopy.frameworkIdMismatch,
          "field" -> field,
          "payloadId" -> payloadId,
          "entity" -> entity.value,
          "ref" -> ref.value
        )
      )

  final case class ValidationFailed(error: ValidationError)
      extends WriterError(error.code.value, error.message)

  /** The projected record does not decode as its entity type, or its table cannot hold it. */
  final case class UndecodableCandidate(entity: EntityName, failure: UnstorableRecord)
      extends WriterError(
        ValidationCode.InvalidForm.value,
        ValidationCode.InvalidForm.message
      )

  final case class IllegalTransition(entity: EntityName, field: String, from: String, to: String)
      extends WriterError(
        FrameworkErrors.IllegalTransition,
        Message(
          FrameworkCopy.illegalTransition,
          "entity" -> entity.value,
          "field" -> field,
          "from" -> from,
          "to" -> to
        )
      )

  final case class TerminalStateFrozen(entity: EntityName, field: String, state: String)
      extends WriterError(
        FrameworkErrors.TerminalState,
        Message(FrameworkCopy.terminalStateFrozen, "entity" -> entity.value, "state" -> state)
      )

  final case class InvalidInitialState(
      entity: EntityName,
      field: String,
      expected: String,
      got: String
  ) extends WriterError(
        FrameworkErrors.InvalidInitialState,
        Message(
          FrameworkCopy.invalidInitialState,
          "entity" -> entity.value,
          "field" -> field,
          "expected" -> expected,
          "got" -> got
        )
      )

  final case class DeleteForbiddenInState(entity: EntityName, field: String, state: String)
      extends WriterError(
        FrameworkErrors.DeleteForbiddenInState,
        Message(
          FrameworkCopy.deleteForbiddenInState,
          "entity" -> entity.value,
          "state" -> state
        )
      )

  final case class InvalidTransitionLabel(entity: EntityName, label: String, reason: String)
      extends WriterError(
        FrameworkErrors.InvalidTransitionLabel,
        Message(
          FrameworkCopy.invalidTransitionLabel,
          "entity" -> entity.value,
          "label" -> label,
          "reason" -> reason
        )
      )

  final case class MissingWorkflowState(entity: EntityName, field: String)
      extends WriterError(
        FrameworkErrors.WorkflowStateMissing,
        Message(
          FrameworkCopy.missingWorkflowStateValue,
          "entity" -> entity.value,
          "field" -> field
        )
      )

  final case class ImmutableRecordUpdated(entity: EntityName)
      extends WriterError(
        FrameworkErrors.ImmutableRecordUpdated,
        Message(FrameworkCopy.immutableRecordUpdated, "entity" -> entity.value)
      )

  final case class LifecycleTermsUpdated(entity: EntityName, fields: List[String])
      extends WriterError(
        FrameworkErrors.LifecycleTermsUpdated,
        Message(
          FrameworkCopy.lifecycleTermsUpdated,
          "entity" -> entity.value,
          "fields" -> fields.mkString(", ")
        )
      )

  final case class LifecycleRecordMissingWorkflow(entity: EntityName)
      extends WriterError(
        FrameworkErrors.LifecycleRecordMissingWorkflow,
        Message(FrameworkCopy.lifecycleRecordMissingWorkflow, "entity" -> entity.value)
      )

  final case class DurableRecordDeleted(entity: EntityName)
      extends WriterError(
        FrameworkErrors.DurableRecordDeleteForbidden,
        Message(FrameworkCopy.durableRecordDeleted, "entity" -> entity.value)
      )

  final case class CapturedFieldMismatch(
      entity: EntityName,
      field: String,
      sourceEntity: EntityName,
      sourceField: String
  ) extends WriterError(
        FrameworkErrors.CapturedFieldMismatch,
        Message(
          FrameworkCopy.capturedFieldMismatch,
          "entity" -> entity.value,
          "field" -> field,
          "sourceEntity" -> sourceEntity.value,
          "sourceField" -> sourceField
        )
      )

  final case class TransitionFactCardinality(
      entity: EntityName,
      transition: String,
      factEntity: EntityName,
      found: Int
  ) extends WriterError(
        FrameworkErrors.TransitionFactCardinality,
        Message(
          FrameworkCopy.transitionFactCardinality,
          "transition" -> transition,
          "entity" -> entity.value,
          "factEntity" -> factEntity.value,
          "found" -> found
        )
      )

  final case class TransitionFactNotImmutable(entity: EntityName)
      extends WriterError(
        FrameworkErrors.TransitionFactNotImmutable,
        Message(FrameworkCopy.transitionFactNotImmutable, "entity" -> entity.value)
      )

  final case class TransitionFactEdgeMismatch(entity: EntityName, field: String, side: String)
      extends WriterError(
        FrameworkErrors.TransitionFactEdgeMismatch,
        Message(
          FrameworkCopy.transitionFactEdgeMismatch,
          "entity" -> entity.value,
          "field" -> field,
          "side" -> side
        )
      )

  /** Row-level write authorization failure from the declared `WriteRules` (or the user-scopes
    * rule). Wraps the `OperationError` the access rule produced — typically
    * `Permission(FrameworkErrors.NotOwner \| .WriteForbidden | .RequiresLogin, ...)` — so it
    * carries the rule's own code/message through the writer unchanged.
    */
  final case class PermissionDenied(error: OperationError)
      extends WriterError(OperationError.code(error), OperationError.message(error))

  /** The patch touches the entity's `@ownedBy` owner field. Ownership is framework-managed: stamped
    * from the actor on create, never rewritten by app-level updates. System paths (migrations) and
    * commands that `overridesWritePolicy` may reassign.
    */
  final case class OwnerFieldImmutable(entity: EntityName, field: String)
      extends WriterError(
        FrameworkErrors.OwnerFieldImmutable,
        Message(FrameworkCopy.ownerFieldImmutable, "entity" -> entity.value, "field" -> field)
      )

  /** A new durable job claim violates the framework-owned attempt/lease shape. Replay still
    * understands legacy attempts without ownership or leases, but every newly appended
    * `JobAttempted` must carry a concrete owner, a positive lease, and the next attempt number for
    * an existing non-terminal job.
    */
  final case class InvalidJobAttempt(job: Ref, reason: String)
      extends WriterError(
        FrameworkErrors.InvalidJobAttempt,
        Message(FrameworkCopy.invalidJobAttempt, "job" -> job.value, "reason" -> reason)
      )

  /** A new durable heartbeat does not exactly extend the currently open owned attempt. */
  final case class InvalidJobLeaseRenewal(job: Ref, reason: String)
      extends WriterError(
        FrameworkErrors.InvalidJobLeaseRenewal,
        Message(FrameworkCopy.invalidJobLeaseRenewal, "job" -> job.value, "reason" -> reason)
      )

  /** A terminal lifecycle event does not match the job's current projected state. */
  final case class InvalidJobOutcome(job: Ref, reason: String)
      extends WriterError(
        FrameworkErrors.InvalidJobOutcome,
        Message(FrameworkCopy.invalidJobOutcome, "job" -> job.value, "reason" -> reason)
      )

  /** Project a structural failure onto the command-rejection vocabulary so the runtime can persist
    * it as `CommandRejected` (same path as a handler-returned `Left`) instead of raising mid-flight
    * and leaving no log + no event behind. Field-scoped writer errors carry the offending field;
    * cross-entity ones land on `Reference`/`Form`.
    */
  extension (e: WriterError)
    // complexity-allow: one flat case per WriterError variant.
    def toOperationError: OperationError = e match
      case InvalidEffectLifecycle(_, _) => OperationError.Form(e.code, e.userMessage)
      case InvalidJobLifecycle(_, _) => OperationError.Form(e.code, e.userMessage)
      case EmptyEffectReconciliationExplanation => OperationError.Form(e.code, e.userMessage)
      case InvalidEffectReconciliationState(_, _) =>
        OperationError.Conflict(None, e.code, e.userMessage)
      case UnknownEntity(_) => OperationError.Form(e.code, e.userMessage)
      case UndecodableCandidate(_, failure) =>
        OperationError.Form(e.code, e.userMessage, Some(failure.toString))
      case MissingRef(entity, ref) => OperationError.Reference(entity, ref, e.code, e.userMessage)
      case RefAlreadyExists(entity, ref) =>
        OperationError.Reference(entity, ref, e.code, e.userMessage)
      case UnknownField(_, field) => OperationError.Field(field, e.code, e.userMessage)
      case RequiredFieldMissing(_, field) => OperationError.Field(field, e.code, e.userMessage)
      case TypeMismatch(field, _) => OperationError.Field(field, e.code, e.userMessage)
      case InvalidEnumValue(field, _) => OperationError.Field(field, e.code, e.userMessage)
      case RefNotFound(field, _, _) => OperationError.Field(field, e.code, e.userMessage)
      case UnknownScope(_) => OperationError.Form(e.code, e.userMessage)
      case EmptyScopeMutation(_) => OperationError.Form(e.code, e.userMessage)
      case SystemEntityNotWritable(_) => OperationError.Form(e.code, e.userMessage)
      case FrameworkIdMismatch(_, field, _, _) => OperationError.Field(field, e.code, e.userMessage)
      case ValidationFailed(error) => error.toOperationError
      case IllegalTransition(_, field, _, _) =>
        OperationError.Conflict(Some(field), e.code, e.userMessage)
      case TerminalStateFrozen(_, field, _) =>
        OperationError.Conflict(Some(field), e.code, e.userMessage)
      case InvalidInitialState(_, field, _, _) => OperationError.Field(field, e.code, e.userMessage)
      case DeleteForbiddenInState(_, field, _) =>
        OperationError.Conflict(Some(field), e.code, e.userMessage)
      case InvalidTransitionLabel(_, _, _) => OperationError.Form(e.code, e.userMessage)
      case MissingWorkflowState(_, field) =>
        OperationError.Conflict(Some(field), e.code, e.userMessage)
      case ImmutableRecordUpdated(_) => OperationError.Conflict(None, e.code, e.userMessage)
      case LifecycleTermsUpdated(_, _) => OperationError.Conflict(None, e.code, e.userMessage)
      case LifecycleRecordMissingWorkflow(_) => OperationError.Form(e.code, e.userMessage)
      case DurableRecordDeleted(_) => OperationError.Conflict(None, e.code, e.userMessage)
      case CapturedFieldMismatch(_, field, _, _) =>
        OperationError.Field(field, e.code, e.userMessage)
      case TransitionFactCardinality(_, _, _, _) => OperationError.Form(e.code, e.userMessage)
      case TransitionFactNotImmutable(_) => OperationError.Form(e.code, e.userMessage)
      case TransitionFactEdgeMismatch(_, field, _) =>
        OperationError.Field(field, e.code, e.userMessage)
      case PermissionDenied(error) => error
      case OwnerFieldImmutable(_, field) => OperationError.Field(field, e.code, e.userMessage)
      case InvalidJobAttempt(_, _) => OperationError.Form(e.code, e.userMessage)
      case InvalidJobLeaseRenewal(_, _) => OperationError.Form(e.code, e.userMessage)
      case InvalidJobOutcome(_, _) => OperationError.Form(e.code, e.userMessage)

/** Errors a command can produce. `code` is the machine discriminant and `message` is the
  * user-facing text as a locale-independent [[Message]] value, rendered at the presentation
  * boundary (the browser, the HTTP error body) by whoever knows the reader's language. `detail` is
  * server-only — it carries technical context (stack trace, response body, lib message) for the
  * framework log and never leaves the process. Skipped on the wire and on disk.
  *
  * A `sealed trait` with case classes rather than an `enum` so each member's companion can carry a
  * definition overload next to the `Message` one: `OperationError.Form(RuleErrors.SlotTaken,
  * Copy.slotTaken)` stays the short spelling for a message with nothing to substitute, while
  * `OperationError.Form(RuleErrors.SlotTaken, Message(Copy.slotTaken, "time" -> startAt))` carries
  * its arguments. A code is spelled once, at its [[FrameworkErrors]], `RuleErrors` or `Errors`
  * declaration, and referenced everywhere else. Pattern matching is unchanged.
  */
sealed trait OperationError

object OperationError:
  final case class Field(
      field: String,
      code: String,
      message: Message,
      detail: Option[String] = None
  ) extends OperationError

  // The definition overload of each member is the everyday form: a sentence with nothing to
  // substitute is `Copy.slotTaken`, and one with arguments is `Message(Copy.slotTaken, ...)`.
  // Neither takes an English literal — every sentence an app shows belongs in its manifest.
  object Field:
    def apply(field: String, code: String, message: CopyText[EmptyTuple]): Field =
      Field(field, code, Message(message))

  final case class Form(code: String, message: Message, detail: Option[String] = None)
      extends OperationError

  object Form:
    def apply(code: String, message: CopyText[EmptyTuple]): Form = Form(code, Message(message))

  final case class Reference(
      entity: EntityName,
      ref: Ref,
      code: String,
      message: Message,
      detail: Option[String] = None
  ) extends OperationError

  object Reference:
    def apply(
        entity: EntityName,
        ref: Ref,
        code: String,
        message: CopyText[EmptyTuple]
    ): Reference =
      Reference(entity, ref, code, Message(message))

  final case class Permission(code: String, message: Message, detail: Option[String] = None)
      extends OperationError

  object Permission:
    def apply(code: String, message: CopyText[EmptyTuple]): Permission =
      Permission(code, Message(message))

  final case class Conflict(
      field: Option[String],
      code: String,
      message: Message,
      detail: Option[String] = None,
      private[marcel] val facts: Option[ConflictFacts] = None
  ) extends OperationError

  object Conflict:
    def unapply(conflict: Conflict): Some[(Option[String], String, Message, Option[String])] =
      Some((conflict.field, conflict.code, conflict.message, conflict.detail))

    def apply(field: Option[String], code: String, message: CopyText[EmptyTuple]): Conflict =
      Conflict(field, code, Message(message))

  /** A refusal only the app's author or the framework can resolve. The App user reads
    * `FrameworkCopy.serverError`. The server always sets `diagnostic`; HTTP never carries it, so a
    * defect decoded from a response has `None`.
    */
  final case class Defect private[marcel] (code: DefectCode, diagnostic: Option[String])
      extends OperationError

  private[marcel] def defect(code: DefectCode, diagnostic: String): OperationError =
    Defect(code, Some(diagnostic))

  /** The one sentence an App user reads for every defect. */
  private[marcel] val defectMessage: Message = Message(FrameworkCopy.serverError)

  /** Client-only rejection of a command or query the shell did not send because the browser is
    * offline. A `Form` error, so it lands on the originating form or `ActionHandle`.
    */
  def offline: OperationError =
    OperationError.Form(FrameworkErrors.Offline, Message(FrameworkCopy.offlineActionNotSent))

  /** Client-only rejection of a command or query the shell did not send because the server stayed
    * unreachable past the reconnect grace. A `Form` error, like `offline`.
    */
  def serverUnavailable: OperationError =
    OperationError.Form(
      FrameworkErrors.ServerUnavailable,
      Message(FrameworkCopy.serverUnavailableActionNotSent)
    )

  extension (e: OperationError)
    def message: Message = e match
      case Field(_, _, m, _) => m
      case Form(_, m, _) => m
      case Reference(_, _, _, m, _) => m
      case Permission(_, m, _) => m
      case Conflict(_, _, m, _) => m
      case _: Defect => defectMessage
    def code: String = e match
      case Field(_, c, _, _) => c
      case Form(c, _, _) => c
      case Reference(_, _, c, _, _) => c
      case Permission(c, _, _) => c
      case Conflict(_, c, _, _) => c
      case Defect(c, _) => c.wire
    def detail: Option[String] = e match
      case Field(_, _, _, d) => d
      case Form(_, _, d) => d
      case Reference(_, _, _, _, d) => d
      case Permission(_, _, d) => d
      case Conflict(_, _, _, d) => d
      case _: Defect => None
    def isDefect: Boolean = e.isInstanceOf[Defect]
    private[marcel] def fieldName: Option[String] = e match
      case Field(field, _, _, _) => Some(field)
      case Conflict(field, _, _, _) => field
      case _ => None

    /** The English rendering, for a log line or an exception message — never for a response body,
      * which must render with the reader's own `Messages`.
      */
    def sourceText: Translated = Messages.source(message)

    /** `CODE: English message (detail)`, or `CODE: diagnostic` for a defect; developer-only, never
      * a response body.
      */
    def diagnosticLine: String =
      lineWithoutDetail + detail.fold("")(d => s" ($d)")

    /** [[diagnosticLine]] without `detail`. */
    private[marcel] def lineWithoutDetail: String = e match
      case Defect(defectCode, diagnostic) => defectCode.wire + diagnostic.fold("")(d => s": $d")
      case _ => s"$code: ${Messages.source(message)}"

/** A command spec is the args type plus pure validation/optimistic logic. The command's `name` is
  * derived by default from the spec's class/object name (e.g. `object SendMessageCommand` →
  * `CommandName("SendMessageCommand")`), so the canonical `object FooCommand extends
  * CommandSpec[Schema, AuthContext, FooCommand, User]` pattern (the app's `Authed[FooCommand]`
  * alias) needs no manual `name` declaration. Override `name` (with the `override` modifier) when
  * the spec class name doesn't match the wire name you want.
  *
  * `S` is the app's schema, `AuthContext` the app's authorization context, `A` the args and `P` the
  * proof `access` produces for the handler (`User`, `Unit`, ...). `validate` and `optimisticHint`
  * read the app's entities through `TypedDb[S]`. Schema and context are **contravariant** so
  * framework commands that need neither declare `CommandSpec[Any, Any, A, P]` and slot into any
  * app's handler list without upcasts.
  *
  * Cross-compiles to JVM + Scala.js — TypedDb lives in `framework/shared/`.
  */
trait CommandSpec[-S, -AuthContext, A, +P](using
    val argsEncoder: io.circe.Encoder[A],
    val argsDecoder: io.circe.Decoder[A]
)(using sensitiveArgFieldsEv: SensitiveArgFields[A]):
  /** What the compiler derived from the argument fields, see [[SensitiveArgFields]]. */
  def sensitiveArgFields: SensitiveArgFields[A] =
    // A `val` parameter reads null when the args' companion is the spec.
    sensitiveArgFieldsEv

  // `None` where a generic base class hides the arguments.
  private[marcel] final def argsSignature: Option[ArgsSignature] = sensitiveArgFields.signature

  /** Field names of `A` whose type has [[SensitiveValue]] evidence (e.g. `PresenceSecret`). The
    * runtime redacts these keys from the persisted command `argsMap`. Empty for the vast majority
    * of commands (no secret-typed arg) — see [[SensitiveArgFields]].
    */
  final def sensitiveArgNames: Set[String] = sensitiveArgFields.names

  def name: CommandName = CommandName(SpecName.of(this))

  /** A command evaluation may be discarded before it commits, so it holds only `ReadEffect`. */
  protected given readEffectCapability: ReadEffect = ReadEffect.grant

  def validate(args: A, db: TypedDb[S], clock: Clock): List[OperationError]
  def optimisticHint(args: A, db: TypedDb[S]): List[EventDraft]
  def access: AccessRule[S, AuthContext, A, P]

  /** What to do when a field this save writes was changed by someone else since the person saw it,
    * or its row was created or deleted meanwhile. Most specs can ignore `conflict` and answer
    * `Reject(Copy.x)` or `Overwrite`.
    *
    * It decides and does nothing else: besides a real conflict, the framework may call it with a
    * `conflict` that throws when read, to learn whether it answers `Overwrite` whatever happened.
    *
    * A form knows what the person saw. It covers each [[marcel.entity.Patch]] field and each plain
    * argument that the command stores as it came in an entity field of the same name. An argument
    * the person left as they saw it takes the newer value, and is in conflict only when the command
    * refuses that value or the rows it writes hold different ones.
    *
    * A spec whose args hold a `Patch` must override this to compile, and `marcel build` asks for it
    * where the contract says the command updates a field named like an argument. Where a generic
    * base class hides a `Patch` from the compiler, a conflict is refused with
    * `UNDECLARED_ON_CONFLICT`.
    */
  def whenDataChangedSinceSeen(
      @annotation.unused conflict: Conflict[A]
  ): ConflictDecision = ConflictDecision.Undeclared

  /** How the person reads a refusal of this command: mark fields, change the message, or both.
    *
    * {{{
    * override def whenRejectedShows(args: SaveExpense, rejection: Rejection[SaveExpense]) =
    *   rejection.code match
    *     case RuleErrors.BudgetBlocked => rejection.at(_.amount, _.overrideReason)
    *     case _ => rejection
    * }}}
    *
    * It gets every refusal by a rule: `validate`, the handler, a write constraint, an invariant, a
    * unique key, a reference and a permission. It does not get an edit conflict, which
    * [[whenDataChangedSinceSeen]] answers, nor a crash, an unreachable server, a failed upload or a
    * reference still being saved.
    *
    * It runs in the browser, for the preview's refusals and the server's alike, and only changes
    * what the page shows. Keep it pure. When it throws, or the person left the page before the
    * answer, the refusal shows as it came.
    */
  def whenRejectedShows(
      @annotation.unused args: A,
      rejection: Rejection[A]
  ): Rejection[A] = rejection

  /** Whether this command can only ever run for a logged-in actor, read off the access rule's
    * provenance (see `AccessRule.requiresAuth`). The runtime sums this over the app's declared
    * handlers at boot to decide whether a zero-user, closed-registration app is a genuine dead-end
    * worth a first-admin prompt — vs a fully-public app that simply never needs login.
    */
  final def requiresAuth: Boolean = access.requiresAuth

  /** Opt-out from row-level write authorization for this command: the declared `WriteRules` are NOT
    * checked against the rows this command's events touch, and the `@ownedBy` owner field may be
    * reassigned. For deliberate cross-user admin mutations ("admin deletes any task") — pair it
    * with a strict `access` rule (`AccessRule.requireScope(...)`), since `access` becomes the only
    * gate. Loud and greppable on purpose; the default (`false`) keeps every command row-gated.
    */
  def overridesWritePolicy: Boolean = false

  /** Opt-in keyed mutual exclusion for this command (Kafka-partition-key semantics). Invocations
    * whose args derive the SAME key execute strictly one at a time, handler body included — FIFO,
    * no interleaving, no optimistic re-runs against each other. Different keys (or `None`, the
    * default) are unaffected and stay fully parallel.
    *
    * Reach for it on a hot aggregate where queueing beats re-running, such as
    * `Some(s"cart:${args.cartId}")`. It orders command evaluations only, not the event handlers and
    * tracked effects that make the writes a command emits: an external read-modify-write belongs in
    * one tracked effect (see the `external-effect` skill).
    *
    * One key per command, derived from args, acquired before the handler runs and released after
    * commit — never nested, so keyed commands cannot deadlock by construction.
    */
  def serializationKey(args: A): Option[String] = None

  /** Prove authorization and return the typed proof on success. The proof is handed to
    * `CommandHandler.handle` so handlers can name a `User` instead of `Option[User]`.
    */
  final def prove(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): Either[List[OperationError], P] =
    access.prove(args, AccessCtx(actor, db, authContext))

  /** Server-enforced command authorization, derived from the command's declarative access rule.
    * `authContext` is the same precomputed access facts the read policy builds, so a scoped rule
    * runs identically here and in read visibility. Auth-agnostic rules ignore it.
    */
  final def authorize(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): List[OperationError] =
    prove(args, actor, db, authContext).fold(identity, _ => Nil)

  /** Client/UI convenience for hiding or disabling controls. The server still runs `authorize`
    * before the handler, so this is only a UX hint.
    */
  final def canRun(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): Boolean =
    prove(args, actor, db, authContext).isRight

final case class UnknownCommandError(command: CommandName)
    extends MarcelError(FrameworkErrors.UnknownCommand, s"unknown command: ${command.value}")

final case class CommandRejectedError(errors: List[OperationError])
    extends MarcelError(
      errors.headOption.map(OperationError.code).getOrElse(FrameworkErrors.Rejected),
      errors.headOption.map(OperationError.sourceText).getOrElse("command rejected")
    )

final case class InvalidUrlError(url: String, detail: String)
    extends MarcelError(FrameworkErrors.InvalidUrl, s"invalid url '$url': $detail")

def encodeAsMap[A](a: A)(using enc: io.circe.Encoder[A]): Map[String, Json] =
  enc(a).asObject
    .map(_.toMap)
    .getOrElse(Map.empty)
    .filterNot(_._2.isNull)
