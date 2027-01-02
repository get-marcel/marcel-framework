# Framework API cheat-sheet: model (GENERATED — do not edit by hand)

_Core model: Event, EntityDef, CommandSpec, Rejection, EventDraft_

Import: `import marcel.core.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/shared/core/types.scala`
_Core types: Event, EntityDef, CommandSpec, EventDraft_

```scala
package marcel.core

final case class EventEnvelope(
    id: EventId,
    t: Instant,
    txn: TxnId,
    causation: Option[CausationId] = None
)
final class ScopeGrantProof private[marcel] (...)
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
      transition: Option[String] = None
  )
  case EntityDeleted(entity: EntityName, ref: Ref)
  case ScopesGranted(user: RefTo[User], scopes: Set[PermissionScope], proof: ScopeGrantProof)
  case ScopesRevoked(user: RefTo[User], scopes: Set[PermissionScope], proof: ScopeGrantProof)
  case AppEventProduced(eventType: String, payload: Json, context: List[Ref])
  case DelayedEmission(
      drafts: List[EventDraft],
      runAt: Instant,
      groupKey: String = "",
      priority: Int = 0
  )
  case DelayedEmissionAfter(
      drafts: List[EventDraft],
      delayMs: Long,
      groupKey: String = "",
      priority: Int = 0
  )
  case CronScheduled(
      drafts: List[EventDraft],
      firstRunAt: Instant,
      intervalMs: Long,
      remainingRuns: Option[Int] = None,
      groupKey: String = "",
      priority: Int = 0
  )
  case CronScheduledAfter(
      drafts: List[EventDraft],
      firstDelayMs: Long,
      intervalMs: Long,
      remainingRuns: Option[Int] = None,
      groupKey: String = "",
      priority: Int = 0
  )
object EventDraft:
  def createEntity[A]: CreateEntityBuilder[A]
  final class CreateEntityBuilder[A]:
    inline def apply[B](value: B): Created[A]
    inline def apply[B](value: B, refOverride: Option[RefTarget[A]]): Created[A]
    inline def validated[B](value: B): Either[List[ValidationError], Created[A]]
    inline def validated[B](
        value: B,
        refOverride: Option[RefTarget[A]]
    ): Either[List[ValidationError], Created[A]]
  def updateEntity[S](patch: Patch[S]): EventDraft
  inline def deleteEntity[A](ref: RefTo[A])(using ed: EntityDef[A]): EventDraft
  def emitAt(draft: EventDraft, runAt: Instant): EventDraft
  def emitAt(drafts: List[EventDraft], runAt: Instant): EventDraft
  def emitAfter(draft: EventDraft, delay: FiniteDuration): EventDraft
  def emitAfter(drafts: List[EventDraft], delay: FiniteDuration): EventDraft
object Cron:
  def every(
      interval: FiniteDuration,
      remainingRuns: Option[Int] = None,
      groupKey: String = "",
      priority: Int = 0
  )(
      drafts: EventDraft*
  ): EventDraft
  def startingAfter(
      firstDelay: FiniteDuration,
      every: FiniteDuration,
      remainingRuns: Option[Int] = None,
      groupKey: String = "",
      priority: Int = 0
  )(drafts: EventDraft*): EventDraft
object BuiltInJobTypes:
  val EffectExecution: String
  val EffectReconciliation: String
  val EventHandling: String
  val DelayedEmission: String
  val CronExecution: String
  val TemporalRuleExecution: String
  val All: Set[String]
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
  case UserScopesGranted(
      eventEnvelope: EventEnvelope,
      userId: RefTo[User],
      scopes: Set[PermissionScope]
  )
  case UserScopesRevoked(
      eventEnvelope: EventEnvelope,
      userId: RefTo[User],
      scopes: Set[PermissionScope]
  )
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
  )
  case EffectSkipped(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      reason: String,
      skippedAt: Instant
  )
  case AppEventProduced(
      eventEnvelope: EventEnvelope,
      eventType: String,
      payload: Json,
      context: List[Ref]
  )
  case EffectAttempted(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      executionJobId: RefTo[TrackedJob],
      executionAttemptNumber: Int,
      startedAt: Instant
  )
  case EffectAttemptSucceeded(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      finishedAt: Instant,
      carrierClose: Option[CarrierClose] = None,
      isParkRepairSuperseded: Boolean = false
  )
  case EffectLocalCompletionRejected(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      reason: String,
      rejectedAt: Instant
  )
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
  )
  case EffectDispatchFailed(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      reason: String,
      failedAt: Instant,
      knownError: Option[Json] = None
  )
  case EffectNeedsManualReconciliation(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      parkReason: ManualParkReason,
      reason: String,
      detectedAt: Instant,
      carrierClose: Option[CarrierClose] = None
  )
  case EffectReconciliationResolved(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      resolution: EffectReconciliationResolution,
      explanation: String,
      resolvedBy: RefTo[User],
      resolvedAt: Instant,
      isParkRepairSuperseded: Boolean = false
  )
  case EffectAutoReconciliationStarted(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      start: AutoReconciliationStart,
      reason: String,
      startedAt: Instant,
      carrierClose: Option[CarrierClose] = None
  )
  case EffectReconciled(
      eventEnvelope: EventEnvelope,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      finding: ReconciliationFinding,
      reconciledAt: Instant,
      carrierClose: Option[CarrierClose] = None
  )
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
    def envelope: EventEnvelope
    def refOf: Ref
enum OnDeleteRule:
  case Cascade, Restrict, Nullify
object OnDeleteRule:
  given io.circe.Encoder[OnDeleteRule]
  given io.circe.Decoder[OnDeleteRule]
enum NumberKind:
  case Integer, Decimal
enum FieldDef:
  def required: Boolean
  def defaultValue: Option[io.circe.Json]
  case Str(required: Boolean, default: Option[String] = None)
  case Num(required: Boolean, kind: NumberKind, default: Option[Double] = None)
  case Bool(required: Boolean, default: Option[Boolean] = None)
  case DateOnly(required: Boolean, default: Option[String] = None)
  case DateTime(required: Boolean, default: Option[Long] = None)
  case Money(required: Boolean, currency: String, default: Option[Long] = None)
  case Duration(required: Boolean, default: Option[Long] = None)
  case DateTimeInterval(required: Boolean, default: Option[marcel.values.DateTimeInterval] = None)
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
  case Enum(
      required: Boolean,
      enumName: EnumName,
      values: List[String],
      default: Option[String] = None
  )
  case Ref(required: Boolean, entity: EntityName, onDelete: OnDeleteRule = OnDeleteRule.Restrict)
  case File(required: Boolean)
  case Json(required: Boolean)
final case class FrameworkFieldNames(id: String, createdAt: String, updatedAt: String)
final case class UniqueKey(fields: List[String], normalized: Boolean = false)
final class EntityDef[A](
    val name: EntityName,
    val fields: Map[String, FieldDef],
    val frameworkFields: Option[FrameworkFieldNames] = None,
    val uniqueness: List[UniqueKey] = Nil,
    val fieldConstraints: Map[String, List[FieldConstraint]] = Map.empty,
    val system: Boolean = false,
    val validator: MarcelValidator[A] = MarcelValidator.none[A],
    val workflow: Option[WorkflowDef] = None,
    val transitionsTyped: Option[Transitions[A, ?]] = None,
    val ownership: Option[String] = None,
    val unbounded: Boolean = false,
    val ephemeral: Boolean = false,
    recordPolicy0: Option[EntityRecordPolicy] = None,
    private[marcel] val definedIn: Option[Class[?]] = None
)(using val decoder: io.circe.Decoder[A], val encoder: io.circe.Encoder[A]):
  val recordPolicy: EntityRecordPolicy
  def withRecordPolicy(policy: EntityRecordPolicy): EntityDef[A]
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
  )(using io.circe.Decoder[A], io.circe.Encoder[A]): EntityDef[A]
  inline given derivedFromMarcelEntity[A](using m: MarcelEntity[A]): EntityDef[A]
type EntityInstance = Map[String, Json]
type DbRows = Map[EntityName, Map[Ref, EntityInstance]]
type RawDb = DbRows
trait Entity[Self]:
  def id: RefTo[Self]
final case class Created[A](entity: A, draft: EventDraft)
object Created:
  val PlaceholderTimestamp: Instant
  val PlaceholderOwnerId: String
final case class Updated[A](entity: A, draft: EventDraft)
final case class EntityRecord[T](
    ref: Ref,
    value: T,
    createdAt: Instant = Instant.EPOCH,
    updatedAt: Instant = Instant.EPOCH
)
object EntityRecord:
  val CreatedAtField: String
  val UpdatedAtField: String
  val frameworkFieldNames: Set[String]
  extension [T](es: List[EntityRecord[T]])
    def byRef: Map[Ref, T]
final case class Commit(
    events: List[Event],
    before: RawDb,
    after: RawDb,
    baseCursor: EventId,
    cursor: EventId,
    private[marcel] val publication: Option[PublicationSpan] = None,
    private[marcel] val log: Option[CommittedLog] = None
)
abstract class MarcelError(val code: String, val message: String) extends RuntimeException(...)
object MarcelError:
  final case class Generic(override val code: String, override val message: String)
      extends MarcelError(...)
  given io.circe.Encoder[MarcelError]
  given [E <: MarcelError]: io.circe.Encoder[E]
  given io.circe.Decoder[MarcelError]
sealed abstract class WriterError(c: String, val userMessage: Message)
    extends MarcelError(...)
object WriterError:
  final case class InvalidEffectLifecycle(ref: Ref, reason: String)
      extends WriterError(...)
  final case class InvalidJobLifecycle(ref: Ref, reason: String)
      extends WriterError(...)
  case object EmptyEffectReconciliationExplanation
      extends WriterError(...)
  final case class InvalidEffectReconciliationState(ref: Ref, state: String)
      extends WriterError(...)
  final case class UnknownEntity(entity: EntityName)
      extends WriterError(...)
  final case class MissingRef(entity: EntityName, ref: Ref)
      extends WriterError(...)
  final case class RefAlreadyExists(entity: EntityName, ref: Ref)
      extends WriterError(...)
  final case class UnknownField(entity: EntityName, field: String)
      extends WriterError(...)
  final case class RequiredFieldMissing(entity: EntityName, field: String)
      extends WriterError(...)
  final case class TypeMismatch(field: String, reason: TypeMismatchReason)
      extends WriterError(...)
  enum TypeMismatchReason:
    case Text, Number, TrueOrFalse, CalendarDate, EpochMillis, Cents, Milliseconds, StoredFileKey
    case EpochMillisLooksLikeSeconds(received: Long)
    case EpochMillisOutOfRange(received: Long)
    case CentsOutOfRange(received: Long)
    def message(field: String): Message
  final case class InvalidEnumValue(field: String, allowed: List[String])
      extends WriterError(...)
  final case class RefNotFound(field: String, ref: String, targetEntity: EntityName)
      extends WriterError(...)
  final case class EmptyScopeMutation(user: Ref)
      extends WriterError(...)
  final case class UnknownScope(scope: PermissionScope)
      extends WriterError(...)
  final case class SystemEntityNotWritable(entity: EntityName)
      extends WriterError(...)
  final case class FrameworkIdMismatch(
      entity: EntityName,
      field: String,
      ref: Ref,
      payloadId: String
  ) extends WriterError(...)
  final case class ValidationFailed(error: ValidationError)
      extends WriterError(...)
  final case class UndecodableCandidate(entity: EntityName, failure: UnstorableRecord)
      extends WriterError(...)
  final case class IllegalTransition(entity: EntityName, field: String, from: String, to: String)
      extends WriterError(...)
  final case class TerminalStateFrozen(entity: EntityName, field: String, state: String)
      extends WriterError(...)
  final case class InvalidInitialState(
      entity: EntityName,
      field: String,
      expected: String,
      got: String
  ) extends WriterError(...)
  final case class DeleteForbiddenInState(entity: EntityName, field: String, state: String)
      extends WriterError(...)
  final case class InvalidTransitionLabel(entity: EntityName, label: String, reason: String)
      extends WriterError(...)
  final case class MissingWorkflowState(entity: EntityName, field: String)
      extends WriterError(...)
  final case class ImmutableRecordUpdated(entity: EntityName)
      extends WriterError(...)
  final case class LifecycleTermsUpdated(entity: EntityName, fields: List[String])
      extends WriterError(...)
  final case class LifecycleRecordMissingWorkflow(entity: EntityName)
      extends WriterError(...)
  final case class DurableRecordDeleted(entity: EntityName)
      extends WriterError(...)
  final case class CapturedFieldMismatch(
      entity: EntityName,
      field: String,
      sourceEntity: EntityName,
      sourceField: String
  ) extends WriterError(...)
  final case class TransitionFactCardinality(
      entity: EntityName,
      transition: String,
      factEntity: EntityName,
      found: Int
  ) extends WriterError(...)
  final case class TransitionFactNotImmutable(entity: EntityName)
      extends WriterError(...)
  final case class TransitionFactEdgeMismatch(entity: EntityName, field: String, side: String)
      extends WriterError(...)
  final case class PermissionDenied(error: OperationError)
      extends WriterError(...)
  final case class OwnerFieldImmutable(entity: EntityName, field: String)
      extends WriterError(...)
  final case class InvalidJobAttempt(job: Ref, reason: String)
      extends WriterError(...)
  final case class InvalidJobLeaseRenewal(job: Ref, reason: String)
      extends WriterError(...)
  final case class InvalidJobOutcome(job: Ref, reason: String)
      extends WriterError(...)
  extension (e: WriterError)
    def toOperationError: OperationError
sealed trait OperationError
object OperationError:
  final case class Field(
      field: String,
      code: String,
      message: Message,
      detail: Option[String] = None
  ) extends OperationError
  object Field:
    def apply(field: String, code: String, message: CopyText[EmptyTuple]): Field
  final case class Form(code: String, message: Message, detail: Option[String] = None)
      extends OperationError
  object Form:
    def apply(code: String, message: CopyText[EmptyTuple]): Form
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
    ): Reference
  final case class Permission(code: String, message: Message, detail: Option[String] = None)
      extends OperationError
  object Permission:
    def apply(code: String, message: CopyText[EmptyTuple]): Permission
  final case class Conflict(
      field: Option[String],
      code: String,
      message: Message,
      detail: Option[String] = None,
      private[marcel] val facts: Option[ConflictFacts] = None
  ) extends OperationError
  object Conflict:
    def unapply(conflict: Conflict): Some[(Option[String], String, Message, Option[String])]
    def apply(field: Option[String], code: String, message: CopyText[EmptyTuple]): Conflict
  final case class Defect private[marcel] (...) extends OperationError
  def offline: OperationError
  def serverUnavailable: OperationError
  extension (e: OperationError)
    def message: Message
    def code: String
    def detail: Option[String]
    def isDefect: Boolean
    def sourceText: Translated
    def diagnosticLine: String
trait CommandSpec[-S, -AuthContext, A, +P](using
    val argsEncoder: io.circe.Encoder[A],
    val argsDecoder: io.circe.Decoder[A]
)(using sensitiveArgFieldsEv: SensitiveArgFields[A]):
  def sensitiveArgFields: SensitiveArgFields[A] = …
  final def sensitiveArgNames: Set[String]
  def name: CommandName = …
  protected given readEffectCapability: ReadEffect = …
  def validate(args: A, db: TypedDb[S], clock: Clock): List[OperationError]
  def optimisticHint(args: A, db: TypedDb[S]): List[EventDraft]
  def access: AccessRule[S, AuthContext, A, P]
  def whenDataChangedSinceSeen(
      @annotation.unused conflict: Conflict[A]
  ): ConflictDecision = …
  def whenRejectedShows(
      @annotation.unused args: A,
      rejection: Rejection[A]
  ): Rejection[A] = …
  final def requiresAuth: Boolean
  def overridesWritePolicy: Boolean = …
  def serializationKey(args: A): Option[String] = …
  final def prove(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): Either[List[OperationError], P]
  final def authorize(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): List[OperationError]
  final def canRun(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): Boolean
final case class UnknownCommandError(command: CommandName)
    extends MarcelError(...)
final case class CommandRejectedError(errors: List[OperationError])
    extends MarcelError(...)
final case class InvalidUrlError(url: String, detail: String)
    extends MarcelError(...)
def encodeAsMap[A](a: A)(using enc: io.circe.Encoder[A]): Map[String, Json]
```

## `framework/shared/core/Rejection.scala`
_Rejection[Args]: the fields to mark and the message for a refused command_

```scala
package marcel.core

final case class Rejection[A] private (...):
  def code: String
  inline def at(inline fields: (A => Any)*): Rejection[A]
  def at(field: FormPath[A, Any], others: FormPath[A, Any]*): Rejection[A]
  def withMessage(message: CopyText[EmptyTuple]): Rejection[A]
  def withMessage(message: Message): Rejection[A]
object Rejection:
  def of[A](error: OperationError): Rejection[A]
```

