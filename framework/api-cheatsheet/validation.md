# Framework API cheat-sheet: validation (GENERATED — do not edit by hand)

_Validation: MarcelValidator, ValidationCode and FrameworkErrors_

Import: `import marcel.forms.*`, `import marcel.core.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/shared/forms/validation.scala`
_MarcelValidator + validation combinators_

```scala
package marcel.forms

final case class ValidationCode[Names <: Tuple] private (...):
  def message: Message
object ValidationCode:
  val MustBeNonEmpty = builtIn("MUST_BE_NON_EMPTY", FrameworkCopy.mustBeNonEmpty)
  val MinLength = builtIn("MIN_LENGTH", FrameworkCopy.minLength)
  val MaxLength = builtIn("MAX_LENGTH", FrameworkCopy.maxLength)
  val LengthOutOfRange = builtIn("LENGTH_OUT_OF_RANGE", FrameworkCopy.lengthOutOfRange)
  val MustBePositive = builtIn("MUST_BE_POSITIVE", FrameworkCopy.mustBePositive)
  val MustBeNonNegative = builtIn("MUST_BE_NON_NEGATIVE", FrameworkCopy.mustBeNonNegative)
  val MustBeBetween = builtIn("MUST_BE_BETWEEN", FrameworkCopy.mustBeBetween)
  val MustBeWholeNumber = builtIn("MUST_BE_WHOLE_NUMBER", FrameworkCopy.mustBeWholeNumber)
  val InvalidEmail = builtIn("INVALID_EMAIL", FrameworkCopy.invalidEmail)
  val InvalidUrl = builtIn(FrameworkErrors.InvalidUrl, FrameworkCopy.invalidUrl)
  val InvalidSlug = builtIn("INVALID_SLUG", FrameworkCopy.invalidSlug)
  val InvalidPhone = builtIn("INVALID_PHONE", FrameworkCopy.invalidPhone)
  val InvalidHexColor = builtIn(HexColor.Code, FrameworkCopy.invalidHexColor)
  val InvalidDate = builtIn("INVALID_DATE", FrameworkCopy.invalidDate)
  val DateBeforeMinimum = builtIn("DATE_BEFORE_MINIMUM", FrameworkCopy.dateBeforeMinimum)
  val DateAfterMaximum = builtIn("DATE_AFTER_MAXIMUM", FrameworkCopy.dateAfterMaximum)
  val InvalidMonth = builtIn("INVALID_MONTH", FrameworkCopy.invalidMonth)
  val InvalidWeek = builtIn(YearWeek.Code, FrameworkCopy.invalidWeek)
  val MonthBeforeMinimum = builtIn("MONTH_BEFORE_MINIMUM", FrameworkCopy.monthBeforeMinimum)
  val MonthAfterMaximum = builtIn("MONTH_AFTER_MAXIMUM", FrameworkCopy.monthAfterMaximum)
  val InvalidTime = builtIn("INVALID_TIME", FrameworkCopy.invalidTime)
  val InvalidDateTime = builtIn("INVALID_DATE_TIME", FrameworkCopy.invalidDateTime)
  val TimeBeforeMinimum = builtIn("TIME_BEFORE_MINIMUM", FrameworkCopy.timeBeforeMinimum)
  val TimeAfterMaximum = builtIn("TIME_AFTER_MAXIMUM", FrameworkCopy.timeAfterMaximum)
  val TimeOutsideOvernightRange =
    builtIn("TIME_OUTSIDE_OVERNIGHT_RANGE", FrameworkCopy.timeOutsideOvernightRange)
  val TimeStepMismatch = builtIn("TIME_STEP_MISMATCH", FrameworkCopy.timeStepMismatch)
  val InvalidInterval = builtIn("INVALID_INTERVAL", FrameworkCopy.invalidInterval)
  val IntervalEndNotAfterStart =
    builtIn("INTERVAL_END_NOT_AFTER_START", FrameworkCopy.intervalEndNotAfterStart)
  val TimeOfDayIntervalEmpty =
    builtIn("TIME_OF_DAY_INTERVAL_EMPTY", FrameworkCopy.timeOfDayIntervalEmpty)
  val DateIntervalLastBeforeFirst =
    builtIn("DATE_INTERVAL_LAST_BEFORE_FIRST", FrameworkCopy.dateIntervalLastBeforeFirst)
  val MonthIntervalLastBeforeFirst =
    builtIn("MONTH_INTERVAL_LAST_BEFORE_FIRST", FrameworkCopy.monthIntervalLastBeforeFirst)
  val InvalidNumber = builtIn("INVALID_NUMBER", FrameworkCopy.invalidNumber)
  val InvalidSliderValue = builtIn("INVALID_SLIDER_VALUE", FrameworkCopy.invalidSliderValue)
  val InvalidMoney = builtIn("INVALID_MONEY", FrameworkCopy.invalidMoney)
  val MoneyPrecision = builtIn("MONEY_PRECISION", FrameworkCopy.moneyPrecision)
  val MoneyOutOfRange = builtIn("MONEY_OUT_OF_RANGE", FrameworkCopy.moneyOutOfRange)
  val InvalidDuration = builtIn("INVALID_DURATION", FrameworkCopy.invalidDuration)
  val DurationOutOfRange = builtIn("DURATION_OUT_OF_RANGE", FrameworkCopy.durationOutOfRange)
  val FileReading = builtIn("FILE_READING", FrameworkCopy.fileReading)
  val FileUnreadable = builtIn("FILE_UNREADABLE", FrameworkCopy.fileUnreadable)
  val FileSingleRequired = builtIn("FILE_SINGLE_REQUIRED", FrameworkCopy.fileSingleRequired)
  val RequiredFieldMissing =
    builtIn(FrameworkErrors.RequiredFieldMissing, FrameworkCopy.requiredFieldMissing)
  val UnknownField = builtIn(FrameworkErrors.UnknownField, FrameworkCopy.unknownField)
  val TypeMismatch = builtIn(FrameworkErrors.TypeMismatch, FrameworkCopy.typeMismatch)
  val InvalidFormat = builtIn("INVALID_FORMAT", FrameworkCopy.invalidFormat)
  val InvalidEnumValue = builtIn(FrameworkErrors.InvalidEnumValue, FrameworkCopy.invalidEnumValue)
  val InvalidSelectValue = builtIn("INVALID_SELECT_VALUE", FrameworkCopy.invalidEnumValue)
  val InvalidForm = builtIn("INVALID_FORM", FrameworkCopy.invalidForm)
  inline def custom[Names <: Tuple](
      inline code: String,
      definition: CopyText[Names]
  ): ValidationCode[Names]
extension [Names <: Tuple](code: ValidationCode[Names])
  inline def args(inline pairs: (String, ArgValue)*): CopyArgs[Names]
enum FieldConstraint:
  case NonBlank
  case MinLength(n: Int)
  case MaxLength(n: Int)
  case Positive
  case NonNegative
  case Between(min: Int, max: Int)
  case Email
  case Url
  case Slug
  case Phone
  case HexColor
object FieldConstraint:
  def validate(
      field: String,
      value: Json,
      constraints: List[FieldConstraint]
  ): List[ValidationError]
  def validateOne(
      field: String,
      value: Json,
      constraint: FieldConstraint
  ): Option[ValidationError]
sealed trait ValidationError:
  def code: ValidationCode[?]
  def message: Message
object ValidationError:
  final case class Field(field: String, code: ValidationCode[?], message: Message)
      extends ValidationError
  object Field:
    def apply(field: String, code: ValidationCode[EmptyTuple]): Field
    def apply[Names <: Tuple](
        field: String,
        code: ValidationCode[Names],
        args: CopyArgs[Names]
    ): Field
  final case class Form(code: ValidationCode[?], message: Message, detail: Option[String] = None)
      extends ValidationError
  object Form:
    def apply(code: ValidationCode[EmptyTuple]): Form
    def apply[Names <: Tuple](code: ValidationCode[Names], args: CopyArgs[Names]): Form
  extension (e: ValidationError)
    def toOperationError: OperationError
trait MarcelValidator[-A]:
  def validate(value: A): List[ValidationError]
object MarcelValidator:
  def apply[A](f: A => List[ValidationError]): MarcelValidator[A]
  def rules[A](rules: ValidationRule[A]*): MarcelValidator[A]
  def none[A]: MarcelValidator[A]
  given default[A]: MarcelValidator[A]
  extension [A](left: MarcelValidator[A])
    def and(right: MarcelValidator[A]): MarcelValidator[A]
final case class ValidationRule[-A](validate: A => List[ValidationError])
object Validate:
  def apply[A]: Builder[A]
  final class Builder[A]:
    inline def field[B](inline selector: A => B): FieldBuilder[A, B]
    def form(code: ValidationCode[EmptyTuple])(predicate: A => Boolean): ValidationRule[A]
    def form[Names <: Tuple](
        code: ValidationCode[Names],
        args: A => CopyArgs[Names]
    )(
        predicate: A => Boolean
    ): ValidationRule[A]
  final case class FieldBuilder[A, B](name: String, get: A => B):
    def satisfies(code: ValidationCode[EmptyTuple])(predicate: B => Boolean): ValidationRule[A]
    def satisfies[Names <: Tuple](
        code: ValidationCode[Names],
        args: B => CopyArgs[Names]
    )(
        predicate: B => Boolean
    ): ValidationRule[A]
    def isAtLeast(other: A => B, code: ValidationCode[EmptyTuple])(using
        ordering: Ordering[B]
    ): ValidationRule[A]
    def isAtLeast[Names <: Tuple](
        other: A => B,
        code: ValidationCode[Names],
        args: (B, B) => CopyArgs[Names]
    )(using ordering: Ordering[B]): ValidationRule[A]
    def isGreaterThan(other: A => B, code: ValidationCode[EmptyTuple])(using
        ordering: Ordering[B]
    ): ValidationRule[A]
    def isGreaterThan[Names <: Tuple](
        other: A => B,
        code: ValidationCode[Names],
        args: (B, B) => CopyArgs[Names]
    )(using ordering: Ordering[B]): ValidationRule[A]
trait MarcelPrimitive[A]:
  def fieldDef(required: Boolean): FieldDef
  def constraints: List[FieldConstraint]
object MarcelPrimitive:
  given localTime: MarcelPrimitive[LocalTime] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
  given yearMonth: MarcelPrimitive[YearMonth] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
  inline def requirePositive[N <: Int & Singleton](inline label: String): Unit
  inline def requireNonNegative[N <: Int & Singleton](inline label: String): Unit
  inline def requireRange[Min <: Int & Singleton, Max <: Int & Singleton](
      inline label: String = "BoundedInt"
  ): Unit
  inline def requireNonEmptyString[S <: String & Singleton](inline label: String): Unit
```

## `framework/shared/core/FrameworkErrors.scala`
_Every error code the framework itself rejects with_

```scala
package marcel.core

object FrameworkErrors:
  inline val Forbidden = "FORBIDDEN"
  inline val RequiresLogin = "REQUIRES_LOGIN"
  inline val NotOwner = "NOT_OWNER"
  inline val NotFound = "NOT_FOUND"
  inline val WriteForbidden = "WRITE_FORBIDDEN"
  inline val ScopesWriteForbidden = "SCOPES_WRITE_FORBIDDEN"
  inline val ScopeGrantEmpty = "SCOPE_GRANT_EMPTY"
  inline val ScopeBudgetExceeded = "SCOPE_BUDGET_EXCEEDED"
  inline val AlreadyBootstrapped = "ALREADY_BOOTSTRAPPED"
  inline val UserDisabled = "USER_DISABLED"
  inline val InvariantViolation = "INVARIANT_VIOLATION"
  inline val InvariantThrew = "INVARIANT_THREW"
  inline val WriteConstraintThrew = "WRITE_CONSTRAINT_THREW"
  inline val RefsExist = "REFS_EXIST"
  inline val UniquenessViolation = "UNIQUENESS_VIOLATION"
  inline val InvalidArgs = "INVALID_ARGS"
  inline val OutdatedPage = "OUTDATED_PAGE"
  inline val EditConflict = "EDIT_CONFLICT"
  inline val Rejected = "REJECTED"
  inline val Unknown = "UNKNOWN"
  inline val Offline = "OFFLINE"
  inline val ServerUnavailable = "SERVER_UNAVAILABLE"
  inline val ReferencedEntityPending = "REFERENCED_ENTITY_PENDING"
  inline val MissingSecret = "MISSING_SECRET"
  inline val HandlerThrew = "HANDLER_THREW"
  inline val FileUploadFailed = "FILE_UPLOAD_FAILED"
  inline val FileUploadConflict = "FILE_UPLOAD_CONFLICT"
  inline val FileUploadNotPerformed = "FILE_UPLOAD_NOT_PERFORMED"
  inline val FileStorageMissing = "FILE_STORAGE_MISSING"
  inline val QueryThrew = "QUERY_THREW"
  inline val InternalError = "INTERNAL_ERROR"
  inline val InternalEventDraft = "INTERNAL_EVENT_DRAFT"
  inline val ClientReqIdConflict = "CLIENT_REQ_ID_CONFLICT"
  inline val InvalidSyncRequest = "INVALID_SYNC_REQUEST"
  inline val CaptureSourceMissing = "CAPTURE_SOURCE_MISSING"
  inline val UnknownCommand = "UNKNOWN_COMMAND"
  inline val UnknownQuery = "UNKNOWN_QUERY"
  inline val InvalidUrl = "INVALID_URL"
  inline val CommandHttpError = "COMMAND_HTTP_ERROR"
  inline val BadQueryResponse = "BAD_QUERY_RESPONSE"
  inline val TransformFieldDecodeFailed = "TRANSFORM_FIELD_DECODE_FAILED"
  inline val RenameFieldCollision = "RENAME_FIELD_COLLISION"
  inline val InvalidEffectLifecycle = "INVALID_EFFECT_LIFECYCLE"
  inline val InvalidJobLifecycle = "INVALID_JOB_LIFECYCLE"
  inline val EmptyEffectReconciliationExplanation = "EMPTY_EFFECT_RECONCILIATION_EXPLANATION"
  inline val EffectNotNeedsManualReconciliation = "EFFECT_NOT_NEEDS_MANUAL_RECONCILIATION"
  inline val UnknownEntity = "UNKNOWN_ENTITY"
  inline val MissingRef = "MISSING_REF"
  inline val RefAlreadyExists = "REF_ALREADY_EXISTS"
  inline val UnknownField = "UNKNOWN_FIELD"
  inline val RequiredFieldMissing = "REQUIRED_FIELD_MISSING"
  inline val TypeMismatch = "TYPE_MISMATCH"
  inline val InvalidEnumValue = "INVALID_ENUM_VALUE"
  inline val RefNotFound = "REF_NOT_FOUND"
  inline val EmptyScopeMutation = "EMPTY_SCOPE_MUTATION"
  inline val UnknownScope = "UNKNOWN_SCOPE"
  inline val SystemEntityNotWritable = "SYSTEM_ENTITY_NOT_WRITABLE"
  inline val FrameworkIdMismatch = "FRAMEWORK_ID_MISMATCH"
  inline val IllegalTransition = "ILLEGAL_TRANSITION"
  inline val TerminalState = "TERMINAL_STATE"
  inline val InvalidInitialState = "INVALID_INITIAL_STATE"
  inline val DeleteForbiddenInState = "DELETE_FORBIDDEN_IN_STATE"
  inline val InvalidTransitionLabel = "INVALID_TRANSITION_LABEL"
  inline val WorkflowStateMissing = "WORKFLOW_STATE_MISSING"
  inline val ImmutableRecordUpdated = "IMMUTABLE_RECORD_UPDATED"
  inline val LifecycleTermsUpdated = "LIFECYCLE_TERMS_UPDATED"
  inline val LifecycleRecordMissingWorkflow = "LIFECYCLE_RECORD_MISSING_WORKFLOW"
  inline val DurableRecordDeleteForbidden = "DURABLE_RECORD_DELETE_FORBIDDEN"
  inline val CapturedFieldMismatch = "CAPTURED_FIELD_MISMATCH"
  inline val TransitionFactCardinality = "TRANSITION_FACT_CARDINALITY"
  inline val TransitionFactNotImmutable = "TRANSITION_FACT_NOT_IMMUTABLE"
  inline val TransitionFactEdgeMismatch = "TRANSITION_FACT_EDGE_MISMATCH"
  inline val OwnerFieldImmutable = "OWNER_FIELD_IMMUTABLE"
  inline val InvalidJobAttempt = "INVALID_JOB_ATTEMPT"
  inline val InvalidJobLeaseRenewal = "INVALID_JOB_LEASE_RENEWAL"
  inline val InvalidJobOutcome = "INVALID_JOB_OUTCOME"
```

