package marcel.forms

import marcel.core.{FieldDef, FrameworkErrors, NumberKind, OperationError}
import marcel.schema.LocalTimeWire
import marcel.values.{HexColor, PhoneNumber, UrlString, YearWeek}

import io.circe.Json
import java.time.{LocalTime, YearMonth}
import marcel.i18n.{Arg, ArgValue, CopyArgs, CopyMacro, CopyText, FrameworkCopy, Message}
import scala.compiletime.{constValue, error}
import scala.quoted.*
import scala.util.Try

/** The machine discriminant of a validation failure, plus the copy DEFINITION its message renders
  * from: `MIN_LENGTH` is what a client branches on, `"Must have at least {min} characters"` is what
  * a person reads. Two codes are equal when their code, English source and context are.
  *
  * `Names` is the definition's placeholder names, carried in the type so a rule that supplies
  * arguments at check time supplies exactly the right ones: `TooManyGuests.args("max" -> limit)` is
  * checked against `{max}` the same way `Message(...)` is.
  */
final case class ValidationCode[Names <: Tuple] private (
    value: String,
    definition: CopyText[Names]
):
  def message: Message = message(Map.empty)

  private[marcel] def message(args: Map[String, Arg]): Message =
    Message.fromChecked(definition, args)

  override def equals(other: Any): Boolean = other match
    case that: ValidationCode[?] => identity == that.identity
    case _ => false

  override def hashCode: Int = identity.##

  private def identity = (value, definition.source, definition.context)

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

  /** An app-declared code and the sentence a person reads when it fires:
    *
    * {{{
    * val tooManyGuests = copy("At most {max} guests")
    * val TooManyGuests = ValidationCode.custom("TOO_MANY_GUESTS", tooManyGuests)
    * }}}
    *
    * There is no overload that takes an English literal, and none that invents a sentence out of
    * the code: a message a person reads belongs in the app's manifest, where it can be translated.
    */
  inline def custom[Names <: Tuple](
      inline code: String,
      definition: CopyText[Names]
  ): ValidationCode[Names] = ${ customImpl[Names]('code, 'definition) }

  private def customImpl[Names <: Tuple: Type](
      code: Expr[String],
      definition: Expr[CopyText[Names]]
  )(using quotes: Quotes): Expr[ValidationCode[Names]] =
    // The UPPER_SNAKE rule is checked here when the code is a literal, and at construction when it
    // is not (`ValidationCode.custom(serverCode, ...)` on the client).
    code.value.foreach(value =>
      validate(value).left.foreach(message => quotes.reflect.report.errorAndAbort(message))
    )
    '{ ValidationCode.fromDefinition($code, $definition) }

  /** What `custom` expands to. Framework-internal (and still reachable from a generated app, since
    * a spliced expression is typed where the macro is defined): the checking is the macro's, and a
    * caller reaching past it would be declaring a code the compiler never saw.
    */
  private[marcel] def fromDefinition[Names <: Tuple](
      code: String,
      definition: CopyText[Names]
  ): ValidationCode[Names] =
    validate(code) match
      case Right(()) => new ValidationCode[Names](code, definition)
      case Left(message) => throw new IllegalArgumentException(message)

  /** The code of a rejection received from the server, kept as sent even when it is not
    * UPPER_SNAKE.
    */
  private[marcel] def fromServer(code: String): ValidationCode[EmptyTuple] =
    new ValidationCode[EmptyTuple](code, FrameworkCopy.actionRejected)

  private def builtIn[Names <: Tuple](
      code: String,
      definition: CopyText[Names]
  ): ValidationCode[Names] =
    new ValidationCode[Names](code, definition)

  private def validate(code: String): Either[String, Unit] =
    if code.isEmpty then Left("ValidationCode cannot be empty")
    else if code.forall(ch => ch.isUpper || ch.isDigit || ch == '_') then Right(())
    else Left(s"ValidationCode must be UPPER_SNAKE_CASE: $code")

extension [Names <: Tuple](code: ValidationCode[Names])
  /** The arguments this code's sentence needs, checked against its `{placeholders}` at compile time
    * — the deferred sibling of `Message(definition, ...)`, for a rule that only knows the value
    * when it runs.
    */
  inline def args(inline pairs: (String, ArgValue)*): CopyArgs[Names] =
    ${ CopyMacro.argsImpl[Names]('pairs) }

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
  private[marcel] case LocalTime
  private[marcel] case YearMonth
  private[marcel] case YearWeek

object FieldConstraint:
  def validate(
      field: String,
      value: Json,
      constraints: List[FieldConstraint]
  ): List[ValidationError] =
    constraints.flatMap(validateOne(field, value, _))

  // complexity-allow: Keep the flat closed constraint dispatch in one match.
  def validateOne(
      field: String,
      value: Json,
      constraint: FieldConstraint
  ): Option[ValidationError] = constraint match
    case NonBlank => validateNonBlank(field, value)
    case MinLength(minimumLength) => validateMinLength(field, value, minimumLength)
    case MaxLength(maximumLength) => validateMaxLength(field, value, maximumLength)
    case Positive => validatePositive(field, value)
    case NonNegative => validateNonNegative(field, value)
    case Between(minimum, maximum) => validateBetween(field, value, minimum, maximum)
    case Email =>
      validateStringShape(field, value, ValidationCode.InvalidEmail)(
        marcel.values.Email.parse(_).isRight
      )
    case Url =>
      validateStringShape(field, value, ValidationCode.InvalidUrl)(UrlString.parse(_).isRight)
    case Slug =>
      validateStringShape(field, value, ValidationCode.InvalidSlug)(
        marcel.values.Slug.parse(_).isRight
      )
    case Phone =>
      validateStringShape(field, value, ValidationCode.InvalidPhone)(
        PhoneNumber.parse(_).isRight
      )
    case HexColor =>
      validateStringShape(field, value, ValidationCode.InvalidHexColor)(
        marcel.values.HexColor.parse(_).isRight
      )
    case LocalTime =>
      validateStringShape(field, value, ValidationCode.TypeMismatch)(
        LocalTimeWire.parse(_).nonEmpty
      )
    case YearMonth =>
      validateStringShape(
        field,
        value,
        ValidationCode.InvalidMonth
      )(raw => Try(java.time.YearMonth.parse(raw)).isSuccess)
    case YearWeek =>
      validateStringShape(field, value, ValidationCode.InvalidWeek)(
        marcel.values.YearWeek.parse(_).isRight
      )

  private def validateNonBlank(field: String, value: Json): Option[ValidationError] =
    value.asString match
      case Some(stringValue) if !stringValue.isBlank => None
      case Some(_) => Some(fieldError(field, ValidationCode.MustBeNonEmpty))
      case None => None

  private def validateMinLength(
      field: String,
      value: Json,
      minimumLength: Int
  ): Option[ValidationError] =
    // A positive minimum implies presence. Keep this aligned with MinLengthString/LengthString.
    value.asString match
      case Some(stringValue) if minimumLength >= 1 && stringValue.isBlank =>
        Some(fieldError(field, ValidationCode.MustBeNonEmpty))
      case Some(stringValue) if stringValue.length >= minimumLength => None
      case Some(_) =>
        Some(
          fieldError(
            field,
            ValidationCode.MinLength,
            Map("min" -> Arg.Number(BigDecimal(minimumLength)))
          )
        )
      case None => None

  private def validateMaxLength(
      field: String,
      value: Json,
      maximumLength: Int
  ): Option[ValidationError] =
    value.asString match
      case Some(stringValue) if stringValue.length <= maximumLength => None
      case Some(_) =>
        Some(
          fieldError(
            field,
            ValidationCode.MaxLength,
            Map("max" -> Arg.Number(BigDecimal(maximumLength)))
          )
        )
      case None => None

  private def validatePositive(field: String, value: Json): Option[ValidationError] =
    validateNumber(field, value, ValidationCode.MustBePositive)(_ > 0)

  private def validateNonNegative(field: String, value: Json): Option[ValidationError] =
    validateNumber(field, value, ValidationCode.MustBeNonNegative)(_ >= 0)

  private def validateNumber(
      field: String,
      value: Json,
      invalidCode: ValidationCode[?]
  )(isAccepted: Double => Boolean): Option[ValidationError] =
    value.asNumber.map(_.toDouble) match
      case Some(numberValue) if isAccepted(numberValue) => None
      case Some(_) => Some(fieldError(field, invalidCode))
      case None => None

  private def validateBetween(
      field: String,
      value: Json,
      minimum: Int,
      maximum: Int
  ): Option[ValidationError] =
    value.asNumber
      .filterNot(_.toBigDecimal.exists(number => number >= minimum && number <= maximum))
      .map(_ => betweenError(field, minimum, maximum))

  private def betweenError(field: String, minimum: Int, maximum: Int): ValidationError =
    fieldError(
      field,
      ValidationCode.MustBeBetween,
      Map("min" -> Arg.Number(BigDecimal(minimum)), "max" -> Arg.Number(BigDecimal(maximum)))
    )

  private def validateStringShape(
      field: String,
      value: Json,
      invalidCode: ValidationCode[?]
  )(isAccepted: String => Boolean): Option[ValidationError] =
    value.asString match
      case Some(stringValue) if isAccepted(stringValue) => None
      case Some(_) => Some(fieldError(field, invalidCode))
      case None => None

  private def fieldError(
      field: String,
      code: ValidationCode[?],
      args: Map[String, Arg] = Map.empty
  ): ValidationError =
    ValidationError.Field.fromRuntimeArgs(field, code, args)

private[marcel] object FieldValueRules:
  /** Rules derived from `fieldDef`, then `constraints`, for one non-null `value`. */
  def validate(
      field: String,
      fieldDef: FieldDef,
      constraints: List[FieldConstraint],
      value: Json
  ): List[ValidationError] =
    wholeNumberError(field, fieldDef, value).toList ++
      FieldConstraint.validate(field, value, constraints)

  private def wholeNumberError(
      field: String,
      fieldDef: FieldDef,
      value: Json
  ): Option[ValidationError] =
    fieldDef match
      case FieldDef.Num(_, NumberKind.Integer, _)
          if value.asNumber.exists(!_.toBigDecimal.exists(_.isWhole)) =>
        Some(ValidationError.Field(field, ValidationCode.MustBeWholeNumber))
      case _ => None

/** A validation failure: where it happened, what kind it is, and the sentence a person reads.
  *
  * The [[Message]] is carried, never re-derived: a rejection that arrives from the SERVER brings
  * the server's own wording (an app's `Errors.scala` message, an invariant's explanation), and
  * rebuilding it from the code alone would replace it with the generic template. Client-side
  * validation builds the message from the code's template through the smart constructors below.
  */
sealed trait ValidationError:
  def code: ValidationCode[?]
  def message: Message

object ValidationError:
  final case class Field(field: String, code: ValidationCode[?], message: Message)
      extends ValidationError

  /** The two ways to build one, and what separates them: a code whose sentence takes no arguments
    * needs nothing else, and a code whose sentence has `{placeholders}` needs a [[CopyArgs]] built
    * through `code.args(...)`, which is where the names are checked. There is deliberately no
    * overload taking a bare `Map`: a map is exactly the unchecked thing `CopyArgs` replaced.
    */
  object Field:
    def apply(field: String, code: ValidationCode[EmptyTuple]): Field =
      Field(field, code, code.message)

    def apply[Names <: Tuple](
        field: String,
        code: ValidationCode[Names],
        args: CopyArgs[Names]
    ): Field = Field(field, code, code.message(args.values))

    /** The framework's own path for arguments whose names are NOT compile-time values: a rejection
      * decoded off the wire, a constraint the schema-form runtime evaluates over a `Json`.
      */
    private[marcel] def fromRuntimeArgs(
        field: String,
        code: ValidationCode[?],
        args: Map[String, Arg]
    ): Field = Field(field, code, code.message(args))

  /** `detail` is operator context (a decoder's failure) that is never rendered to a person. */
  final case class Form(code: ValidationCode[?], message: Message, detail: Option[String] = None)
      extends ValidationError

  object Form:
    def apply(code: ValidationCode[EmptyTuple]): Form = Form(code, code.message)

    def apply[Names <: Tuple](code: ValidationCode[Names], args: CopyArgs[Names]): Form =
      Form(code, code.message(args.values))

    private[marcel] def fromRuntimeArgs(code: ValidationCode[?], args: Map[String, Arg]): Form =
      Form(code, code.message(args))

  extension (e: ValidationError)
    def toOperationError: OperationError = e match
      case Field(field, code, message) => OperationError.Field(field, code.value, message)
      case Form(code, message, detail) => OperationError.Form(code.value, message, detail)

trait MarcelValidator[-A]:
  def validate(value: A): List[ValidationError]

object MarcelValidator:
  def apply[A](f: A => List[ValidationError]): MarcelValidator[A] = (value: A) => f(value)

  def rules[A](rules: ValidationRule[A]*): MarcelValidator[A] =
    (value: A) => rules.toList.flatMap(_.validate(value))

  def none[A]: MarcelValidator[A] = (_: A) => Nil

  // SWALLOWING HAZARD — read before relying on this given. It exists so that types without
  // custom validation need zero ceremony at the summon sites (CommandHandler's `argsValidator`,
  // FormSchema derivation): the search always succeeds, falling back to the no-op. The flip
  // side: a custom validator that is misdeclared (plain `val` instead of `given`) or resolved
  // at the wrong site (an abstract intermediary capturing the implicit while `A` is still
  // abstract — see the per-app `Handler[A]` alias note in CommandHandler's scaladoc) is
  // silently replaced by this no-op. The `derives MarcelEntity` macro compensates: it detects
  // when the summon resolved to this default and fails compilation if a non-summonable
  // MarcelValidator declaration exists near the entity. Don't add new implicit summons of
  // MarcelValidator without thinking about this failure mode.
  //
  // (Why not remove it and put `= MarcelValidator.none[A]` defaults on the using params
  // instead: default values on constructor using params miscompile local subclasses that
  // capture an outer instance — scalac emits a getfield on `uninitializedThis` and the class
  // fails bytecode verification with VerifyError at load time.)
  given default[A]: MarcelValidator[A] = none[A]

  extension [A](left: MarcelValidator[A])
    def and(right: MarcelValidator[A]): MarcelValidator[A] =
      (value: A) => left.validate(value) ++ right.validate(value)

final case class ValidationRule[-A](validate: A => List[ValidationError])

object ValidationRule:
  /** The rule constructors [[Validate]] builds on. Framework-internal because their arguments are a
    * raw map: an app declares a rule through `Validate[A].field(...)`, whose `CopyArgs` is what
    * ties the arguments to the code's `{placeholders}` at compile time.
    */
  private[marcel] def field[A, B](
      name: String,
      get: A => B,
      code: ValidationCode[?],
      args: B => Map[String, Arg] = (_: B) => Map.empty[String, Arg]
  )(
      predicate: B => Boolean
  ): ValidationRule[A] =
    ValidationRule { value =>
      val fieldValue = get(value)
      if predicate(fieldValue) then Nil
      else List(ValidationError.Field.fromRuntimeArgs(name, code, args(fieldValue)))
    }

  private[marcel] def form[A](
      code: ValidationCode[?],
      args: A => Map[String, Arg] = (_: A) => Map.empty[String, Arg]
  )(
      predicate: A => Boolean
  ): ValidationRule[A] =
    ValidationRule { value =>
      if predicate(value) then Nil
      else List(ValidationError.Form.fromRuntimeArgs(code, args(value)))
    }

object Validate:
  def apply[A]: Builder[A] =
    new Builder[A]

  final class Builder[A]:
    inline def field[B](inline selector: A => B): FieldBuilder[A, B] =
      FieldBuilder(FormPath.select(selector).name, selector)

    def form(code: ValidationCode[EmptyTuple])(predicate: A => Boolean): ValidationRule[A] =
      ValidationRule.form[A](code)(predicate)

    /** With the arguments the code's sentence needs — `Copy.tooManyGuests.args("max" -> 10)`, or
      * equivalently `TooManyGuests.args("max" -> 10)`. Checked name by name at compile time.
      */
    def form[Names <: Tuple](
        code: ValidationCode[Names],
        args: A => CopyArgs[Names]
    )(
        predicate: A => Boolean
    ): ValidationRule[A] =
      ValidationRule.form[A](code, value => args(value).values)(predicate)

  final case class FieldBuilder[A, B](name: String, get: A => B):
    def satisfies(code: ValidationCode[EmptyTuple])(predicate: B => Boolean): ValidationRule[A] =
      ValidationRule.field(name, get, code)(predicate)

    /** With the arguments the code's sentence needs, produced from the field's value. */
    def satisfies[Names <: Tuple](
        code: ValidationCode[Names],
        args: B => CopyArgs[Names]
    )(
        predicate: B => Boolean
    ): ValidationRule[A] =
      ValidationRule.field(name, get, code, value => args(value).values)(predicate)

    def isAtLeast(other: A => B, code: ValidationCode[EmptyTuple])(using
        ordering: Ordering[B]
    ): ValidationRule[A] = isAtLeast(other, code, (_, _) => CopyArgs.none)

    def isAtLeast[Names <: Tuple](
        other: A => B,
        code: ValidationCode[Names],
        args: (B, B) => CopyArgs[Names]
    )(using ordering: Ordering[B]): ValidationRule[A] =
      ValidationRule { value =>
        val left = get(value)
        val right = other(value)
        if ordering.gteq(left, right) then Nil
        else List(ValidationError.Field(name, code, args(left, right)))
      }

    def isGreaterThan(other: A => B, code: ValidationCode[EmptyTuple])(using
        ordering: Ordering[B]
    ): ValidationRule[A] = isGreaterThan(other, code, (_, _) => CopyArgs.none)

    def isGreaterThan[Names <: Tuple](
        other: A => B,
        code: ValidationCode[Names],
        args: (B, B) => CopyArgs[Names]
    )(using ordering: Ordering[B]): ValidationRule[A] =
      ValidationRule { value =>
        val left = get(value)
        val right = other(value)
        if ordering.gt(left, right) then Nil
        else List(ValidationError.Field(name, code, args(left, right)))
      }

trait MarcelPrimitive[A]:
  def fieldDef(required: Boolean): FieldDef
  def constraints: List[FieldConstraint]

object MarcelPrimitive:

  /** For an enum whose codec writes a tagged object, which `FieldDef.Enum` does not describe. */
  private[marcel] def taggedEnum[A]: MarcelPrimitive[A] = new MarcelPrimitive[A]:
    def fieldDef(required: Boolean): FieldDef = FieldDef.Json(required)
    def constraints: List[FieldConstraint] = Nil

  /** A recurring wall-clock time: an ISO local-time string; seconds and fraction optional. */
  given localTime: MarcelPrimitive[LocalTime] with
    def fieldDef(required: Boolean): FieldDef = FieldDef.Str(required = required, default = None)
    def constraints: List[FieldConstraint] = List(FieldConstraint.LocalTime)

  /** A calendar month: an ISO `yyyy-MM` string such as `2026-05`. */
  given yearMonth: MarcelPrimitive[YearMonth] with
    def fieldDef(required: Boolean): FieldDef = FieldDef.Str(required = required, default = None)
    def constraints: List[FieldConstraint] = List(FieldConstraint.YearMonth)

  inline def requirePositive[N <: Int & Singleton](inline label: String): Unit =
    inline if constValue[N] <= 0 then error(label + " must be a positive singleton Int")
    else ()

  inline def requireNonNegative[N <: Int & Singleton](inline label: String): Unit =
    inline if constValue[N] < 0 then error(label + " must be a non-negative singleton Int")
    else ()

  inline def requireRange[Min <: Int & Singleton, Max <: Int & Singleton](
      inline label: String = "BoundedInt"
  ): Unit =
    inline if constValue[Min] > constValue[Max] then error(label + " min must be <= max")
    else ()

  inline def requireNonEmptyString[S <: String & Singleton](inline label: String): Unit =
    inline if constValue[S] == "" then error(label + " must be a non-empty singleton String")
    else ()
