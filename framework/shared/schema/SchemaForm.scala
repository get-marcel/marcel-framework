package marcel.schema

import marcel.core.{EntityDef, EntityName, EnumName, FieldDef, NumberKind, RefTo, Version}
import marcel.entity.StoredFileRef
import marcel.forms.{
  MarkedRefusal,
  DateBounds,
  DateDraft,
  DateTimeDraft,
  DraftKey,
  FieldConstraint,
  FieldDraft,
  FieldValueRules,
  IntervalEndpoint,
  IntervalFormKind,
  MarcelPrimitive,
  MonthBounds,
  MonthDraft,
  NumberDraft,
  NumberInputError,
  SingleDraft,
  TimeDraft,
  TimeEditingMode,
  TimeRules,
  ValidationCode,
  ValidationError,
  WeekDraft
}
import marcel.forms.{
  BoundRow,
  EditConflictMessage,
  EditedRow,
  FormPath,
  FormSchema,
  OpenConflict,
  SeenFields
}
import marcel.native.{DurationText, NativeRejection}
import marcel.sync.InputRevisions
import marcel.transport.SeenArgument
import marcel.values.{
  DateInterval,
  DateTimeInterval,
  Email,
  HexColor,
  IntervalField,
  MoneyCents,
  MoneyInputError,
  MoneyText,
  MonthInterval,
  PhoneNumber,
  Slug,
  TimeOfDayInterval,
  UrlString,
  YearWeek
}
import marcel.write.FieldSanity

import io.circe.{Encoder, Json}
import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import java.time.format.{DateTimeFormatter, DateTimeFormatterBuilder, ResolverStyle}
import java.time.temporal.ChronoField
import java.util.concurrent.TimeUnit
import marcel.i18n.{Locale, Message, Messages}
import scala.annotation.unused
import scala.compiletime.{constValue, erasedValue}
import scala.concurrent.duration.FiniteDuration
import scala.deriving.Mirror
import scala.util.{NotGiven, Try}

enum FormInputKind:
  case Text
  case Phone
  case Number
  case Checkbox
  case Date
  case Month
  case Week
  case DateTime
  case Time
  case DateTimeInterval
  case DateInterval
  case MonthInterval
  case TimeOfDayInterval
  case Money
  case Duration
  case Select
  case Ref
  case JsonText

/** Throws `IllegalArgumentException` for a `FieldDef.File`: no form edits a stored file. */
final case class SchemaFormField(
    name: String,
    fieldDef: FieldDef,
    constraints: List[FieldConstraint]
):
  fieldDef match
    case FieldDef.File(_) =>
      throw IllegalArgumentException(s"form field '$name' holds a stored file, which no form edits")
    case _ => ()

  def inputKind: FormInputKind = (fieldDef, constraints) match
    case (FieldDef.Str(_, _), fieldConstraints)
        if fieldConstraints.contains(FieldConstraint.LocalTime) =>
      FormInputKind.Time
    case (FieldDef.Str(_, _), fieldConstraints)
        if fieldConstraints.contains(FieldConstraint.YearMonth) =>
      FormInputKind.Month
    case (FieldDef.Str(_, _), fieldConstraints)
        if fieldConstraints.contains(FieldConstraint.YearWeek) =>
      FormInputKind.Week
    case (FieldDef.Str(_, _), fieldConstraints)
        if fieldConstraints.contains(FieldConstraint.Phone) =>
      FormInputKind.Phone
    case _ => SchemaForm.inputKind(fieldDef)

  def required: Boolean = fieldDef.required

  def refEntity: Option[EntityName] = fieldDef match
    case FieldDef.Ref(_, entity, _) => Some(entity)
    case _ => None

  def currency: Option[String] = fieldDef match
    case FieldDef.Money(_, currency, _) => Some(currency)
    case _ => None

  def defaultValue: Option[Json] = fieldDef.defaultValue

  private[marcel] def defaultDrafts(locale: Locale): Map[String, String] =
    interval match
      case Some(kind) =>
        defaultValue
          .flatMap(kind.draftOfStored)
          .fold(Map.empty)(_.entries(name).map((key, raw) => key.toString -> raw))
      case None =>
        fieldDef match
          case FieldDef.Num(_, _, _) | FieldDef.Money(_, _, _) | FieldDef.DateTime(_, _) |
              FieldDef.Duration(_, _) =>
            defaultValue.map(json => name -> FormField.encodedDraft(fieldDef, json, locale)).toMap
          case _ => Map.empty

  private[marcel] def draftsOf(value: Json, locale: Locale): Map[String, String] =
    val draft =
      if value.isNull then FieldDraft.empty(fieldDef)
      else
        interval
          .flatMap(_.draftOfStored(value))
          .getOrElse(FieldDraft.Text(FormField.encodedDraft(fieldDef, value, locale)))
    draft.entries(name).map((key, raw) => key.toString -> raw)

  // Skips coerce's strip: a plain string default keeps its surrounding spaces.
  private[marcel] def canonical(value: Json, locale: Locale): Json =
    if value.isNull then value
    else coerceNonEmpty(FormField.encodedDraft(fieldDef, value, locale), locale).getOrElse(value)

  private val interval: Option[IntervalFormKind[?, ?, ?]] = IntervalFormKind.of(fieldDef)

  private[marcel] def draftKeys: List[DraftKey] =
    interval.fold(List(DraftKey.Whole(name)))(_.draftKeys(name))

  private[marcel] def endpointKey(endpoint: IntervalEndpoint): Option[DraftKey] =
    interval.map(_.endpointKey(name, endpoint))

  private[marcel] def intervalDraft(values: Map[String, String]): Option[FieldDraft.Interval] =
    interval.flatMap(_.draftIn(name, values))

  private[marcel] def unreadableEndpoint(
      values: Map[String, String],
      hasBadInput: DraftKey => Boolean
  ): Option[ValidationError.Field] =
    interval.flatMap { kind =>
      draftKeys.iterator
        .flatMap(key => kind.pointError(name, values.getOrElse(key.toString, ""), hasBadInput(key)))
        .nextOption()
    }

  def validate(value: Json): List[ValidationError] =
    if value.isNull then
      if required then List(ValidationError.Field(name, ValidationCode.RequiredFieldMissing))
      else Nil
    else
      IntervalField.error(name, fieldDef, value).toList ++
        FieldValueRules.validate(name, fieldDef, constraints, value)

  /** Turn one raw form input into the JSON the codec will read.
    *
    * Trimming happens HERE and only here: a form is the input layer, so `"  "` in a required text
    * field is a missing value (`RequiredFieldMissing`), not a two-character one, and `" ab "`
    * submits as `"ab"`. The domain primitives behind the field are pure constraints that never
    * rewrite (see `NonEmptyString`), which is why the normalization has to sit in front of them.
    * Every field kind is trimmed, not just text: surrounding whitespace is never meaningful in a
    * number, date, enum or JSON textarea either. `strip` rather than `trim`, so what counts as
    * whitespace here is exactly what the blank checks downstream count (`isBlank`,
    * `Character.isWhitespace`) — `trim` stops at U+0020 and would let an ideographic space through
    * to be rejected one layer later with a different code.
    *
    * An interval field has a draft per end, so one `raw` for it is a `TYPE_MISMATCH`.
    */
  def coerce(raw: String, locale: Locale): Either[List[ValidationError], Json] =
    val value = Option(raw).getOrElse("").strip
    if interval.isDefined then Left(typeMismatch)
    else checked(if value.isEmpty then Right(None) else coerceNonEmpty(value, locale).map(Some(_)))

  private[marcel] def coerceIn(
      values: Map[String, String],
      locale: Locale
  ): Option[Either[List[ValidationError], Json]] =
    interval match
      case None => values.get(name).map(coerce(_, locale))
      case Some(kind) =>
        kind
          .draftIn(name, values)
          .map(draft => checked(kind.coerce(name, draft).left.map(List(_))))

  private def checked(
      parsed: Either[List[ValidationError], Option[Json]]
  ): Either[List[ValidationError], Json] =
    parsed.flatMap {
      case None =>
        if required then
          Left(List(ValidationError.Field(name, ValidationCode.RequiredFieldMissing)))
        else Right(Json.Null)
      case Some(json) =>
        validate(json) match
          case Nil => Right(json)
          case errors => Left(errors)
    }

  // complexity-allow: keep one case per FieldDef variant.
  private def coerceNonEmpty(raw: String, locale: Locale): Either[List[ValidationError], Json] =
    fieldDef match
      case FieldDef.Str(_, _) => coerceString(raw)
      case FieldDef.Num(_, _, _) =>
        jsonOrTypeMismatch(NumberDraft.finiteJson(raw))
      case FieldDef.Bool(_, _) =>
        jsonOrTypeMismatch(parseBoolean(raw).map(Json.fromBoolean))
      // These coercions must reject every value their writers reject.
      case FieldDef.DateOnly(_, _) =>
        DateDraft
          .fromRaw(raw)
          .parse()
          .left
          .map(error => List(error.atField(name)))
          .map(_.fold(Json.Null)(date => Json.fromString(date.toString)))
      case FieldDef.DateTime(_, _) =>
        DateTimeDraft
          .fromRaw(raw)
          .parse()
          .left
          .map(error => List(error.atField(name)))
          .map(_.fold(Json.Null)(instant => Json.fromLong(instant.toEpochMilli)))
      case FieldDef.Money(_, _, _) =>
        MoneyText
          .parse["currency"](raw, locale)
          .left
          .map(error => List(error.atField(name)))
          .flatMap {
            case Some(money) if FieldSanity.moneyCentsInRange(money.value) =>
              Right(Json.fromLong(money.value))
            case Some(_) => Left(List(MoneyInputError.OutOfRange.atField(name)))
            case None => Right(Json.Null)
          }
      case FieldDef.Duration(_, _) =>
        DurationText
          .parse(raw, locale)
          .left
          .map(error => List(error.atField(name)))
          .map(_.fold(Json.Null)(duration => Json.fromLong(duration.toMillis)))
      case FieldDef.Enum(_, _, values, _) =>
        values
          .find(_ == raw)
          .map(Json.fromString)
          .toRight(List(ValidationError.Field(name, ValidationCode.InvalidEnumValue)))
      case FieldDef.Ref(_, _, _) => Right(Json.fromString(raw))
      case FieldDef.DateTimeInterval(_, _) | FieldDef.DateInterval(_, _, _) |
          FieldDef.MonthInterval(_, _, _) | FieldDef.TimeOfDayInterval(_, _) | FieldDef.File(_) =>
        Left(typeMismatch)
      case FieldDef.Json(_) => coerceJson(raw)

  private def coerceString(raw: String): Either[List[ValidationError], Json] =
    if constraints.contains(FieldConstraint.YearWeek) then
      YearWeek
        .parse(raw)
        .left
        .map(error => List(error.atField(name)))
        .map(value => Json.fromString(value.toString))
    else if constraints.contains(FieldConstraint.LocalTime) then
      TimeDraft
        .fromRaw(raw)
        .parse()
        .left
        .map(error => List(error.atField(name)))
        .map(
          _.fold(Json.Null)(time => Json.fromString(LocalTimeWire.format(time)))
        )
    else if constraints.contains(FieldConstraint.YearMonth) then
      MonthDraft
        .fromRaw(raw)
        .parse()
        .left
        .map(error => List(error.atField(name)))
        .map(_.fold(Json.Null)(month => Encoder.encodeYearMonth(month)))
    else normalizeString(raw).map(Json.fromString).left.map(List(_))

  private def coerceJson(raw: String): Either[List[ValidationError], Json] =
    io.circe.parser.parse(raw).left.map(_ => typeMismatch)

  private def jsonOrTypeMismatch(json: Option[Json]): Either[List[ValidationError], Json] =
    json.toRight(typeMismatch)

  private def typeMismatch: List[ValidationError] =
    List(ValidationError.Field(name, ValidationCode.TypeMismatch))

  private def normalizeString(raw: String): Either[ValidationError, String] =
    if constraints.contains(FieldConstraint.Email) then
      Email
        .parse(raw)
        .left
        .map(_ => ValidationError.Field(name, ValidationCode.InvalidEmail))
        .map(_.value)
    else if constraints.contains(FieldConstraint.Url) then
      UrlString
        .parse(raw)
        .left
        .map(_ => ValidationError.Field(name, ValidationCode.InvalidUrl))
        .map(_.value)
    else if constraints.contains(FieldConstraint.Slug) then
      Slug
        .parse(raw)
        .left
        .map(_ => ValidationError.Field(name, ValidationCode.InvalidSlug))
        .map(_.value)
    else if constraints.contains(FieldConstraint.Phone) then
      PhoneNumber
        .parse(raw)
        .left
        .map(_ => ValidationError.Field(name, ValidationCode.InvalidPhone))
        .map(_.value)
    else if constraints.contains(FieldConstraint.HexColor) then
      HexColor
        .parse(raw)
        .left
        .map(_ => ValidationError.Field(name, ValidationCode.InvalidHexColor))
        .map(_.value)
    else Right(raw)

  // No trim here: `coerce` already stripped, and these helpers see nothing else.
  private def parseBoolean(raw: String): Option[Boolean] =
    raw.toLowerCase match
      case "true" | "on" | "1" | "yes" => Some(true)
      case "false" | "off" | "0" | "no" => Some(false)
      case _ => None

final case class SchemaForm(entity: SchemaEntityDoc):
  val fields: List[SchemaFormField] =
    entity.fields.toList
      .sortBy(_._1)
      .map { case (name, fieldDef) =>
        SchemaFormField(name, fieldDef, entity.fieldConstraints.getOrElse(name, Nil))
      }

  val fieldsByName: Map[String, SchemaFormField] =
    fields.map(field => field.name -> field).toMap

  private val draftKeys: Set[String] = fields.flatMap(_.draftKeys).map(_.toString).toSet

  require(
    fields.forall(_.draftKeys.forall(key => DraftKey.parse(key.toString) == key)),
    "A form field name cannot end in .start, .end or .last; those keys name interval ends"
  )

  def field(name: String): Option[SchemaFormField] =
    fieldsByName.get(name)

  /** Throws when `name` is not an interval field. */
  private[marcel] def endpointKey(name: String, endpoint: IntervalEndpoint): DraftKey =
    field(name)
      .flatMap(_.endpointKey(endpoint))
      .getOrElse(throw IllegalArgumentException(s"Not an interval field: $name"))

  def validateField(name: String, value: Json): List[ValidationError] =
    field(name) match
      case Some(f) => f.validate(value)
      case None => List(ValidationError.Field(name, ValidationCode.UnknownField))

  def coerceField(name: String, raw: String, locale: Locale): Either[List[ValidationError], Json] =
    field(name) match
      case Some(f) => f.coerce(raw, locale)
      case None => Left(List(ValidationError.Field(name, ValidationCode.UnknownField)))

  def validate(values: Map[String, Json]): List[ValidationError] =
    val unknown =
      values.keysIterator
        .filterNot(fieldsByName.contains)
        .map(name => ValidationError.Field(name, ValidationCode.UnknownField))
        .toList

    val fieldErrors =
      fields.flatMap { field =>
        values.get(field.name) match
          case Some(value) =>
            field.validate(value)
          case None if field.required && field.defaultValue.isEmpty =>
            List(ValidationError.Field(field.name, ValidationCode.RequiredFieldMissing))
          case None =>
            Nil
      }

    unknown ++ fieldErrors

  def coerce(
      values: Map[String, String],
      locale: Locale
  ): Either[List[ValidationError], Map[String, Json]] =
    val unknown =
      values.keysIterator
        .filterNot(draftKeys.contains)
        .map(name => ValidationError.Field(name, ValidationCode.UnknownField))
        .toList

    val coerced = fields.map(field => coerceFieldIn(field, values, locale).map(field.name -> _))

    val errors = unknown ++ coerced.collect { case Left(es) => es }.flatten
    if errors.nonEmpty then Left(errors)
    else Right(coerced.collect { case Right(pair) => pair }.toMap.filterNot(_._2.isNull))

  private[marcel] def coerceFieldIn(
      field: SchemaFormField,
      values: Map[String, String],
      locale: Locale
  ): Either[List[ValidationError], Json] =
    field.coerceIn(values, locale) match
      case Some(result) => result
      case None if field.required && field.defaultValue.isEmpty =>
        Left(List(ValidationError.Field(field.name, ValidationCode.RequiredFieldMissing)))
      case None => Right(field.defaultValue.getOrElse(Json.Null))

trait FormField[A]:
  def fieldDef(required: Boolean): FieldDef
  def constraints: List[FieldConstraint]

  /** Format a typed value for editing; optional absence becomes an empty draft. */
  def draft(value: A, locale: Locale): FieldDraft

object FormField extends LowPriorityFormField:
  given option[A](using field: FormField[A]): FormField[Option[A]] with
    def fieldDef(required: Boolean): FieldDef =
      field.fieldDef(required = false)
    def constraints: List[FieldConstraint] =
      field.constraints
    def draft(value: Option[A], locale: Locale): FieldDraft =
      value.fold(FieldDraft.empty(field.fieldDef(required = false)))(field.draft(_, locale))

  given string: FormField[String] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Str(required = required, default = None)
    def constraints: List[FieldConstraint] =
      Nil

    def draft(value: String, @unused locale: Locale): FieldDraft = FieldDraft.Text(value)

  given int: FormField[Int] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Num(required = required, kind = NumberKind.Integer, default = None)
    def constraints: List[FieldConstraint] =
      Nil

    def draft(value: Int, @unused locale: Locale): FieldDraft = FieldDraft.Text(value.toString)

  given long: FormField[Long] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Num(required = required, kind = NumberKind.Integer, default = None)
    def constraints: List[FieldConstraint] =
      Nil

    def draft(value: Long, @unused locale: Locale): FieldDraft = FieldDraft.Text(value.toString)

  given double: FormField[Double] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Num(required = required, kind = NumberKind.Decimal, default = None)
    def constraints: List[FieldConstraint] =
      Nil

    def draft(value: Double, @unused locale: Locale): FieldDraft = FieldDraft.Text(value.toString)

  given boolean: FormField[Boolean] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Bool(required = required, default = None)
    def constraints: List[FieldConstraint] =
      Nil

    def draft(value: Boolean, @unused locale: Locale): FieldDraft = FieldDraft.Text(value.toString)

  /** Drafts omit zero seconds, matching the native time control's value. */
  given localTime: FormField[LocalTime] with
    def fieldDef(required: Boolean): FieldDef = MarcelPrimitive.localTime.fieldDef(required)
    def constraints: List[FieldConstraint] = MarcelPrimitive.localTime.constraints
    def draft(value: LocalTime, @unused locale: Locale): FieldDraft =
      FieldDraft.Text(LocalTimeWire.format(value))

  given localDate: FormField[LocalDate] with
    def fieldDef(required: Boolean): FieldDef = FieldDef.DateOnly(required)
    def constraints: List[FieldConstraint] = Nil
    def draft(value: LocalDate, @unused locale: Locale): FieldDraft =
      FieldDraft.Text(value.toString)

  given instant: FormField[Instant] with
    def fieldDef(required: Boolean): FieldDef = FieldDef.DateTime(required)
    def constraints: List[FieldConstraint] = Nil
    def draft(value: Instant, @unused locale: Locale): FieldDraft =
      FieldDraft.Text(DateTimeDraft.format(value))

  given json: FormField[Json] with
    def fieldDef(required: Boolean): FieldDef = FieldDef.Json(required)
    def constraints: List[FieldConstraint] = Nil
    def draft(value: Json, @unused locale: Locale): FieldDraft = FieldDraft.Text(value.noSpaces)

  /** Entered as local start and end date-times in `AppTime.zone`. */
  given dateTimeInterval: FormField[DateTimeInterval] = IntervalFormKind.dateTimeInterval.formField

  /** Entered as the first and last days. */
  given dateInclusive: FormField[DateInterval.Inclusive] =
    IntervalFormKind.dateInclusive.formField

  /** Entered as the start day and the day the interval ends. */
  given dateExclusive: FormField[DateInterval.Exclusive] =
    IntervalFormKind.dateExclusive.formField

  /** Entered as the first and last months. */
  given monthInclusive: FormField[MonthInterval.Inclusive] =
    IntervalFormKind.monthInclusive.formField

  /** Entered as the start month and the month the interval ends. */
  given monthExclusive: FormField[MonthInterval.Exclusive] =
    IntervalFormKind.monthExclusive.formField

  /** Entered as start and end times; an end before the start ends the next day, and equal times are
    * refused.
    */
  given timeOfDayInterval: FormField[TimeOfDayInterval] =
    IntervalFormKind.timeOfDayInterval.formField

  given ref[A](using entityDef: EntityDef[A]): FormField[RefTo[A]] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Ref(required = required, entity = entityDef.name)
    def constraints: List[FieldConstraint] =
      Nil
    def draft(value: RefTo[A], @unused locale: Locale): FieldDraft = FieldDraft.Text(value.value)

  /** A Scala 3 `enum` whose cases are parameterless singletons maps to `FieldDef.Enum(values =
    * <case names>)` — the same mapping the `MarcelEntity` macro applies to enum entity fields. This
    * lets a command-args case class hold an enum field (`derives EnumCodec` on the enum for the
    * wire codec) and get a real enum form field (rendered as a select over the case names) instead
    * of the type being silently downgraded to `Int`/`String` because no `FormField` instance
    * resolved.
    *
    * Bounded to `scala.reflect.Enum`, so it never competes with the primitive/`Option`/`RefTo`
    * givens. Enums with parameterized cases have no `EnumCodec` and fail at the codec summon, not
    * here.
    */
  inline given enumField[A <: scala.reflect.Enum](using
      m: Mirror.SumOf[A],
      encoder: Encoder[A]
  ): FormField[A] =
    enumFormField(
      EnumName(constValue[m.MirroredLabel]),
      enumCaseNames[m.MirroredElemLabels],
      encoder
    )

  // Non-inline so the anonymous instance is defined once, not duplicated at every inline site.
  private def enumFormField[A](
      enumName: EnumName,
      values: List[String],
      encoder: Encoder[A]
  ): FormField[A] =
    new FormField[A]:
      def fieldDef(required: Boolean): FieldDef =
        FieldDef.Enum(
          required = required,
          enumName = enumName,
          values = values,
          default = None
        )
      def constraints: List[FieldConstraint] =
        Nil
      def draft(value: A, locale: Locale): FieldDraft =
        FieldDraft.Text(encodedDraft(fieldDef(required = true), encoder(value), locale))

  private[marcel] def encodedDraft(fieldDef: FieldDef, value: Json, locale: Locale): String =
    fieldDef match
      case FieldDef.Money(_, _, _) =>
        val cents = value.asNumber
          .flatMap(_.toLong)
          .getOrElse(
            throw IllegalArgumentException("A money encoder must produce integer cents")
          )
        MoneyText.format(MoneyCents.unsafe["currency"](cents), locale)
      case FieldDef.DateTime(_, _) =>
        val milliseconds = value.asNumber
          .flatMap(_.toLong)
          .getOrElse(
            throw IllegalArgumentException("A date-time encoder must produce epoch milliseconds")
          )
        DateTimeDraft.format(Instant.ofEpochMilli(milliseconds))
      case FieldDef.Duration(_, _) =>
        val milliseconds = value.asNumber
          .flatMap(_.toLong)
          .getOrElse(
            throw IllegalArgumentException("A duration encoder must produce whole milliseconds")
          )
        DurationText.draft(FiniteDuration(milliseconds, TimeUnit.MILLISECONDS), locale)
      case FieldDef.Json(_) => value.noSpaces
      case _ => value.asString.getOrElse(value.noSpaces)

  private inline def enumCaseNames[Labels <: Tuple]: List[String] =
    inline erasedValue[Labels] match
      case _: EmptyTuple => Nil
      case _: (label *: rest) => constValue[label].toString :: enumCaseNames[rest]

trait LowPriorityFormField:
  given fromPrimitive[A](using
      primitive: MarcelPrimitive[A],
      encoder: Encoder[A],
      isNotFile: NotGiven[A =:= StoredFileRef]
  ): FormField[A] with
    def fieldDef(required: Boolean): FieldDef =
      primitive.fieldDef(required)
    def constraints: List[FieldConstraint] =
      primitive.constraints
    def draft(value: A, locale: Locale): FieldDraft =
      FieldDraft.Text(
        FormField.encodedDraft(primitive.fieldDef(required = true), encoder(value), locale)
      )

private[marcel] enum TemporalBounds:
  case Date(value: DateBounds)
  case Month(value: MonthBounds)
  case Time(value: TimeRules)

private[marcel] enum FormErrorOrigin:
  case Input, Native, External, Record

// Plain editor text needs no draft mode.
private[marcel] enum NativeDraftMode:
  case BadInput
  case Text

private[marcel] object NativeDraftMode:
  def of(hasBadInput: Boolean): Option[NativeDraftMode] = Option.when(hasBadInput)(BadInput)

/** `edits` holds only the text set on the form, by typing or by `setDraft` and `setValue`. A field
  * without an edit parses from its `defaultDrafts` text or the row its `Patch` argument edits, or
  * else as its schema default. `reset` drops every edit.
  */
final case class FormHandle[A](
    edits: Map[String, String] = Map.empty,
    private[marcel] val draftModes: Map[String, NativeDraftMode] = Map.empty,
    private[marcel] val rejectedSelectFields: Set[String] = Set.empty,
    private[marcel] val timeEditingModes: Map[String, TimeEditingMode] = Map.empty,
    private[marcel] val temporalBounds: Map[String, TemporalBounds] = Map.empty,
    errors: Map[String, List[ValidationError]] = Map.empty,
    private[marcel] val errorOrigins: Map[String, FormErrorOrigin] = Map.empty,
    formErrors: List[ValidationError] = Nil,
    private[marcel] val leftEndpoints: Map[String, Set[IntervalEndpoint]] = Map.empty,
    submitting: Boolean = false,
    locale: Locale,
    defaultDrafts: Map[String, String] = Map.empty,
    private[marcel] val inputRevisions: InputRevisions = InputRevisions(),
    private[marcel] val editedRows: Map[String, EditedRow] = Map.empty,
    private[marcel] val editConflicts: Map[String, OpenConflict] = Map.empty,
    private[marcel] val seen: SeenFields = SeenFields.unopened,
    private[marcel] val markedRefusals: List[MarkedRefusal] = Nil
):
  private lazy val boundRows: List[BoundRow] = editedRows.values.flatMap(_.bound).toList

  private lazy val confirmedValues: Map[String, Json] = boundRows.flatMap(_.confirmed).toMap

  // While a save is in flight, `seen` is not yet what the save stores.
  private def seenValue(field: String): Option[Json] =
    if submitting then None else editedRows.values.flatMap(_.seen.get(field)).headOption

  private[marcel] lazy val drafts: Map[String, String] =
    defaultDrafts ++ boundRows.flatMap(_.drafts) ++ edits

  private[marcel] def isEditForm: Boolean = editedRows.nonEmpty

  private[marcel] def seenArgument(field: SchemaFormField)(using
      FormSchema[A]
  ): Option[SeenArgument] =
    // An edit that reads as the default may be dropped since.
    val defaults = copy[A](edits = Map.empty)
    def textOf(edits: Map[String, String]): List[String] =
      field.draftKeys.map(_.toString).map(key => edits.getOrElse(key, defaults.draftOrDefault(key)))
    seen.argument(field.name, filled => textOf(filled) == textOf(edits))

  /** The editing text under `field`. An interval field's ends are `<field>.start` and
    * `<field>.end`, or `<field>.last` when its type is an `Inclusive` interval.
    */
  def valueOf(field: String): String =
    drafts.getOrElse(field, "")

  def valueOf[B](field: FormPath[A, B])(using SingleDraft[B]): String =
    valueOf(field.name)

  inline def valueOf[B](inline selector: A => B)(using SingleDraft[B]): String =
    valueOf(FormPath.select(selector))

  private def rejectedSelectError(field: String): ValidationError.Field =
    ValidationError.Field(field, ValidationCode.InvalidSelectValue)

  def errorsOf(field: String): List[ValidationError] =
    val feedback = errors.getOrElse(field, Nil)
    val ownErrors =
      if rejectedSelectFields.contains(field) then
        rejectedSelectError(field) ::
          feedback.filterNot(_.code == ValidationCode.InvalidSelectValue)
      else feedback
    editConflicts.get(field).map(_.error).toList ++ ownErrors

  private[marcel] def textDraftOf(fieldName: String)(using formSchema: FormSchema[A]): String =
    formSchema.form.field(fieldName).map(_.fieldDef) match
      case Some(FieldDef.Str(_, _)) => draftOrDefault(fieldName)
      case _ => valueOf(fieldName)

  private[marcel] def draftOrDefault(field: String)(using formSchema: FormSchema[A]): String =
    drafts
      .get(field)
      .orElse(
        formSchema.form
          .field(field)
          .flatMap(schemaField =>
            schemaField.defaultValue
              .map(default => FormField.encodedDraft(schemaField.fieldDef, default, locale))
          )
      )
      .getOrElse("")

  private[marcel] def hasBadInput(field: String): Boolean =
    draftModes.get(field).contains(NativeDraftMode.BadInput)

  private[marcel] def dateDraftOf(field: String)(using FormSchema[A]): DateDraft =
    DateDraft.stored(draftOrDefault(field), draftModes.get(field))

  private def localFieldErrors(field: String)(using
      formSchema: FormSchema[A]
  ): Option[List[ValidationError]] =
    def pointErrors(parsed: Either[ValidationError, Option[Json]]): List[ValidationError] =
      parsed.fold(
        error => List(error),
        value => formSchema.form.validateField(field, value.getOrElse(Json.Null))
      )
    formSchema.form.field(field).flatMap { definition =>
      definition.inputKind match
        case FormInputKind.Date =>
          Some(
            pointErrors(
              dateDraftOf(field)
                .parse(dateBoundsOf(field))
                .left
                .map(_.atField(field))
                .map(_.map(date => Json.fromString(date.toString)))
            )
          )
        case FormInputKind.Month =>
          Some(
            pointErrors(
              monthDraftOf(field)
                .parse(monthBoundsOf(field))
                .left
                .map(_.atField(field))
                .map(_.map(month => Encoder.encodeYearMonth(month)))
            )
          )
        case FormInputKind.Week =>
          Some(
            pointErrors(
              weekDraftOf(field)
                .parse()
                .left
                .map(_.atField(field))
                .map(_.map(week => Json.fromString(week.toString)))
            )
          )
        case FormInputKind.DateTime =>
          Some(
            pointErrors(
              dateTimeDraftOf(field)
                .parse()
                .left
                .map(_.atField(field))
                .map(_.map(instant => Json.fromLong(instant.toEpochMilli)))
            )
          )
        case FormInputKind.DateTimeInterval | FormInputKind.DateInterval |
            FormInputKind.MonthInterval | FormInputKind.TimeOfDayInterval =>
          Some(intervalErrors(definition))
        case FormInputKind.Text | FormInputKind.Phone =>
          Some(formSchema.form.coerceFieldIn(definition, drafts, locale).left.getOrElse(Nil))
        case FormInputKind.Number =>
          Some(
            if hasBadInput(field) then List(NumberInputError.Invalid.atField(field))
            else formSchema.form.coerceFieldIn(definition, drafts, locale).left.getOrElse(Nil)
          )
        case _ => None
    }

  private def intervalErrors(definition: SchemaFormField)(using
      formSchema: FormSchema[A]
  ): List[ValidationError] =
    unreadableEndpointOf(definition) match
      case Some(error) => List(error)
      case None if hasSettledEnds(definition) =>
        formSchema.form.coerceFieldIn(definition, drafts, locale).left.getOrElse(Nil)
      case None => Nil

  private def hasSettledEnds(definition: SchemaFormField): Boolean =
    val draft = definition.intervalDraft(drafts)
    val left = leftEndpoints.getOrElse(definition.name, Set.empty)
    (left.contains(IntervalEndpoint.Start) || draft.exists(!_.start.isBlank)) &&
    (left.contains(IntervalEndpoint.End) || draft.exists(!_.end.isBlank))

  private def unreadableEndpointOf(definition: SchemaFormField): Option[ValidationError.Field] =
    definition.unreadableEndpoint(drafts, key => hasBadInput(key.toString))

  private[marcel] def dateBoundsOf(field: String): DateBounds =
    temporalBounds.get(field) match
      case Some(TemporalBounds.Date(bounds)) => bounds
      case _ => DateBounds()

  private[marcel] def numberDraftOf(field: String): NumberDraft =
    NumberDraft.fromNative(valueOf(field), hasBadInput(field))

  private[marcel] def dateTimeDraftOf(field: String): DateTimeDraft =
    DateTimeDraft.fromNative(valueOf(field), hasBadInput(field))

  private[marcel] def monthDraftOf(field: String)(using FormSchema[A]): MonthDraft =
    MonthDraft.stored(draftOrDefault(field), draftModes.get(field))

  private[marcel] def weekDraftOf(field: String)(using FormSchema[A]): WeekDraft =
    WeekDraft.fromNative(draftOrDefault(field), hasBadInput(field))

  private[marcel] def monthBoundsOf(field: String): MonthBounds =
    temporalBounds.get(field) match
      case Some(TemporalBounds.Month(bounds)) => bounds
      case _ => MonthBounds()

  private[marcel] def timeDraftOf(field: String)(using FormSchema[A]): TimeDraft =
    if hasBadInput(field) then
      val renderedRules = timeEditingModes.get(field) match
        case Some(TimeEditingMode.Native(rules)) => rules
        case _ => timeRulesOf(field)
      TimeDraft.NativeBadInput(renderedRules)
    else
      val raw = draftOrDefault(field)
      timeEditingModes.get(field) match
        case Some(TimeEditingMode.Native(renderedRules)) =>
          TimeDraft.NativeEditing(raw, renderedRules)
        case Some(TimeEditingMode.Text) => TimeDraft.Text(raw)
        case Some(TimeEditingMode.TextEditing) => TimeDraft.TextEditing(raw)
        case None => TimeDraft.fromRaw(raw)

  private[marcel] def timeRulesOf(field: String): TimeRules =
    temporalBounds.get(field) match
      case Some(TemporalBounds.Time(rules)) => rules
      case _ => TimeRules()

  def errorsOf[B](field: FormPath[A, B]): List[ValidationError] =
    errorsOf(field.name)

  inline def errorsOf[B](inline selector: A => B): List[ValidationError] =
    errorsOf(FormPath.select(selector))

  /** Replace editing text exactly; parsing happens on validation or submit. Date, month and
    * date-time controls discard their native segments on the next render. An interval field's ends
    * take the keys `<field>.start` and `<field>.end`, or `<field>.last` for the last day or month
    * of an `Inclusive` interval. Their feedback stays under `<field>`.
    */
  def setDraft(field: String, raw: String): FormHandle[A] =
    val key = DraftKey.parse(field)
    replaceDrafts(key.field, Map(key -> raw))

  private def replaceDrafts(field: String, replaced: Map[DraftKey, String]): FormHandle[A] =
    val keys = replaced.keySet.map(_.toString)
    val replacedEdits = edits ++ replaced.map((key, raw) => key.toString -> raw)
    copy(
      inputRevisions = keys.foldLeft(inputRevisions)(_.replace(_)),
      edits = replacedEdits,
      draftModes = draftModes -- keys,
      rejectedSelectFields = rejectedSelectFields - field,
      timeEditingModes = timeEditingModes -- keys,
      errors = errors - field,
      errorOrigins = errorOrigins - field,
      editConflicts = editConflicts - field,
      formErrors = Nil,
      leftEndpoints = leftEndpoints - field,
      seen = seen.filled(field, FormHandle.editsOf(field, replacedEdits))
    ).withoutRefusalsOf(field)

  private[marcel] def holdStored(field: SchemaFormField, value: Json): FormHandle[A] =
    replaceDrafts(
      field.name,
      field.draftsOf(value, locale).map((key, raw) => DraftKey.parse(key) -> raw)
    )

  /** Drop the edit of a row's field, which shows its row again. */
  private[marcel] def withoutEdit(field: SchemaFormField): FormHandle[A] =
    val keys = field.draftKeys.map(_.toString)
    dropEdits(keys)
      .copy(
        inputRevisions = keys.foldLeft(inputRevisions)(_.replace(_)),
        rejectedSelectFields = rejectedSelectFields - field.name,
        timeEditingModes = timeEditingModes -- keys,
        errors = errors - field.name,
        errorOrigins = errorOrigins - field.name,
        editConflicts = editConflicts - field.name,
        formErrors = Nil
      )
      .withoutRefusalsOf(field.name)

  def setDraft[B](field: FormPath[A, B], raw: String)(using SingleDraft[B]): FormHandle[A] =
    setDraft(field.name, raw)

  inline def setDraft[B](inline selector: A => B, raw: String)(using
      SingleDraft[B]
  ): FormHandle[A] =
    setDraft(FormPath.select(selector), raw)

  private[marcel] def setNativeDraft(
      key: DraftKey,
      raw: String,
      hasBadInput: Boolean
  ): FormHandle[A] =
    setNativeDraft(key, raw, NativeDraftMode.of(hasBadInput))

  private[marcel] def setNativeDraft(
      key: DraftKey,
      raw: String,
      mode: Option[NativeDraftMode]
  ): FormHandle[A] =
    val draftKey = key.toString
    presentNativeDraft(key, mode)
      .copy(
        edits = edits + (draftKey -> raw),
        rejectedSelectFields = rejectedSelectFields - key.field,
        timeEditingModes = timeEditingModes - draftKey,
        errors = errors - key.field,
        errorOrigins = errorOrigins - key.field,
        editConflicts = editConflicts - key.field,
        formErrors = Nil,
        seen = seen.edited(key.field)
      )
      .withoutRefusalsOf(key.field)

  private[marcel] def presentNativeDraft(
      key: DraftKey,
      mode: Option[NativeDraftMode]
  ): FormHandle[A] =
    val draftKey = key.toString
    copy(draftModes = mode.fold(draftModes - draftKey)(draftModes.updated(draftKey, _)))

  private[marcel] def leaveEndpoint(key: DraftKey): FormHandle[A] =
    key.endpoint.fold(this)(endpoint =>
      copy(leftEndpoints =
        leftEndpoints.updated(
          key.field,
          leftEndpoints.getOrElse(key.field, Set.empty) + endpoint
        )
      )
    )

  private[marcel] def captureTimeFocus(key: DraftKey, draft: TimeDraft): FormHandle[A] =
    draft.editingMode.fold(this)(mode =>
      copy(timeEditingModes = timeEditingModes.updated(key.toString, mode))
    )

  private[marcel] def setTimeDraft(key: DraftKey, draft: TimeDraft): FormHandle[A] =
    val next = setNativeDraft(key, draft.raw, draft.hasBadInput)
    next.presentTimeDraft(key, draft)

  private[marcel] def presentTimeDraft(key: DraftKey, draft: TimeDraft): FormHandle[A] =
    copy(timeEditingModes =
      draft.editingMode.fold(timeEditingModes - key.toString)(mode =>
        timeEditingModes.updated(key.toString, mode)
      )
    )

  private[marcel] def restorePendingEdits(pendingEdits: Map[String, String]): FormHandle[A] =
    copy(
      inputRevisions = inputRevisions.reset,
      edits = pendingEdits,
      draftModes = Map.empty,
      timeEditingModes = Map.empty,
      errorOrigins = Map.empty
    )

  private[marcel] def rejectSelect(field: String): FormHandle[A] =
    val error = rejectedSelectError(field)
    copy(
      rejectedSelectFields = rejectedSelectFields + field,
      errors = errors.updated(field, List(error)),
      errorOrigins = errorOrigins - field,
      formErrors = Nil
    )

  // Only the browser's form gate enforces HTML constraint attributes.
  private[marcel] def validateNative(field: String, rejection: NativeRejection)(using
      FormSchema[A]
  ): FormHandle[A] =
    val validated = validateField(field)
    if validated.errors.contains(field) then validated
    else
      validated.copy(
        errors = validated.errors.updated(field, List(rejection.atField(field))),
        errorOrigins = validated.errorOrigins.updated(field, FormErrorOrigin.Native)
      )

  private[marcel] def hasNativeError(field: String): Boolean =
    errorOrigins.get(field).contains(FormErrorOrigin.Native)

  private[marcel] def retireNativeError(field: String): FormHandle[A] =
    if hasNativeError(field) then copy(errors = errors - field, errorOrigins = errorOrigins - field)
    else this

  /** Configure inclusive limits for one date field. Current limits apply on every parse. */
  def withDateBounds(
      field: FormPath[A, LocalDate | Option[LocalDate]],
      bounds: DateBounds
  ): FormHandle[A] =
    copy(temporalBounds = temporalBounds.updated(field.name, TemporalBounds.Date(bounds)))

  inline def withDateBounds(
      inline selector: A => LocalDate | Option[LocalDate],
      bounds: DateBounds
  ): FormHandle[A] =
    withDateBounds(FormPath.select(selector), bounds)

  /** Configure inclusive limits for one month field. Current limits apply on every parse. */
  def withMonthBounds(
      field: FormPath[A, YearMonth | Option[YearMonth]],
      bounds: MonthBounds
  ): FormHandle[A] =
    copy(temporalBounds = temporalBounds.updated(field.name, TemporalBounds.Month(bounds)))

  inline def withMonthBounds(
      inline selector: A => YearMonth | Option[YearMonth],
      bounds: MonthBounds
  ): FormHandle[A] =
    withMonthBounds(FormPath.select(selector), bounds)

  /** Configure bounds and step checked whenever this form is parsed. */
  def withTimeRules(
      field: FormPath[A, LocalTime | Option[LocalTime]],
      rules: TimeRules
  ): FormHandle[A] =
    copy(temporalBounds = temporalBounds.updated(field.name, TemporalBounds.Time(rules)))

  inline def withTimeRules(
      inline selector: A => LocalTime | Option[LocalTime],
      rules: TimeRules
  ): FormHandle[A] =
    withTimeRules(FormPath.select(selector), rules)

  /** Set a field from its domain value using the form's editing format and locale, as an edit that
    * reset drops.
    */
  def setValue[B, V](field: FormPath[A, B], value: V)(using
      valueType: V <:< B,
      formField: FormField[B]
  ): FormHandle[A] =
    replaceDrafts(field.name, formField.draft(valueType(value), locale).entries(field.name))

  inline def setValue[B, V](inline selector: A => B, value: V)(using
      V <:< B,
      FormField[B]
  ): FormHandle[A] =
    setValue(FormPath.select(selector), value)

  /** Install external feedback; unchanged date, month, date-time or time checks retain it when they
    * find no error.
    */
  def withErrors(errors: List[ValidationError]): FormHandle[A] =
    replaceErrors(errors, FormErrorOrigin.External)

  private[marcel] def withRefusals(
      refusals: List[MarkedRefusal],
      errors: List[ValidationError]
  ): FormHandle[A] =
    withErrors(refusals.flatMap(_.errors) ++ errors).copy(markedRefusals = refusals)

  /** Moves each message to a field the page shows. When it shows none, a message that the command
    * chose joins the general errors.
    */
  private[marcel] def spokenOutside(unshown: Set[String]): FormHandle[A] =
    val (hidden, shown) =
      markedRefusals.partitionMap(refusal => refusal.spokenOutside(unshown).toRight(refusal))
    val (moved, unexplained) = hidden.partition(_.isChosen)
    moved
      .foldLeft(this)(_.withoutErrorsOf(_))
      .copy(
        markedRefusals = shown ++ unexplained,
        formErrors =
          formErrors ++ moved.map(refusal => ValidationError.Form(refusal.code, refusal.message))
      )

  /** Whether `field`, which the page does not show, has an error that shows nowhere else. */
  private[marcel] def isUnexplained(field: String): Boolean =
    errorsOf(field).exists(error =>
      !markedRefusals.exists(refusal => refusal.isChosen && refusal.isSilent(error))
    )

  // One edit answers the whole refusal, so no field stays marked without a message.
  private def withoutRefusalsOf(field: String): FormHandle[A] =
    val (answered, open) = markedRefusals.partition(_.fields.contains(field))
    answered.foldLeft(copy(markedRefusals = open))(_.withoutErrorsOf(_))

  private def withoutErrorsOf(refusal: MarkedRefusal): FormHandle[A] =
    val remaining = refusal.fields.foldLeft(errors)((current, field) =>
      current.updatedWith(field)(
        _.map(_.filterNot(_ == refusal.errorAt(field))).filter(_.nonEmpty)
      )
    )
    copy(
      errors = remaining,
      errorOrigins = errorOrigins -- refusal.fields.filterNot(remaining.contains)
    )

  private[marcel] def withLocalErrors(errors: List[ValidationError]): FormHandle[A] =
    replaceErrors(errors, FormErrorOrigin.Input)

  private def replaceErrors(
      errors: List[ValidationError],
      origin: FormErrorOrigin
  ): FormHandle[A] =
    val fieldErrors = FormHandle.byField(errors)
    val selectErrors = rejectedSelectFields
      .map(field => field -> List(rejectedSelectError(field)))
      .toMap
    copy(
      errors = fieldErrors ++ selectErrors,
      formErrors = FormHandle.byForm(errors),
      errorOrigins = fieldErrors.keysIterator.map(_ -> origin).toMap,
      markedRefusals = Nil
    )

  def clearErrors: FormHandle[A] =
    withLocalErrors(Nil)

  /** Drop every edit and replace controls; retain locale, default drafts, edited rows and current
    * bounds.
    */
  def reset: FormHandle[A] =
    new FormHandle[A](
      inputRevisions = inputRevisions.reset,
      temporalBounds = temporalBounds,
      locale = locale,
      defaultDrafts = defaultDrafts,
      editedRows = editedRows
    )

  private[marcel] def settled(field: String)(using formSchema: FormSchema[A]): FormHandle[A] =
    formSchema.form.field(field).fold(this) { definition =>
      val keys = definition.draftKeys.map(_.toString)
      def coercedIn(values: Map[String, String]): Option[Json] =
        formSchema.form.coerceFieldIn(definition, values, locale).toOption
      def canonicalIn(values: Map[String, String]): Option[Json] =
        coercedIn(values).map(definition.canonical(_, locale))
      val isAtBaseline = formSchema.patchFields.get(field) match
        case Some(patchField) =>
          val baselines = confirmedValues.get(field) ++ seenValue(field)
          coercedIn(drafts)
            .flatMap(patchField.canonical)
            .exists(edited => baselines.exists(patchField.schemaField.isSame(edited, _)))
        case None =>
          val edited = canonicalIn(drafts)
          edited.isDefined && edited == canonicalIn(defaultDrafts)
      if keys.exists(edits.contains) && !keys.exists(hasBadInput) && isAtBaseline then
        dropEdits(keys).copy(editConflicts = editConflicts - field)
      else this
    }

  private[marcel] def settledAll(using FormSchema[A]): FormHandle[A] =
    edits.keySet.map(DraftKey.parse(_).field).foldLeft(this)(_.settled(_))

  private[marcel] def withoutSaved(saved: Map[String, String]): FormHandle[A] =
    dropEdits(saved.keys.filter(key => edits.get(key) == saved.get(key)))

  private def dropEdits(keys: Iterable[String]): FormHandle[A] =
    copy(edits = edits -- keys, draftModes = draftModes -- keys)

  private[marcel] def isUntouchedRowField(field: String)(using formSchema: FormSchema[A]): Boolean =
    formSchema.patchFields.contains(field) && !rejectedSelectFields.contains(field) &&
      !hasEdit(field)

  private def hasEdit(field: String)(using formSchema: FormSchema[A]): Boolean =
    formSchema.form.field(field).exists(_.draftKeys.exists(key => edits.contains(key.toString)))

  private[marcel] def isInEditConflict(field: String): Boolean =
    editConflicts.contains(field)

  /** Whether the refusal of the last save still waits for the person. */
  private[marcel] def hasEditConflict: Boolean =
    editConflicts.nonEmpty || formErrors.exists(EditConflictMessage.isEditConflict)

  // None until the row that caused the refusal reaches this client.
  private[marcel] def newerValue(field: String): Option[Json] =
    for
      conflict <- editConflicts.get(field)
      rested <- conflict.refusedOver
      shown <- boundRows.flatMap(_.shown.get(field)).headOption
      if shown != rested
    yield shown

  private[marcel] def withBoundRow(argument: String, row: BoundRow, messages: Messages)(using
      formSchema: FormSchema[A]
  ): FormHandle[A] =
    editedRows.get(argument).fold(this) { edited =>
      // In a conflict the person sees the new value, so the next save rests on it.
      val current = edited.boundTo(row, path => hasEdit(path) && !isInEditConflict(path))
      val bound: FormHandle[A] = copy(editedRows = editedRows.updated(argument, current))
      bound.copy(editConflicts = editConflicts.map {
        case (path, conflict) if row.shown.contains(path) =>
          val message = bound.conflictMessage(path, messages)
          path -> conflict.copy(error = conflict.error.copy(message = message))
        case other => other
      })
    }

  private def conflictMessage(path: String, messages: Messages)(using
      formSchema: FormSchema[A]
  ): Message =
    formSchema.form
      .field(path)
      .zip(newerValue(path))
      .fold(EditConflictMessage.changedElsewhere)((definition, newer) =>
        EditConflictMessage.of(definition, newer, messages)
      )

  def parse(using formSchema: FormSchema[A]): Either[List[ValidationError], A] =
    val temporalFields = temporalBounds.keySet ++ draftModes.keySet.filter(hasBadInput)
    val temporalFailures = temporalFields.toList.flatMap { fieldName =>
      formSchema.form.field(fieldName).map(_.inputKind) match
        case Some(FormInputKind.Date) =>
          dateDraftOf(fieldName)
            .parse(dateBoundsOf(fieldName))
            .left
            .toOption
            .map(_.atField(fieldName))
        case Some(FormInputKind.Month) =>
          monthDraftOf(fieldName)
            .parse(monthBoundsOf(fieldName))
            .left
            .toOption
            .map(_.atField(fieldName))
        case Some(FormInputKind.Week) =>
          weekDraftOf(fieldName).parse().left.toOption.map(_.atField(fieldName))
        case Some(FormInputKind.Time) =>
          timeDraftOf(fieldName)
            .parse(timeRulesOf(fieldName))
            .left
            .toOption
            .map(_.atField(fieldName))
        case Some(FormInputKind.DateTime) =>
          dateTimeDraftOf(fieldName).parse().left.toOption.map(_.atField(fieldName))
        case Some(FormInputKind.Number) =>
          numberDraftOf(fieldName).parse().left.toOption.map(_.atField(fieldName))
        case _ => None
    }
    val endpointFailures = formSchema.form.fields.flatMap(unreadableEndpointOf)
    val selectFailures = rejectedSelectFields.toList.sorted.map(field => rejectedSelectError(field))
    val inputFailures = (temporalFailures ++ endpointFailures ++ selectFailures)
      .filterNot(failure => isUntouchedRowField(failure.field))
    val invalidInputFields = inputFailures.map(_.field).toSet
    formSchema.parseBound(drafts, edits.keySet, editedRows, locale) match
      case Right(value) if inputFailures.isEmpty => Right(value)
      case Right(_) => Left(inputFailures)
      case Left(schemaErrors) =>
        val remaining = schemaErrors.filter {
          case ValidationError.Field(field, _, _) => !invalidInputFields.contains(field)
          case ValidationError.Form(_, _, _) => true
        }
        Left(inputFailures ++ remaining)

  private[marcel] def validateField(
      field: String
  )(using formSchema: FormSchema[A]): FormHandle[A] =
    val fieldErrors = localFieldErrors(field).getOrElse {
      parse.left.toOption.toList.flatten.collect {
        case error @ ValidationError.Field(`field`, _, _) => error
      }
    }
    validateField(field, fieldErrors)

  private[marcel] def validateField(
      field: String,
      fieldErrors: List[ValidationError]
  ): FormHandle[A] =
    val shouldRetainFeedback = fieldErrors.isEmpty && errorOrigins.get(field).exists {
      case FormErrorOrigin.External => true
      case FormErrorOrigin.Record => true
      case FormErrorOrigin.Input | FormErrorOrigin.Native => false
    }
    if shouldRetainFeedback then this
    else
      copy(
        errors = if fieldErrors.isEmpty then errors - field else errors.updated(field, fieldErrors),
        errorOrigins =
          if fieldErrors.isEmpty then errorOrigins - field
          else errorOrigins.updated(field, FormErrorOrigin.Input)
      )

  def validate(using formSchema: FormSchema[A]): FormHandle[A] =
    parse match
      case Right(_) => clearErrors
      case Left(errors) =>
        val validated = withLocalErrors(errors)
        validated.copy(errorOrigins = validated.errorOrigins.map { case (field, origin) =>
          field -> (if localFieldErrors(field).exists(_.isEmpty) then FormErrorOrigin.Record
                    else origin)
        })

object FormHandle:
  def apply[A](locale: Locale)(using formSchema: FormSchema[A]): FormHandle[A] =
    val defaultDrafts = formSchema.form.fields.flatMap(_.defaultDrafts(locale)).toMap
    new FormHandle[A](locale = locale, defaultDrafts = defaultDrafts)

  private[marcel] def editsOf(field: String, edits: Map[String, String]): Map[String, String] =
    edits.filter((key, _) => DraftKey.parse(key).field == field)

  private def byField(errors: List[ValidationError]): Map[String, List[ValidationError]] =
    errors
      .collect { case error @ ValidationError.Field(field, _, _) => field -> error }
      .groupMap(_._1)(_._2)

  private def byForm(errors: List[ValidationError]): List[ValidationError] =
    errors.collect { case error @ ValidationError.Form(_, _, _) => error }

object SchemaForm:
  def from(schema: SchemaDoc, entity: EntityName): Either[String, SchemaForm] =
    schema.entities
      .find(_.name == entity)
      .map(entityDoc => SchemaForm(entityDoc))
      .toRight(s"unknown entity: ${entity.value}")

  def required(schema: SchemaDoc, entity: EntityName): SchemaForm =
    from(schema, entity) match
      case Right(form) => form
      case Left(message) => throw new IllegalArgumentException(message)

  def fromEntityDef[A](entityDef: EntityDef[A], version: Version = Version(1)): SchemaForm =
    SchemaForm(SchemaEntityDoc.fromEntityDef(entityDef, version))

  // complexity-allow: keep one case per FieldDef variant.
  private[marcel] def inputKind(fieldDef: FieldDef): FormInputKind = fieldDef match
    case FieldDef.Str(_, _) => FormInputKind.Text
    case FieldDef.Num(_, _, _) => FormInputKind.Number
    case FieldDef.Bool(_, _) => FormInputKind.Checkbox
    case FieldDef.DateOnly(_, _) => FormInputKind.Date
    case FieldDef.DateTime(_, _) => FormInputKind.DateTime
    case FieldDef.Money(_, _, _) => FormInputKind.Money
    case FieldDef.Duration(_, _) => FormInputKind.Duration
    case FieldDef.Enum(_, _, _, _) => FormInputKind.Select
    case FieldDef.Ref(_, _, _) => FormInputKind.Ref
    case FieldDef.File(_) => throw IllegalStateException("SchemaFormField refuses a file field")
    case FieldDef.DateTimeInterval(_, _) => FormInputKind.DateTimeInterval
    case FieldDef.DateInterval(_, _, _) => FormInputKind.DateInterval
    case FieldDef.MonthInterval(_, _, _) => FormInputKind.MonthInterval
    case FieldDef.TimeOfDayInterval(_, _) => FormInputKind.TimeOfDayInterval
    case FieldDef.Json(_) => FormInputKind.JsonText

private[marcel] object LocalTimeWire:
  private val parser: DateTimeFormatter =
    new DateTimeFormatterBuilder()
      .parseCaseSensitive()
      .appendValue(ChronoField.HOUR_OF_DAY, 2)
      .appendLiteral(':')
      .appendValue(ChronoField.MINUTE_OF_HOUR, 2)
      .optionalStart()
      .appendLiteral(':')
      .appendValue(ChronoField.SECOND_OF_MINUTE, 2)
      .optionalStart()
      .appendFraction(ChronoField.NANO_OF_SECOND, 1, 9, true)
      .optionalEnd()
      .optionalEnd()
      .toFormatter(java.util.Locale.ROOT)
      .withResolverStyle(ResolverStyle.STRICT)

  def parse(raw: String): Option[LocalTime] =
    Option(raw).flatMap(value => Try(LocalTime.parse(value, parser)).toOption)

  def format(value: LocalTime): String =
    value.toString
