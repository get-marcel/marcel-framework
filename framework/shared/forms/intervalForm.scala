package marcel.forms

import marcel.core.*
import marcel.schema.*
import marcel.values.*

import io.circe.{Encoder, Json}
import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import marcel.i18n.Locale
import scala.annotation.{implicitNotFound, unused}
import scala.util.NotGiven

enum IntervalEndpoint:
  case Start, End

// Feedback belongs to `field`, never to an endpoint key.
private[marcel] enum DraftKey:
  case Whole(field: String)
  case Start(field: String)
  case End(field: String, entered: IntervalEnd)

  def field: String

  def endpoint: Option[IntervalEndpoint] =
    this match
      case Whole(_) => None
      case Start(_) => Some(IntervalEndpoint.Start)
      case End(_, _) => Some(IntervalEndpoint.End)

  override def toString: String =
    this match
      case Whole(field) => field
      case Start(field) => s"$field.start"
      case End(field, IntervalEnd.Exclusive) => s"$field.end"
      case End(field, IntervalEnd.Inclusive) => s"$field.last"

private[marcel] object DraftKey:
  def of(field: String, endpoint: IntervalEndpoint, entered: IntervalEnd): DraftKey =
    endpoint match
      case IntervalEndpoint.Start => Start(field)
      case IntervalEndpoint.End => End(field, entered)

  private val endpointKeys: List[String => DraftKey] =
    List(Start(_), End(_, IntervalEnd.Exclusive), End(_, IntervalEnd.Inclusive))

  def parse(key: String): DraftKey =
    val stem = key.take(key.lastIndexOf('.'))
    endpointKeys.map(_(stem)).find(_.toString == key).getOrElse(Whole(key))

/** The editing text a form holds for one field. A custom `FormField` returns `Text`. */
sealed trait FieldDraft:
  private[marcel] def entries(field: String): Map[DraftKey, String]

object FieldDraft:
  final case class Text(raw: String) extends FieldDraft:
    private[marcel] def entries(field: String): Map[DraftKey, String] =
      Map(DraftKey.Whole(field) -> raw)

  private[marcel] final case class Interval(start: String, end: String, entered: IntervalEnd)
      extends FieldDraft:
    private[marcel] def entries(field: String): Map[DraftKey, String] =
      Map(DraftKey.Start(field) -> start, DraftKey.End(field, entered) -> end)

  private[marcel] def empty(fieldDef: FieldDef): FieldDraft =
    IntervalFormKind.of(fieldDef).fold(Text(""))(_.kind.emptyDraft)

@implicitNotFound(
  "${B} binds only its own input: one draft per end for an interval, such as FormUi.dateInterval; one amount for a duration, FormUi.duration"
)
sealed trait SingleDraft[B]

object SingleDraft:
  private type AnyInterval = DateTimeInterval | DateInterval | MonthInterval | TimeOfDayInterval
  private type OwnInput = AnyInterval | PositiveDuration | NonNegativeDuration

  given [B](using NotGiven[B <:< (OwnInput | Option[OwnInput])]): SingleDraft[B] =
    new SingleDraft[B] {}

private[marcel] final class IntervalFormKind[P, V, I <: V](
    definition: Boolean => FieldDef,
    parsePoint: (String, String) => Either[ValidationError.Field, Option[P]],
    formatPoint: P => String,
    entered: IntervalEnd,
    build: (P, P) => Either[IntervalError, I],
    enteredPoints: V => (P, P),
    unreadablePoint: String => ValidationError.Field
)(using encoder: Encoder[I]):
  def formField: FormField[I] =
    new FormField[I]:
      def fieldDef(required: Boolean): FieldDef = definition(required)
      def constraints: List[FieldConstraint] = Nil
      def draft(value: I, @unused locale: Locale): FieldDraft = draftOf(value)

  def draftKeys(field: String): List[DraftKey] =
    List(DraftKey.Start(field), DraftKey.End(field, entered))

  def endpointKey(field: String, endpoint: IntervalEndpoint): DraftKey =
    DraftKey.of(field, endpoint, entered)

  def draftIn(field: String, values: Map[String, String]): Option[FieldDraft.Interval] =
    val start = values.get(DraftKey.Start(field).toString)
    val end = values.get(DraftKey.End(field, entered).toString)
    Option.when(start.isDefined || end.isDefined)(
      FieldDraft.Interval(start.getOrElse(""), end.getOrElse(""), entered)
    )

  def coerce(field: String, draft: FieldDraft.Interval): Either[ValidationError, Option[Json]] =
    for
      first <- parsePoint(field, draft.start)
      second <- parsePoint(field, draft.end)
      json <- (first, second) match
        case (None, None) => Right(None)
        case (Some(startPoint), Some(endPoint)) =>
          build(startPoint, endPoint).left
            .map(error => ValidationError.Field(field, error.code))
            .map(interval => Some(encoder(interval)))
        case _ => Left(ValidationError.Field(field, ValidationCode.InvalidInterval))
    yield json

  def emptyDraft: FieldDraft.Interval = FieldDraft.Interval("", "", entered)

  def pointError(field: String, raw: String, hasBadInput: Boolean): Option[ValidationError.Field] =
    if hasBadInput then Some(unreadablePoint(field)) else parsePoint(field, raw).left.toOption

  private def draftOf(value: V): FieldDraft =
    val (start, end) = enteredPoints(value)
    FieldDraft.Interval(formatPoint(start), formatPoint(end), entered)

  private def withDefault(default: Option[V]): IntervalFormKind.OfField =
    IntervalFormKind.OfField(this, default.map(draftOf))

private[marcel] object IntervalFormKind:
  val dateTimeInterval: IntervalFormKind[Instant, DateTimeInterval, DateTimeInterval] =
    IntervalFormKind(
      FieldDef.DateTimeInterval(_),
      (field, raw) => DateTimeDraft.fromRaw(raw).parse().left.map(_.atField(field)),
      DateTimeDraft.format,
      IntervalEnd.Exclusive,
      DateTimeInterval.exclusive,
      interval => (interval.start, interval.end),
      DateTimeDraftError.Invalid.atField
    )

  private def dateInterval[I <: DateInterval: Encoder](
      entered: IntervalEnd,
      build: (LocalDate, LocalDate) => Either[IntervalError, I],
      enteredEnd: DateInterval => LocalDate
  ): IntervalFormKind[LocalDate, DateInterval, I] =
    IntervalFormKind(
      FieldDef.DateInterval(_, entered),
      (field, raw) => DateDraft.fromRaw(raw).parse().left.map(_.atField(field)),
      _.toString,
      entered,
      build,
      interval => (interval.start, enteredEnd(interval)),
      DateDraftError.Invalid.atField
    )

  val dateInclusive: IntervalFormKind[LocalDate, DateInterval, DateInterval.Inclusive] =
    dateInterval(IntervalEnd.Inclusive, DateInterval.Inclusive.of, _.last)

  val dateExclusive: IntervalFormKind[LocalDate, DateInterval, DateInterval.Exclusive] =
    dateInterval(IntervalEnd.Exclusive, DateInterval.Exclusive.of, _.end)

  private def monthInterval[I <: MonthInterval: Encoder](
      entered: IntervalEnd,
      build: (YearMonth, YearMonth) => Either[IntervalError, I],
      enteredEnd: MonthInterval => YearMonth
  ): IntervalFormKind[YearMonth, MonthInterval, I] =
    IntervalFormKind(
      FieldDef.MonthInterval(_, entered),
      (field, raw) => MonthDraft.fromRaw(raw).parse().left.map(_.atField(field)),
      month => MonthDraft.fromValue(Some(month)).raw,
      entered,
      build,
      interval => (interval.start, enteredEnd(interval)),
      MonthDraftError.Invalid.atField
    )

  val monthInclusive: IntervalFormKind[YearMonth, MonthInterval, MonthInterval.Inclusive] =
    monthInterval(IntervalEnd.Inclusive, MonthInterval.Inclusive.of, _.last)

  val monthExclusive: IntervalFormKind[YearMonth, MonthInterval, MonthInterval.Exclusive] =
    monthInterval(IntervalEnd.Exclusive, MonthInterval.Exclusive.of, _.end)

  val timeOfDayInterval: IntervalFormKind[LocalTime, TimeOfDayInterval, TimeOfDayInterval] =
    IntervalFormKind(
      FieldDef.TimeOfDayInterval(_),
      (field, raw) => TimeDraft.fromRaw(raw).parse().left.map(_.atField(field)),
      LocalTimeWire.format,
      IntervalEnd.Exclusive,
      TimeOfDayInterval.exclusive,
      interval => (interval.start, interval.end),
      TimeDraftError.Invalid.atField
    )

  final case class OfField(kind: IntervalFormKind[?, ?, ?], defaultDraft: Option[FieldDraft])

  /** The ends of a stored interval; `None` for another kind of field or an unreadable value. */
  def draftOf(fieldDef: FieldDef, value: Json): Option[FieldDraft] =
    val holding = fieldDef match
      case field: FieldDef.DateTimeInterval =>
        value.as[DateTimeInterval].toOption.map(held => field.copy(default = Some(held)))
      case field: FieldDef.DateInterval =>
        DateInterval
          .wire(field.end)
          .parse(value.hcursor)
          .toOption
          .map(held => field.copy(default = Some(held)))
      case field: FieldDef.MonthInterval =>
        MonthInterval
          .wire(field.end)
          .parse(value.hcursor)
          .toOption
          .map(held => field.copy(default = Some(held)))
      case field: FieldDef.TimeOfDayInterval =>
        value.as[TimeOfDayInterval].toOption.map(held => field.copy(default = Some(held)))
      case _ => None
    holding.flatMap(of).flatMap(_.defaultDraft)

  def of(fieldDef: FieldDef): Option[OfField] =
    fieldDef match
      case FieldDef.DateTimeInterval(_, default) => Some(dateTimeInterval.withDefault(default))
      case FieldDef.DateInterval(_, IntervalEnd.Inclusive, default) =>
        Some(dateInclusive.withDefault(default))
      case FieldDef.DateInterval(_, IntervalEnd.Exclusive, default) =>
        Some(dateExclusive.withDefault(default))
      case FieldDef.MonthInterval(_, IntervalEnd.Inclusive, default) =>
        Some(monthInclusive.withDefault(default))
      case FieldDef.MonthInterval(_, IntervalEnd.Exclusive, default) =>
        Some(monthExclusive.withDefault(default))
      case FieldDef.TimeOfDayInterval(_, default) => Some(timeOfDayInterval.withDefault(default))
      case FieldDef.Str(_, _) | FieldDef.Num(_, _, _) | FieldDef.Bool(_, _) |
          FieldDef.DateOnly(_, _) | FieldDef.DateTime(_, _) | FieldDef.Money(_, _, _) |
          FieldDef.Duration(_, _) | FieldDef.Enum(_, _, _, _) | FieldDef.Ref(_, _, _) |
          FieldDef.File(_) | FieldDef.Json(_) =>
        None
