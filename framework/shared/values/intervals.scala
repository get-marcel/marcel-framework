package marcel.values

import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.schema.*

import io.circe.{Decoder, DecodingFailure, Encoder, HCursor, Json}

import java.time.temporal.ChronoUnit
import java.time.{Duration, Instant, LocalDate, LocalTime, YearMonth}

/** Why an interval cannot be built. Every interval is half-open `[start, end)` and never empty. */
enum IntervalError(val code: ValidationCode[EmptyTuple]):
  case EndNotAfterStart extends IntervalError(ValidationCode.IntervalEndNotAfterStart)
  case TimeOfDayIntervalEmpty extends IntervalError(ValidationCode.TimeOfDayIntervalEmpty)

  /** Only an `Inclusive.of` constructor reports these; `Exclusive.of` reports [[EndNotAfterStart]].
    */
  case DateIntervalLastBeforeFirst extends IntervalError(ValidationCode.DateIntervalLastBeforeFirst)
  case MonthIntervalLastBeforeFirst
      extends IntervalError(ValidationCode.MonthIntervalLastBeforeFirst)

/** Which end a person names for an interval, fixed by the field's type. Only `DateInterval` and
  * `MonthInterval` have an `Inclusive` type; every other interval names its `Exclusive` end.
  */
enum IntervalEnd:
  /** The last day or month, which the interval includes: `DateInterval.Inclusive`. */
  case Inclusive

  /** The end, which the interval excludes, such as the day a `DateInterval.Exclusive` ends. */
  case Exclusive

object IntervalEnd:
  private[marcel] def wireName(entered: IntervalEnd): String = entered match
    case Inclusive => "inclusive"
    case Exclusive => "exclusive"

  given Encoder[IntervalEnd] = Encoder.encodeString.contramap(wireName)

  given Decoder[IntervalEnd] = Decoder.decodeString.emap(raw =>
    values.find(wireName(_) == raw).toRight(s"unknown IntervalEnd: '$raw'")
  )

// Each interval's empty parameter list blocks Mirror.fromProduct.
/** A span of time between two instants, half-open `[start, end)` with `start < end`.
  *
  * On the wire `{"start": <epoch millis>, "end": <epoch millis>}`. Both endpoints are truncated to
  * milliseconds, the wire precision, before the order is checked.
  */
final case class DateTimeInterval private[marcel] (start: Instant, end: Instant)():
  def duration: Duration = Duration.between(start, end)

  def contains(instant: Instant): Boolean = !instant.isBefore(start) && instant.isBefore(end)

  /** Touching intervals (`a.end == b.start`) do not overlap. */
  def overlaps(other: DateTimeInterval): Boolean =
    start.isBefore(other.end) && other.start.isBefore(end)

  /** An interval encloses itself. */
  def encloses(other: DateTimeInterval): Boolean =
    !other.start.isBefore(start) && !other.end.isAfter(end)

object DateTimeInterval:
  /** From `start` up to, but not including, `end`. */
  def exclusive(start: Instant, end: Instant): Either[IntervalError, DateTimeInterval] =
    val startMillis = start.truncatedTo(ChronoUnit.MILLIS)
    val endMillis = end.truncatedTo(ChronoUnit.MILLIS)
    Either.cond(
      startMillis.isBefore(endMillis),
      DateTimeInterval(startMillis, endMillis)(),
      IntervalError.EndNotAfterStart
    )

  /** From `start`, truncated to milliseconds, for `length`: `starting(nine, 30 minutes)` ends at
    * half past nine.
    */
  def starting(start: Instant, length: PositiveDuration): DateTimeInterval =
    val startMillis = start.truncatedTo(ChronoUnit.MILLIS)
    DateTimeInterval(startMillis, startMillis.plusMillis(length.value.toMillis))()

  private[marcel] val wire = IntervalWire(EpochMillis.instantDecoder, exclusive)

  given Encoder[DateTimeInterval] =
    IntervalCodec.encoder(EpochMillis.instantEncoder, _.start, _.end)
  given Decoder[DateTimeInterval] = wire.decoder
  given Ordering[DateTimeInterval] = Ordering.by(interval => (interval.start, interval.end))

/** A run of whole calendar days, half-open `[start, end)`: `end` is the day after the [[last]] one.
  *
  * A field's type says which end a person names: [[DateInterval.Inclusive]] its first and last
  * days, [[DateInterval.Exclusive]] its start day and the day it ends. Both have the wire form
  * `{"start": "2026-11-01", "end": "2026-11-04"}`, which covers 1 to 3 November.
  */
sealed trait DateInterval:
  def start: LocalDate
  def end: LocalDate

  def last: LocalDate = end.minusDays(1)

  def count: Long = ChronoUnit.DAYS.between(start, end)

  def contains(date: LocalDate): Boolean = !date.isBefore(start) && date.isBefore(end)

  /** Touching intervals (`a.end == b.start`) do not overlap. */
  def overlaps(other: DateInterval): Boolean =
    start.isBefore(other.end) && other.start.isBefore(end)

  /** An interval encloses itself. */
  def encloses(other: DateInterval): Boolean =
    !other.start.isBefore(start) && !other.end.isAfter(end)

  def dates: LazyList[LocalDate] =
    LazyList.iterate(start)(_.plusDays(1)).takeWhile(_.isBefore(end))

  /** From midnight of the first day to midnight after the last one, in [[AppTime.zone]]. */
  def toInterval: DateTimeInterval =
    DateTimeInterval(
      start.atStartOfDay(AppTime.zone).toInstant,
      end.atStartOfDay(AppTime.zone).toInstant
    )()

object DateInterval:
  final case class Inclusive private[marcel] (start: LocalDate, end: LocalDate)()
      extends DateInterval

  object Inclusive:
    /** The days `first` through `last`, both included. A single day has `first == last`. */
    def of(first: LocalDate, last: LocalDate): Either[IntervalError, Inclusive] =
      Either.cond(
        !last.isBefore(first),
        Inclusive(first, last.plusDays(1))(),
        IntervalError.DateIntervalLastBeforeFirst
      )

    given Encoder[Inclusive] = DateInterval.encoder.contramap(identity)
    given Decoder[Inclusive] = DateInterval.wireOf(Inclusive(_, _)()).decoder

  final case class Exclusive private[marcel] (start: LocalDate, end: LocalDate)()
      extends DateInterval

  object Exclusive:
    /** The days from `start` up to, but not including, `end`. */
    def of(start: LocalDate, end: LocalDate): Either[IntervalError, Exclusive] =
      DateInterval.ordered(Exclusive(_, _)())(start, end)

    given Encoder[Exclusive] = DateInterval.encoder.contramap(identity)
    given Decoder[Exclusive] = DateInterval.wireOf(Exclusive(_, _)()).decoder

  private def ordered[I](build: (LocalDate, LocalDate) => I)(
      start: LocalDate,
      end: LocalDate
  ): Either[IntervalError, I] =
    Either.cond(start.isBefore(end), build(start, end), IntervalError.EndNotAfterStart)

  private def wireOf[I](build: (LocalDate, LocalDate) => I): IntervalWire[LocalDate, I] =
    IntervalWire(Decoder.decodeLocalDate, ordered(build))

  private[marcel] def wire(entered: IntervalEnd): IntervalWire[LocalDate, DateInterval] =
    entered match
      case IntervalEnd.Inclusive => wireOf(Inclusive(_, _)())
      case IntervalEnd.Exclusive => wireOf(Exclusive(_, _)())

  given encoder: Encoder[DateInterval] =
    IntervalCodec.encoder(Encoder.encodeLocalDate, _.start, _.end)

/** A run of whole months, half-open `[start, end)`: `end` is the month after the [[last]] one.
  *
  * A field's type says which end a person names: [[MonthInterval.Inclusive]] its first and last
  * months, [[MonthInterval.Exclusive]] its start month and the month it ends. Both have the wire
  * form `{"start": "2026-01", "end": "2026-04"}`, which covers January to March.
  */
sealed trait MonthInterval:
  def start: YearMonth
  def end: YearMonth

  def last: YearMonth = end.minusMonths(1)

  def count: Long = ChronoUnit.MONTHS.between(start, end)

  def contains(month: YearMonth): Boolean = !month.isBefore(start) && month.isBefore(end)

  /** Touching intervals (`a.end == b.start`) do not overlap. */
  def overlaps(other: MonthInterval): Boolean =
    start.isBefore(other.end) && other.start.isBefore(end)

  /** An interval encloses itself. */
  def encloses(other: MonthInterval): Boolean =
    !other.start.isBefore(start) && !other.end.isAfter(end)

object MonthInterval:
  final case class Inclusive private[marcel] (start: YearMonth, end: YearMonth)()
      extends MonthInterval

  object Inclusive:
    /** The months `first` through `last`, both included. A single month has `first == last`. */
    def of(first: YearMonth, last: YearMonth): Either[IntervalError, Inclusive] =
      Either.cond(
        !last.isBefore(first),
        Inclusive(first, last.plusMonths(1))(),
        IntervalError.MonthIntervalLastBeforeFirst
      )

    given Encoder[Inclusive] = MonthInterval.encoder.contramap(identity)
    given Decoder[Inclusive] = MonthInterval.wireOf(Inclusive(_, _)()).decoder

  final case class Exclusive private[marcel] (start: YearMonth, end: YearMonth)()
      extends MonthInterval

  object Exclusive:
    /** The months from `start` up to, but not including, `end`. */
    def of(start: YearMonth, end: YearMonth): Either[IntervalError, Exclusive] =
      MonthInterval.ordered(Exclusive(_, _)())(start, end)

    given Encoder[Exclusive] = MonthInterval.encoder.contramap(identity)
    given Decoder[Exclusive] = MonthInterval.wireOf(Exclusive(_, _)()).decoder

  private def ordered[I](build: (YearMonth, YearMonth) => I)(
      start: YearMonth,
      end: YearMonth
  ): Either[IntervalError, I] =
    Either.cond(start.isBefore(end), build(start, end), IntervalError.EndNotAfterStart)

  private def wireOf[I](build: (YearMonth, YearMonth) => I): IntervalWire[YearMonth, I] =
    IntervalWire(Decoder.decodeYearMonth, ordered(build))

  private[marcel] def wire(entered: IntervalEnd): IntervalWire[YearMonth, MonthInterval] =
    entered match
      case IntervalEnd.Inclusive => wireOf(Inclusive(_, _)())
      case IntervalEnd.Exclusive => wireOf(Exclusive(_, _)())

  given encoder: Encoder[MonthInterval] =
    IntervalCodec.encoder(Encoder.encodeYearMonth, _.start, _.end)

/** Recurring wall-clock hours, such as opening hours, half-open `[start, end)`.
  *
  * `end < start` means the interval ends on the next day: `22:00–02:00` runs overnight and
  * `18:00–00:00` runs until the following midnight. So the duration is always more than zero and
  * less than 24 hours, and `start == end` is rejected. On the wire `{"start": "22:00", "end":
  * "02:00"}`. Both endpoints are truncated to milliseconds before they are compared.
  */
final case class TimeOfDayInterval private[marcel] (start: LocalTime, end: LocalTime)():
  def crossesMidnight: Boolean = !end.isAfter(start)

  def contains(time: LocalTime): Boolean = sinceStart(time) < length

  /** Whether the two intervals share a moment of the day, counting overnight hours. Touching
    * intervals (`a.end == b.start`) do not overlap.
    */
  def overlaps(other: TimeOfDayInterval): Boolean = contains(other.start) || other.contains(start)

  /** Whether every moment of the day `other` covers is also covered here, counting overnight hours:
    * `22:00–02:00` encloses `23:00–01:00` but not `21:00–23:00`. An interval encloses itself.
    */
  def encloses(other: TimeOfDayInterval): Boolean = sinceStart(other.start) + other.length <= length

  private def length: Long = sinceStart(end)

  private def sinceStart(time: LocalTime): Long =
    Math.floorMod(time.toNanoOfDay - start.toNanoOfDay, TimeOfDayInterval.NanosPerDay)

  /** These hours on `date` in [[AppTime.zone]], ending on the next day when they cross midnight. */
  def on(date: LocalDate): DateTimeInterval =
    val endDate = if crossesMidnight then date.plusDays(1) else date
    DateTimeInterval(
      date.atTime(start).atOffset(AppTime.zone).toInstant,
      endDate.atTime(end).atOffset(AppTime.zone).toInstant
    )()

object TimeOfDayInterval:
  private val NanosPerDay = 24L * 60 * 60 * 1_000_000_000

  /** From `start` up to, but not including, `end`, on the next day when `end < start`. Refuses
    * `start == end` with `TimeOfDayIntervalEmpty`.
    */
  def exclusive(start: LocalTime, end: LocalTime): Either[IntervalError, TimeOfDayInterval] =
    val startMillis = start.truncatedTo(ChronoUnit.MILLIS)
    val endMillis = end.truncatedTo(ChronoUnit.MILLIS)
    Either.cond(
      startMillis != endMillis,
      TimeOfDayInterval(startMillis, endMillis)(),
      IntervalError.TimeOfDayIntervalEmpty
    )

  private val wireTime: Decoder[LocalTime] =
    Decoder.decodeString.emap(raw =>
      LocalTimeWire.parse(raw).toRight(ValidationCode.InvalidInterval.value)
    )

  private[marcel] val wire = IntervalWire(wireTime, exclusive)

  given Encoder[TimeOfDayInterval] =
    IntervalCodec.encoder(Encoder.encodeString.contramap(LocalTimeWire.format), _.start, _.end)
  given Decoder[TimeOfDayInterval] = wire.decoder

private object IntervalCodec:
  def encoder[A, I](endpoint: Encoder[A], start: I => A, end: I => A): Encoder[I] =
    Encoder.instance(interval =>
      Json.obj("start" -> endpoint(start(interval)), "end" -> endpoint(end(interval)))
    )

private[marcel] final class IntervalWire[A, I](
    endpoint: Decoder[A],
    build: (A, A) => Either[IntervalError, I]
):
  def parse(cursor: HCursor): Either[ValidationCode[EmptyTuple], I] =
    val endpoints =
      for
        start <- cursor.downField("start").as(using endpoint)
        end <- cursor.downField("end").as(using endpoint)
      yield (start, end)
    endpoints.left
      .map(_ => ValidationCode.InvalidInterval)
      .flatMap((start, end) => build(start, end).left.map(_.code))

  // Fail at the interval's cursor so the error names the field.
  val decoder: Decoder[I] = Decoder.instance(cursor =>
    parse(cursor).left.map(code => DecodingFailure(code.value, cursor.history))
  )

private[marcel] object IntervalField:
  /** The rule `value` breaks as an interval of `fieldDef`'s kind; JSON null is malformed. `None`
    * when `value` is a valid interval or `fieldDef` is not an interval kind.
    */
  def error(field: String, fieldDef: FieldDef, value: Json): Option[ValidationError] =
    val cursor = value.hcursor
    val parsed = fieldDef match
      case FieldDef.DateTimeInterval(_, _) => Some(DateTimeInterval.wire.parse(cursor))
      case FieldDef.DateInterval(_, end, _) => Some(DateInterval.wire(end).parse(cursor))
      case FieldDef.MonthInterval(_, end, _) => Some(MonthInterval.wire(end).parse(cursor))
      case FieldDef.TimeOfDayInterval(_, _) => Some(TimeOfDayInterval.wire.parse(cursor))
      case FieldDef.Str(_, _) | FieldDef.Num(_, _, _) | FieldDef.Bool(_, _) |
          FieldDef.DateOnly(_, _) | FieldDef.DateTime(_, _) | FieldDef.Money(_, _, _) |
          FieldDef.Duration(_, _) | FieldDef.Enum(_, _, _, _) | FieldDef.Ref(_, _, _) |
          FieldDef.File(_) | FieldDef.Json(_) =>
        None
    parsed.flatMap(_.left.toOption).map(ValidationError.Field(field, _))
