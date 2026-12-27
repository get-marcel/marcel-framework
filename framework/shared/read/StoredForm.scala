package marcel.read

import marcel.codec.{EnumCodec, EpochMillis}
import marcel.core.RefTo
import marcel.entity.StoredFileRef
import marcel.forms.MonthWire
import marcel.read.StoredScalar.{Integer, Real, Text}
import marcel.values.*

import java.time.format.DateTimeFormatter
import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import scala.annotation.implicitNotFound

/** How a table column holds a `V`. It exists for every type stored as one value: text, numbers,
  * Booleans, dates and times, refs, enums of plain cases and the framework's primitives.
  */
@implicitNotFound(
  "${V} is not known to be stored as one value, so a database filter cannot compare it. An enum " +
    "needs `derives EnumCodec` or a `given EnumCodec[...]`. Otherwise, filter in memory with " +
    "`.all.filter(...)`; in a read rule, write `ReadPredicate.auth((row, _) => ...)`"
)
sealed trait StoredForm[V]:
  /** The column's value for `value`, or None when no field can equal it. */
  private[marcel] def scalar(value: V): Option[StoredScalar]

/** The form of a framework primitive, which also compares through its `.value`. */
final class PrimitiveForm[V, Raw] private[read] (
    private[marcel] val unwrap: V => Raw,
    raw: StoredForm[Raw]
) extends StoredForm[V]:
  private[marcel] def scalar(value: V): Option[StoredScalar] = raw.scalar(unwrap(value))

/** The form of a duration, which also compares through its `.millis`. */
final class DurationForm[V] private[read] (private[marcel] val millis: V => Long)
    extends StoredForm[V]:
  private[marcel] def scalar(value: V): Option[StoredScalar] = Some(Integer(millis(value)))

/** Where the bound of a comparison lies among the values a column can hold. */
private[marcel] enum Bound:
  case At(scalar: StoredScalar)
  case JustAbove(scalar: StoredScalar)
  case AboveAll, BelowAll, Unordered

sealed trait OrderedForm[V] extends StoredForm[V]:
  private[marcel] def ordering: Ordering[V]
  private[marcel] def bound(value: V): Bound

@implicitNotFound(
  "${V} is not a number, so a database filter does not order it with <, <=, > or >=. An instant " +
    "or a date has `isBefore` and `isAfter`, and a framework primitive compares its `.value`"
)
final class NumberForm[V] private[read] (
    private[marcel] val ordering: Ordering[V],
    boundOf: V => Bound
) extends OrderedForm[V]:
  private[marcel] def bound(value: V): Bound = boundOf(value)
  private[marcel] def scalar(value: V): Option[StoredScalar] = bound(value) match
    case Bound.At(scalar) => Some(scalar)
    case _ => None

@implicitNotFound(
  "A database filter calls `isBefore` and `isAfter` on an instant or a date, not on ${V}"
)
final class TimeForm[V] private[read] (
    private[marcel] val ordering: Ordering[V],
    boundOf: V => Bound,
    scalarOf: V => Option[StoredScalar]
) extends OrderedForm[V]:
  private[marcel] def bound(value: V): Bound = boundOf(value)
  private[marcel] def scalar(value: V): Option[StoredScalar] = scalarOf(value)

object StoredForm:
  private final class Plain[V](toScalar: V => StoredScalar) extends StoredForm[V]:
    private[marcel] def scalar(value: V): Option[StoredScalar] = Some(toScalar(value))

  given text: StoredForm[String] = Plain(Text(_))
  given flag: StoredForm[Boolean] = Plain(isTrue => Integer(if isTrue then 1 else 0))
  given time: StoredForm[LocalTime] =
    Plain(value => Text(DateTimeFormatter.ISO_LOCAL_TIME.format(value)))
  given month: StoredForm[YearMonth] = Plain(value => Text(MonthWire.format(value)))
  given week: StoredForm[YearWeek] = Plain(value => Text(value.toString))
  given file: StoredForm[StoredFileRef] = Plain(value => Text(StoredFileRef.keyOf(value)))
  given enumeration[E](using codec: EnumCodec[E]): StoredForm[E] =
    Plain(value =>
      Text(codec(value).asString.getOrElse(sys.error(s"The codec of $value does not write text")))
    )

  given int: NumberForm[Int] =
    NumberForm(Ordering.Int, value => Bound.At(Integer(value.toLong)))
  given long: NumberForm[Long] = NumberForm(Ordering.Long, value => Bound.At(Integer(value)))
  given double: NumberForm[Double] = NumberForm(
    Ordering.Double.IeeeOrdering,
    value =>
      if value.isNaN then Bound.Unordered
      else if value.isPosInfinity then Bound.AboveAll
      else if value.isNegInfinity then Bound.BelowAll
      else Bound.At(Real(value))
  )

  given instant: TimeForm[Instant] = TimeForm(
    Ordering.by((value: Instant) => (value.getEpochSecond, value.getNano)),
    value =>
      if value.isAfter(EpochMillis.Latest) then Bound.AboveAll
      else if value.isBefore(EpochMillis.Earliest) then Bound.BelowAll
      else if EpochMillis.isStorable(value) then Bound.At(Integer(value.toEpochMilli))
      else Bound.JustAbove(Integer(value.toEpochMilli)),
    value => Option.when(EpochMillis.isStorable(value))(Integer(value.toEpochMilli))
  )

  // ISO dates sort as text only within years 0 to 9999.
  given date: TimeForm[LocalDate] = TimeForm(
    Ordering.by((value: LocalDate) => value.toEpochDay),
    value =>
      if value.getYear > 9999 then Bound.AboveAll
      else if value.getYear < 0 then Bound.BelowAll
      else Bound.At(Text(value.toString)),
    value => Some(Text(value.toString))
  )

  given ref[E]: PrimitiveForm[RefTo[E], String] = PrimitiveForm(_.value, text)
  given email: PrimitiveForm[Email, String] = PrimitiveForm(_.value, text)
  given url: PrimitiveForm[UrlString, String] = PrimitiveForm(_.value, text)
  given color: PrimitiveForm[HexColor, String] = PrimitiveForm(_.value, text)
  given slug: PrimitiveForm[Slug, String] = PrimitiveForm(_.value, text)
  given phone: PrimitiveForm[PhoneNumber, String] = PrimitiveForm(_.value, text)
  given nonEmptyText: PrimitiveForm[NonEmptyString, String] = PrimitiveForm(_.value, text)
  given minLengthText[Min <: Int]: PrimitiveForm[MinLengthString[Min], String] =
    PrimitiveForm(_.value, text)
  given maxLengthText[Max <: Int]: PrimitiveForm[MaxLengthString[Max], String] =
    PrimitiveForm(_.value, text)
  given lengthText[Min <: Int, Max <: Int]: PrimitiveForm[LengthString[Min, Max], String] =
    PrimitiveForm(_.value, text)
  given positiveInt: PrimitiveForm[PositiveInt, Int] = PrimitiveForm(_.value, int)
  given nonNegativeInt: PrimitiveForm[NonNegativeInt, Int] = PrimitiveForm(_.value, int)
  given boundedInt[Min <: Int, Max <: Int]: PrimitiveForm[BoundedInt[Min, Max], Int] =
    PrimitiveForm(_.value, int)
  given positiveLong: PrimitiveForm[PositiveLong, Long] = PrimitiveForm(_.value, long)
  given nonNegativeLong: PrimitiveForm[NonNegativeLong, Long] = PrimitiveForm(_.value, long)
  given money[Currency <: String]: PrimitiveForm[MoneyCents[Currency], Long] =
    PrimitiveForm(_.value, long)
  given positiveDuration: DurationForm[PositiveDuration] = DurationForm(_.millis)
  given nonNegativeDuration: DurationForm[NonNegativeDuration] = DurationForm(_.millis)
