package marcel.values

import marcel.core.*
import marcel.forms.*

import io.circe.{Decoder, Encoder}
import java.time.LocalDate
import java.time.format.{DateTimeFormatterBuilder, ResolverStyle, SignStyle}
import java.time.temporal.{ChronoField, IsoFields}
import java.util.Locale
import scala.util.Try

enum YearWeekError:
  case Invalid

  def code: String = YearWeek.Code

  def atField(field: String): ValidationError.Field =
    ValidationError.Field(field, ValidationCode.InvalidWeek)

/** An ISO week-based year and week in the framework's native-interoperability range, `0001-W01`
  * through `275760-W37`. Its Monday at UTC midnight fits ECMAScript's date range. JSON uses the
  * canonical `yyyy-Www` string, without a sign on years above 9999.
  */
final class YearWeek private (val weekBasedYear: Int, val week: Int):
  override def toString: String =
    String.format(Locale.ROOT, "%04d-W%02d", Int.box(weekBasedYear), Int.box(week))

  override def equals(other: Any): Boolean = other match
    case value: YearWeek => weekBasedYear == value.weekBasedYear && week == value.week
    case _ => false

  override def hashCode(): Int = (weekBasedYear, week).hashCode()

object YearWeek:
  val Code = "INVALID_WEEK"
  private val maxEpochDay = 100000000L

  private val parser = new DateTimeFormatterBuilder()
    .appendValue(IsoFields.WEEK_BASED_YEAR, 4, 9, SignStyle.NOT_NEGATIVE)
    .appendLiteral("-W")
    .appendValue(IsoFields.WEEK_OF_WEEK_BASED_YEAR, 2)
    .appendLiteral('-')
    .appendValue(ChronoField.DAY_OF_WEEK, 1)
    .toFormatter(Locale.ROOT)
    .withResolverStyle(ResolverStyle.STRICT)

  /** Rejects malformed or impossible weeks, year zero and weeks outside the supported range. */
  def parse(raw: String): Either[YearWeekError, YearWeek] =
    Try(LocalDate.parse(s"$raw-1", parser)).toOption
      .filter(date => date.get(IsoFields.WEEK_BASED_YEAR) > 0 && date.toEpochDay <= maxEpochDay)
      .map(date =>
        new YearWeek(
          date.get(IsoFields.WEEK_BASED_YEAR),
          date.get(IsoFields.WEEK_OF_WEEK_BASED_YEAR)
        )
      )
      .toRight(YearWeekError.Invalid)

  /** Parse-or-throw for known-good literals; runtime input uses `parse`. */
  def unsafe(raw: String): YearWeek =
    parse(raw).fold(error => throw new IllegalArgumentException(error.code), identity)

  given Encoder[YearWeek] = Encoder.encodeString.contramap(_.toString)
  given Decoder[YearWeek] = Decoder.decodeString.emap(parse(_).left.map(_.code))
  given Ordering[YearWeek] = Ordering.by(value => (value.weekBasedYear, value.week))
  given MarcelPrimitive[YearWeek] with
    def fieldDef(required: Boolean): FieldDef = FieldDef.Str(required = required, default = None)
    def constraints: List[FieldConstraint] = List(FieldConstraint.YearWeek)
