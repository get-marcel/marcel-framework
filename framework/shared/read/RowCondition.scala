package marcel.read

import marcel.codec.EpochMillis

import cats.data.NonEmptyList

import java.time.{Instant, LocalDate}
import scala.annotation.publicInBinary
import scala.collection.SortedSet
import scala.collection.immutable.NumericRange

/** A condition on one stored row. An absent field satisfies [[Absent]] and no other test, so a
  * condition is always true or false and `Not` is exact.
  */
enum RowCondition:
  case Constant(isTrue: Boolean)
  case Absent(field: String)
  case Equals(field: String, value: StoredScalar)
  case OneOf(field: String, values: NonEmptyList[StoredScalar])

  /** `field` ordered against `bound`; text is an ISO date of years 0 to 9999. */
  case Compares(field: String, comparison: Comparison, bound: StoredScalar)
  case And(left: RowCondition, right: RowCondition)
  case Or(left: RowCondition, right: RowCondition)
  case Not(negated: RowCondition)

enum Comparison:
  case Less, LessOrEqual, Greater, GreaterOrEqual

  private[marcel] def mirrored: Comparison = this match
    case Less => Greater
    case LessOrEqual => GreaterOrEqual
    case Greater => Less
    case GreaterOrEqual => LessOrEqual

object RowCondition:

  private[marcel] val RangeRefusal =
    "A range would send every number in it to the database. Compare the field with the ends of " +
      "the range: `row.size >= 1 && row.size <= 9`."

  private[marcel] val SortedSetRefusal =
    "A sorted set looks values up by its ordering, and the database by equality. Write " +
      "`.toList.contains(...)`."

  // right may fail unless left holds, so a false left must skip it.
  @publicInBinary private[marcel] def and(
      left: RowCondition,
      right: => RowCondition
  ): RowCondition = left match
    case Constant(true) => right
    case Constant(false) => left
    case _ =>
      right match
        case Constant(true) => left
        case Constant(false) => Constant(false)
        case evaluated => And(left, evaluated)

  // right may fail when left holds, so a true left must skip it.
  @publicInBinary private[marcel] def or(left: RowCondition, right: => RowCondition): RowCondition =
    left match
      case Constant(true) => left
      case Constant(false) => right
      case _ =>
        right match
          case Constant(true) => Constant(true)
          case Constant(false) => left
          case evaluated => Or(left, evaluated)

  @publicInBinary private[marcel] def not(condition: RowCondition): RowCondition = condition match
    case Constant(isTrue) => Constant(!isTrue)
    case _ => Not(condition)

  @publicInBinary private[marcel] def present(field: String): RowCondition = Not(Absent(field))

  @publicInBinary private[marcel] def equalTo(
      field: String,
      value: Option[StoredScalar]
  ): RowCondition =
    value.fold(Constant(false))(Equals(field, _))

  @publicInBinary private[marcel] def equalToOption[V](
      field: String,
      value: Option[V],
      stored: V => Option[StoredScalar]
  ): RowCondition =
    value.fold(Absent(field))(present => equalTo(field, stored(present)))

  @publicInBinary private[marcel] def oneOf[V](
      field: String,
      values: IterableOnce[V],
      stored: V => Option[StoredScalar]
  ): RowCondition =
    NonEmptyList
      .fromList(searchedByEquality(values).flatMap(stored).distinct)
      .fold(Constant(false))(OneOf(field, _))

  @publicInBinary private[marcel] def oneOfOptions[V](
      field: String,
      values: IterableOnce[Option[V]],
      stored: V => Option[StoredScalar]
  ): RowCondition =
    val options = searchedByEquality(values)
    val matchesPresent = oneOf(field, options.flatten, stored)
    if options.contains(None) then or(Absent(field), matchesPresent) else matchesPresent

  // The static type of values may hide a range or a sorted set.
  private def searchedByEquality[V](values: IterableOnce[V]): List[V] = values match
    case _: Range | _: NumericRange[?] => throw IllegalArgumentException(RangeRefusal)
    case _: SortedSet[?] => throw IllegalArgumentException(SortedSetRefusal)
    case _ => values.iterator.toList

  @publicInBinary private[marcel] def compares(
      field: String,
      comparison: Comparison,
      bound: Long
  ): RowCondition =
    Compares(field, comparison, StoredScalar.Integer(bound))

  @publicInBinary private[marcel] def compares(
      field: String,
      comparison: Comparison,
      bound: Double
  ): RowCondition =
    if bound.isNaN then Constant(false)
    else if bound.isPosInfinity then comparesWithHigher(field, comparison)
    else if bound.isNegInfinity then comparesWithLower(field, comparison)
    else Compares(field, comparison, StoredScalar.Real(bound))

  @publicInBinary private[marcel] def compares(
      field: String,
      comparison: Comparison,
      bound: LocalDate
  ): RowCondition =
    if bound.getYear > 9999 then comparesWithHigher(field, comparison)
    else if bound.getYear < 0 then comparesWithLower(field, comparison)
    else Compares(field, comparison, StoredScalar.Text(bound.toString))

  @publicInBinary private[marcel] def compares(
      field: String,
      comparison: Comparison,
      bound: Instant
  ): RowCondition =
    if bound.isAfter(EpochMillis.Latest) then comparesWithHigher(field, comparison)
    else if bound.isBefore(EpochMillis.Earliest) then comparesWithLower(field, comparison)
    else
      val exact = if EpochMillis.isStorable(bound) then comparison else aroundFraction(comparison)
      Compares(field, exact, StoredScalar.Integer(bound.toEpochMilli))

  // toEpochMilli rounds down, so the bound lies above the stored millisecond.
  private def aroundFraction(comparison: Comparison): Comparison = comparison match
    case Comparison.Less | Comparison.LessOrEqual => Comparison.LessOrEqual
    case Comparison.Greater | Comparison.GreaterOrEqual => Comparison.Greater

  private def comparesWithHigher(field: String, comparison: Comparison): RowCondition =
    comparison match
      case Comparison.Less | Comparison.LessOrEqual => present(field)
      case Comparison.Greater | Comparison.GreaterOrEqual => Constant(false)

  private def comparesWithLower(field: String, comparison: Comparison): RowCondition =
    comparesWithHigher(field, comparison.mirrored)
