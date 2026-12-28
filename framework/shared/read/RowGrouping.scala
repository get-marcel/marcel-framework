package marcel.read

import marcel.core.{EntityInstance, EntityName}

import io.circe.Json

/** Splits the rows of `entity` into groups. An entity's table keeps what `placeOf` says of each
  * row, so that a group is read without its rows. Two groupings are equal only when they are the
  * same object.
  */
private[marcel] sealed trait RowGrouping[A]:
  val entity: EntityName

  /** None for a row in no group. */
  val placeOf: EntityInstance => Option[RowPlace[A]]

/** The group of a row, and what the row gives it: None for one that belongs but does not count. */
private[marcel] final case class RowPlace[+A](group: Json, contribution: Option[A])

/** `start` is in the period and `end` is not, both in epoch milliseconds. */
private[marcel] final case class RowPeriod(start: Long, end: Long):
  def overlaps(other: RowPeriod): Boolean = start < other.end && other.start < end

private[marcel] object RowPeriod:
  given Ordering[RowPeriod] = Ordering.by(period => (period.start, period.end))

private[marcel] object RowGrouping:
  final class Measured(
      val entity: EntityName,
      val placeOf: EntityInstance => Option[RowPlace[Long]]
  ) extends RowGrouping[Long]

  final class Timed(
      val entity: EntityName,
      val placeOf: EntityInstance => Option[RowPlace[RowPeriod]]
  ) extends RowGrouping[RowPeriod]
