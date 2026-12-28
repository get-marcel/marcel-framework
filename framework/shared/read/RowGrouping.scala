package marcel.read

import marcel.core.{EntityInstance, EntityName}
import marcel.values.DateTimeInterval

import io.circe.Json

import scala.util.{Failure, Success, Try}

/** Splits the rows of `entity` into groups. `membershipOf` must depend on the row alone. Two
  * groupings are equal only when they are the same object.
  */
private[marcel] sealed trait RowGrouping[A]:
  val entity: EntityName

  /** None for a row in no group. It throws only when the group itself cannot be told. */
  val membershipOf: EntityInstance => Option[RowMembership[A]]

  /** What `rows` give each of `groups`. A row whose group cannot be told fails every group, and a
    * contribution that throws fails its own.
    */
  final def contributions(
      rows: Iterator[EntityInstance],
      groups: Set[Json]
  ): Map[Json, Try[List[A]]] =
    Try(rows.flatMap(membershipOf(_)).filter(member => groups(member.group)).toList) match
      case Failure(error) => groups.iterator.map(_ -> Failure(error)).toMap
      case Success(members) =>
        val membersByGroup = members.groupBy(_.group)
        groups.iterator
          .map(group =>
            group -> Try(membersByGroup.getOrElse(group, Nil).flatMap(_.contribution.get))
          )
          .toMap

/** The rows of one entity by the groups of a [[RowGrouping]]. */
private[marcel] trait GroupedRows[A]:
  /** Every group with a row, as one of its rows writes it. It throws when the group of a row cannot
    * be told.
    */
  def groups: Set[Json]

  /** The [[RowGrouping.contributions]] to each of `groups`. Measures may come partly summed. */
  def contributions(groups: Set[Json]): Map[Json, Try[List[A]]]

/** The group of a row and what the row gives it: None for one that belongs but does not count. */
private[marcel] final class RowMembership[+A](val group: Json, contributed: => Option[A]):
  lazy val contribution: Try[Option[A]] = Try(contributed)

private[marcel] object RowGrouping:
  final class Measured(
      val entity: EntityName,
      val membershipOf: EntityInstance => Option[RowMembership[Long]]
  ) extends RowGrouping[Long]

  final class Timed(
      val entity: EntityName,
      val membershipOf: EntityInstance => Option[RowMembership[DateTimeInterval]]
  ) extends RowGrouping[DateTimeInterval]
