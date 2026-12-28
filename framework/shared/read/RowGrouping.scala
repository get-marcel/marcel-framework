package marcel.read

import marcel.core.{EntityInstance, EntityName}
import marcel.values.DateTimeInterval

import io.circe.Json

import scala.util.{Failure, Success, Try}

/** Splits the rows of `entity` into groups. `placeOf` must depend on the row alone. Two groupings
  * are equal only when they are the same object.
  */
private[marcel] sealed trait RowGrouping[A]:
  val entity: EntityName

  /** None for a row in no group. It throws only when the group itself cannot be told. */
  val placeOf: EntityInstance => Option[RowPlace[A]]

  /** What `rows` give each of `groups`. A row whose group cannot be told fails every group, and a
    * contribution that throws fails its own.
    */
  final def contributions(
      rows: Iterator[EntityInstance],
      groups: Set[Json]
  ): Map[Json, Try[List[A]]] =
    Try(rows.flatMap(placeOf(_)).filter(place => groups(place.group)).toList) match
      case Failure(error) => groups.iterator.map(_ -> Failure(error)).toMap
      case Success(places) =>
        val placesByGroup = places.groupBy(_.group)
        groups.iterator
          .map(group =>
            group -> Try(placesByGroup.getOrElse(group, Nil).flatMap(_.contribution.get))
          )
          .toMap

/** The group of a row and what the row gives it: None for one that belongs but does not count. */
private[marcel] final class RowPlace[+A](val group: Json, contributed: => Option[A]):
  lazy val contribution: Try[Option[A]] = Try(contributed)

private[marcel] object RowGrouping:
  final class Measured(
      val entity: EntityName,
      val placeOf: EntityInstance => Option[RowPlace[Long]]
  ) extends RowGrouping[Long]

  final class Timed(
      val entity: EntityName,
      val placeOf: EntityInstance => Option[RowPlace[DateTimeInterval]]
  ) extends RowGrouping[DateTimeInterval]
