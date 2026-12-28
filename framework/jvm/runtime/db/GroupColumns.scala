package marcel.runtime.db

import marcel.core.EntityInstance
import marcel.read.{RowGrouping, StoredScalar}
import marcel.values.DateTimeInterval

import scala.util.Try

/** Where a table keeps what `grouping` says of each row: its group and what the row gives it. All
  * of them are NULL for a row in no group.
  */
private[marcel] sealed trait GroupColumns[A]:
  val grouping: RowGrouping[A]
  protected val index: Int

  final val group: String = s"_group_$index"

  /** 1 for a row that the table could not take its group or contribution from, else NULL. */
  final val failedMark: String = s"_failed_$index"

  val contribution: List[String]
  protected def integersOf(contribution: A): List[Long]

  final def indexedColumns: List[String] = group :: contribution
  final def columns: List[String] = indexedColumns :+ failedMark

  /** One value per column, in the order of `columns`. */
  final def valuesOf(instance: EntityInstance): List[Option[StoredScalar]] =
    val membership = Try(grouping.membershipOf(instance))
    val integers = Try(membership.get.flatMap(_.contribution.get).map(integersOf))
    val groupText = membership.toOption.flatten.map(member => EntityTable.groupText(member.group))
    val contributed = integers.toOption.flatten match
      case Some(integers) => integers.map(integer => Some(StoredScalar.Integer(integer)))
      case None => contribution.map(_ => None)
    (groupText.map(StoredScalar.Text(_)) :: contributed) :+
      Option.when(integers.isFailure)(StoredScalar.Integer(1))

private[marcel] object GroupColumns:
  final class Measured(val grouping: RowGrouping.Measured, protected val index: Int)
      extends GroupColumns[Long]:
    val measure: String = s"_measure_$index"
    val contribution: List[String] = List(measure)
    protected def integersOf(contribution: Long): List[Long] = List(contribution)

  final class Timed(val grouping: RowGrouping.Timed, protected val index: Int)
      extends GroupColumns[DateTimeInterval]:
    val start: String = s"_start_$index"
    val end: String = s"_end_$index"
    val contribution: List[String] = List(start, end)

    // An instant past 64 bits of milliseconds throws, which marks the row.
    protected def integersOf(contribution: DateTimeInterval): List[Long] =
      List(contribution.start.toEpochMilli, contribution.end.toEpochMilli)

  def of(grouping: RowGrouping[?], index: Int): GroupColumns[?] = grouping match
    case measured: RowGrouping.Measured => Measured(measured, index)
    case timed: RowGrouping.Timed => Timed(timed, index)
