package marcel.read

import kyo.Sql

import scala.annotation.implicitNotFound
import scala.util.NotGiven

/** Evidence that a filter can compare a field of type `V` with an `Other`. */
@implicitNotFound(
  "A database filter cannot compare a field of type ${V} with ${Other}. Compare it with a value " +
    "of its own type: `_.ownerId.contains(id)` for an optional field, `_.note.isEmpty` for an " +
    "absent one. An enum needs `derives EnumCodec` or a `given EnumCodec[...]`. For anything else, filter in memory with `.all.filter(...)`; in a read rule, " +
    "write `ReadPredicate.auth((row, _) => ...)`"
)
sealed abstract class RowEquality[V, Other]:
  private[marcel] def sql(column: Sql.Term[V], other: Other): Sql.Term[Boolean]

object RowEquality:
  given sameType[V, Other <: V](using
      form: StoredForm[V],
      isNotNull: NotGiven[Other =:= Null]
  ): RowEquality[V, Other] with
    private[marcel] def sql(column: Sql.Term[V], other: Other): Sql.Term[Boolean] =
      RowTerm.equalSql(column, form.scalar(other))

  given optional[V, Other <: Option[V]](using
      form: StoredForm[V],
      isNotNull: NotGiven[Other =:= Null]
  ): RowEquality[Option[V], Other] with
    private[marcel] def sql(column: Sql.Term[Option[V]], other: Other): Sql.Term[Boolean] =
      other.fold(Sql.IsAbsent(column))(value =>
        RowTerm.presentSql(column, RowTerm.equalSql(column, form.scalar(value)))
      )

  given longWithInt: RowEquality[Long, Int] with
    private[marcel] def sql(column: Sql.Term[Long], other: Int): Sql.Term[Boolean] =
      RowTerm.equalSql(column, StoredForm.long.scalar(other.toLong))

  given doubleWithInt: RowEquality[Double, Int] with
    private[marcel] def sql(column: Sql.Term[Double], other: Int): Sql.Term[Boolean] =
      RowTerm.equalSql(column, StoredForm.double.scalar(other.toDouble))
