package marcel.runtime.store

import marcel.core.EntityDef
import marcel.read.{Comparison, RowCondition, StoredScalar}

import kyo.internal.sqlite.SqliteDialect
import kyo.{Chunk, Maybe, Record, Sql, SqlSchema}

/** A SQLite statement and the values of its `?` parameters, in order. A Boolean binds as the
  * integer 1 or 0.
  */
final case class RowQuery(sql: String, parameters: List[StoredScalar])

object RowQuery:
  private val alias = "row"
  private val dialect = SqliteDialect()

  /** The rows of `entity` that satisfy `condition`, read from the table named for the entity, which
    * has one column per field. Each column holds the encoded form of the decoded value, so a stored
    * `"09:00"` that reads as a `LocalTime` is `"09:00:00"` there; an absent field is NULL and a
    * Boolean is 1 or 0. The columns come in field-name order.
    */
  def select(entity: EntityDef[?], condition: RowCondition): RowQuery =
    val table = Sql.Table[Any, Any](
      columns = Record.empty.asInstanceOf[Record[Any]],
      alias = alias,
      schemaName = Maybe.empty,
      tableName = entity.name.value,
      columnNames = Chunk.from(entity.fields.keys.toList.sorted)
    )
    val rendered = table.where(_ => term(condition)).render(dialect)
    RowQuery(
      rendered.onlySql.getOrElse(sys.error("kyo-sql rendered no SQLite statement")),
      rendered.params.toList.map(bound =>
        bound.value match
          case parameter: StoredScalar => parameter
          case other => sys.error(s"kyo-sql bound a value RowQuery did not write: $other")
      )
    )

  // No term is ever NULL, so NOT keeps its Scala meaning.
  private def term(condition: RowCondition): Sql.Term[Boolean] = condition match
    case RowCondition.Constant(isTrue) =>
      equal(literal(StoredScalar.Bool(isTrue)), literal(StoredScalar.Bool(true)))
    case RowCondition.Absent(field) => Sql.IsAbsent(column(field))
    case RowCondition.Equals(field, value) => whenPresent(field)(equal(_, literal(value)))
    case RowCondition.OneOf(field, values) =>
      whenPresent(field)(Sql.InValues(_, Chunk.from(values.toList.map(literal))))
    case RowCondition.Compares(field, comparison, bound) =>
      whenPresent(field)(Sql.Comparison(_, operator(comparison), literal(bound)))
    case RowCondition.And(left, right) =>
      Sql.Logical(term(left), Sql.Logical.Op.And, term(right))
    case RowCondition.Or(left, right) =>
      Sql.Logical(term(left), Sql.Logical.Op.Or, term(right))
    case RowCondition.Not(negated) => Sql.Not(term(negated))

  private def operator(comparison: Comparison): Sql.Comparison.Op = comparison match
    case Comparison.Less => Sql.Comparison.Op.Lt
    case Comparison.LessOrEqual => Sql.Comparison.Op.Lte
    case Comparison.Greater => Sql.Comparison.Op.Gt
    case Comparison.GreaterOrEqual => Sql.Comparison.Op.Gte

  private def whenPresent(field: String)(
      test: Sql.Term[StoredScalar] => Sql.Term[Boolean]
  ): Sql.Term[Boolean] =
    Sql.Logical(Sql.IsPresent(column(field)), Sql.Logical.Op.And, test(column(field)))

  private def equal(
      left: Sql.Term[StoredScalar],
      right: Sql.Term[StoredScalar]
  ): Sql.Term[Boolean] =
    Sql.Comparison(left, Sql.Comparison.Op.Eq, right)

  private def column(field: String): Sql.Term[StoredScalar] =
    Sql.Column[field.type, StoredScalar](alias, field, field)

  private def literal(value: StoredScalar): Sql.Term[StoredScalar] =
    Sql.Literal(value, scalarColumn, "")

  private val scalarColumn: SqlSchema.Column[StoredScalar] =
    SqlSchema.of[StoredScalar](
      (scalar, writer) =>
        scalar match
          case StoredScalar.Text(value) => writer.string(value)
          case StoredScalar.Integer(value) => writer.long(value)
          case StoredScalar.Real(value) => writer.double(value)
          case StoredScalar.Bool(value) => writer.long(if value then 1 else 0)
      ,
      _ => sys.error("RowQuery reads no rows through kyo-sql")
    )
