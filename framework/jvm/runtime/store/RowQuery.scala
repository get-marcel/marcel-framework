package marcel.runtime.store

import marcel.core.EntityDef
import marcel.read.{Comparison, RowCondition}

import io.circe.Json
import kyo.internal.sqlite.SqliteDialect
import kyo.{Chunk, Maybe, Record, Sql, SqlSchema}

/** A SQLite statement and the values of its `?` parameters, in order. */
final case class RowQuery(sql: String, parameters: List[RowQuery.Parameter])

object RowQuery:

  /** A JSON scalar as SQLite stores it; a Boolean is the integer 1 or 0. */
  enum Parameter:
    case Text(value: String)
    case Integer(value: Long)
    case Real(value: Double)

  private val alias = "row"
  private val dialect = SqliteDialect()
  private val comparisons = Map(
    Comparison.Less -> Sql.Comparison.Op.Lt,
    Comparison.LessOrEqual -> Sql.Comparison.Op.Lte,
    Comparison.Greater -> Sql.Comparison.Op.Gt,
    Comparison.GreaterOrEqual -> Sql.Comparison.Op.Gte
  )

  /** The rows of `entity` that satisfy `condition`, read from the table named for the entity, which
    * has one column per field. The columns come in field-name order.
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
          case parameter: Parameter => parameter
          case other => sys.error(s"kyo-sql bound a value RowQuery did not write: $other")
      )
    )

  // No term is ever NULL, so NOT keeps its Scala meaning.
  private def term(condition: RowCondition): Sql.Term[Boolean] = condition match
    case RowCondition.Constant(holds) =>
      equal(literal(Parameter.Integer(if holds then 1 else 0)), literal(Parameter.Integer(1)))
    case RowCondition.Equals(field, Json.Null) => Sql.IsAbsent(column(field))
    case RowCondition.Equals(field, value) =>
      whenPresent(field)(equal(_, literal(parameter(value))))
    case RowCondition.OneOf(field, values) =>
      val (absent, present) = values.partition(_.isNull)
      val matching =
        if present.isEmpty then term(RowCondition.Constant(false))
        else
          whenPresent(field)(
            Sql.InValues(_, Chunk.from(present.distinct.map(value => literal(parameter(value)))))
          )
      if absent.isEmpty then matching
      else Sql.Logical(Sql.IsAbsent(column(field)), Sql.Logical.Op.Or, matching)
    case RowCondition.Compares(field, comparison, value) =>
      whenPresent(field)(Sql.Comparison(_, comparisons(comparison), literal(parameter(value))))
    case RowCondition.And(left, right) =>
      Sql.Logical(term(left), Sql.Logical.Op.And, term(right))
    case RowCondition.Or(left, right) =>
      Sql.Logical(term(left), Sql.Logical.Op.Or, term(right))
    case RowCondition.Not(negated) => Sql.Not(term(negated))

  private def whenPresent(field: String)(
      test: Sql.Term[Parameter] => Sql.Term[Boolean]
  ): Sql.Term[Boolean] =
    Sql.Logical(Sql.IsPresent(column(field)), Sql.Logical.Op.And, test(column(field)))

  private def equal(left: Sql.Term[Parameter], right: Sql.Term[Parameter]): Sql.Term[Boolean] =
    Sql.Comparison(left, Sql.Comparison.Op.Eq, right)

  private def column(field: String): Sql.Term[Parameter] =
    Sql.Column[field.type, Parameter](alias, field, field)

  private def literal(parameter: Parameter): Sql.Term[Parameter] =
    Sql.Literal(parameter, parameterColumn, "")

  private val parameterColumn: SqlSchema.Column[Parameter] =
    SqlSchema.of[Parameter](
      (parameter, writer) =>
        parameter match
          case Parameter.Text(value) => writer.string(value)
          case Parameter.Integer(value) => writer.long(value)
          case Parameter.Real(value) => writer.double(value)
      ,
      _ => sys.error("RowQuery reads no rows through kyo-sql")
    )

  private def parameter(value: Json): Parameter =
    value.fold(
      sys.error("an absent value is IS NULL, not a parameter"),
      flag => Parameter.Integer(if flag then 1 else 0),
      number => number.toLong.fold(Parameter.Real(number.toDouble))(Parameter.Integer(_)),
      Parameter.Text(_),
      _ => sys.error("a row condition compares scalars only"),
      _ => sys.error("a row condition compares scalars only")
    )
