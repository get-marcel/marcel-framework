package marcel.runtime.db

import marcel.read.{RowColumns, RowCondition, StoredScalar}

import kyo.internal.sqlite.SqliteDialect
import kyo.{Chunk, Maybe, Record, Sql}

import java.sql.PreparedStatement

/** A SQLite statement and the values of its `?` parameters, in order. */
private[marcel] final case class RowQuery(sql: String, parameters: List[StoredScalar])

private[marcel] object RowQuery:
  private val dialect = SqliteDialect()

  /** The ref and the whole row of each row of `table` that meets `condition`. */
  def select(table: EntityTable, condition: RowCondition[?]): RowQuery =
    val source = Sql.Table[Any, Any](
      columns = Record.empty.asInstanceOf[Record[Any]],
      alias = RowColumns.alias,
      schemaName = Maybe.empty,
      tableName = table.name,
      columnNames = Chunk(table.refColumn, EntityTable.InstanceColumn)
    )
    val rendered = source.where(_ => condition.sql).render(dialect)
    RowQuery(
      rendered.onlySql.getOrElse(sys.error("kyo-sql rendered no SQLite statement")),
      rendered.params.toList.map(bound =>
        bound.value match
          case parameter: StoredScalar => parameter
          case other => sys.error(s"kyo-sql bound a value RowTerm did not write: $other")
      )
    )

  /** Sets parameter `index`, counted from 1; None is NULL. */
  def bind(statement: PreparedStatement, index: Int, value: Option[StoredScalar]): Unit =
    value match
      case None => statement.setObject(index, null)
      case Some(StoredScalar.Text(text)) => statement.setString(index, text)
      case Some(StoredScalar.Integer(integer)) => statement.setLong(index, integer)
      case Some(StoredScalar.Real(real)) => statement.setDouble(index, real)
