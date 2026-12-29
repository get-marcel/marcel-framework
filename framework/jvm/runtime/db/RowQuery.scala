package marcel.runtime.db

import marcel.read.{RowColumns, RowCondition, StoredScalar}

import kyo.internal.sqlite.SqliteDialect
import kyo.{Chunk, Maybe, Record, Sql}

import java.sql.{PreparedStatement, ResultSet}

/** A SQLite statement and the values of its `?` parameters, in order. */
private[marcel] final case class RowQuery(sql: String, parameters: List[StoredScalar])

private[marcel] object RowQuery:
  private val dialect = SqliteDialect()

  /** The columns of the record of each row of `table` that meets `condition`, and the mark of a row
    * whose columns do not hold it.
    */
  def select(table: EntityTable, condition: RowCondition[?]): RowQuery =
    val source = Sql.Table[Any, Any](
      columns = Record.empty.asInstanceOf[Record[Any]],
      alias = RowColumns.alias,
      schemaName = Maybe.empty,
      tableName = table.name,
      columnNames =
        Chunk.from(table.refColumn :: table.record.names ::: EntityTable.UndecodedColumn :: Nil)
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

  /** The values of `count` columns of the current row, from column `first`, counted from 1. */
  def values(row: ResultSet, first: Int, count: Int): List[Option[StoredScalar]] =
    List.tabulate(count)(offset =>
      row.getObject(first + offset) match
        case null => None
        case text: String => Some(StoredScalar.Text(text))
        case real: java.lang.Double => Some(StoredScalar.Real(real))
        case integer: Number => Some(StoredScalar.Integer(integer.longValue))
        case other =>
          val source = row.getMetaData
          val column = source.getColumnName(first + offset)
          throw IllegalStateException(
            s"${source.getTableName(first + offset)}.$column holds a ${other.getClass.getName}"
          )
    )
