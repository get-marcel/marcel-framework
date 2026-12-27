package marcel.runtime.store

import marcel.core.EntityDef
import marcel.read.{RowColumns, RowFilter, StoredScalar}
import marcel.runtime.db.EntityTable

import kyo.internal.sqlite.SqliteDialect
import kyo.{Chunk, Maybe, Record, Sql}

/** A SQLite statement and the values of its `?` parameters, in order. */
final case class RowQuery(sql: String, parameters: List[StoredScalar])

object RowQuery:
  private val dialect = SqliteDialect()

  /** The rows of `entity` that satisfy `filter`, read from its [[EntityTable]]. The columns come in
    * field-name order.
    */
  def select[A](entity: EntityDef[A], filter: RowFilter[A]): RowQuery =
    val table = Sql.Table[Any, Any](
      columns = Record.empty.asInstanceOf[Record[Any]],
      alias = RowColumns.alias,
      schemaName = Maybe.empty,
      tableName = EntityTable.nameOf(entity.name),
      columnNames = Chunk.from(entity.fields.keys.toList.sorted)
    )
    val rendered = table.where(_ => RowFilter.condition(filter).sql).render(dialect)
    RowQuery(
      rendered.onlySql.getOrElse(sys.error("kyo-sql rendered no SQLite statement")),
      rendered.params.toList.map(bound =>
        bound.value match
          case parameter: StoredScalar => parameter
          case other => sys.error(s"kyo-sql bound a value RowTerm did not write: $other")
      )
    )
