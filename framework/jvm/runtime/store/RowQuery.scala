package marcel.runtime.store

import marcel.core.EntityDef
import marcel.read.{RowColumns, RowFilter, StoredScalar}

import kyo.internal.sqlite.SqliteDialect
import kyo.{Chunk, Maybe, Record, Sql}

/** A SQLite statement and the values of its `?` parameters, in order. */
final case class RowQuery(sql: String, parameters: List[StoredScalar])

object RowQuery:
  private val dialect = SqliteDialect()

  /** The rows of `entity` that satisfy `filter`, read from the table named for the entity, which
    * has one column per field. Each column holds the encoded form of the decoded value, so a stored
    * `"09:00"` that reads as a `LocalTime` is `"09:00:00"` there; an absent field is NULL and a
    * Boolean is 1 or 0. The columns come in field-name order.
    */
  def select[A](entity: EntityDef[A], filter: RowFilter[A]): RowQuery =
    val table = Sql.Table[Any, Any](
      columns = Record.empty.asInstanceOf[Record[Any]],
      alias = RowColumns.alias,
      schemaName = Maybe.empty,
      tableName = entity.name.value,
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
