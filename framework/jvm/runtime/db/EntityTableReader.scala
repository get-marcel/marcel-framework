package marcel.runtime.db

import marcel.core.*
import marcel.read.{RowCondition, StoredScalar}

import io.circe.Json
import io.circe.parser.decode

import java.sql.{Connection, ResultSet}
import scala.util.Using

/** Reads the rows of one entity from its table. Each call blocks the calling thread. */
private[marcel] final class EntityTableReader(table: EntityTable, reads: TableReads):
  import EntityTableReader.*

  def name: String = table.name

  def isReference(field: String): Boolean = table.isReference(field)

  def decodes(row: EntityInstance): Boolean = table.decodes(row)

  def find(ref: Ref): Option[EntityInstance] = reads.read(Snapshot(table, _).find(ref))

  /** Runs `read` in one read transaction, begun before it is called. */
  def inSnapshot[A](read: Snapshot => A): A =
    reads.read { connection =>
      execute(connection, "BEGIN")
      try
        // BEGIN alone reads nothing, and the first read fixes the snapshot.
        execute(connection, s"SELECT 1 FROM ${EntityTable.quoted(table.name)} LIMIT 1")
        read(Snapshot(table, connection))
      finally execute(connection, "ROLLBACK")
    }

private[marcel] object EntityTableReader:
  final class Snapshot private[EntityTableReader] (table: EntityTable, connection: Connection):
    private val ref = EntityTable.quoted(table.refColumn)
    private val from = s"FROM ${EntityTable.quoted(table.name)}"
    private val selectRows = s"SELECT $ref, ${EntityTable.quoted(EntityTable.InstanceColumn)} $from"

    def find(id: Ref): Option[EntityInstance] =
      rows(RowQuery(s"$selectRows WHERE $ref = ?", List(StoredScalar.Text(id.value)))).headOption
        .map(_._2)

    def count: Int = select(RowQuery(s"SELECT count(*) $from", Nil))(_.getInt(1)).head

    /** Up to `limit` rows in ref order, from the first one after `after`. */
    def page(after: Option[Ref], limit: Int): List[(Ref, EntityInstance)] =
      rows(paged(selectRows, after, limit))

    def refPage(after: Option[Ref], limit: Int): List[(Ref, Unit)] =
      select(paged(s"SELECT $ref $from", after, limit))(row => Ref(row.getString(1)) -> ())

    private def paged(selection: String, after: Option[Ref], limit: Int): RowQuery =
      RowQuery(
        s"$selection${after.fold("")(_ => s" WHERE $ref > ?")} ORDER BY $ref LIMIT ?",
        after.map(id => StoredScalar.Text(id.value)).toList :+ StoredScalar.Integer(limit)
      )

    def meeting(condition: RowCondition[?]): List[(Ref, EntityInstance)] =
      rows(RowQuery.select(table, condition))

    def referencing(field: String, target: Ref): List[(Ref, EntityInstance)] =
      rows(
        RowQuery(
          s"$selectRows WHERE ${EntityTable.quoted(field)} = ?",
          List(StoredScalar.Text(target.value))
        )
      )

    def holding(key: UniqueKey, values: List[Json]): List[(Ref, EntityInstance)] =
      rows(
        RowQuery(
          s"$selectRows WHERE ${EntityTable.quoted(table.uniqueColumn(key))} = ?",
          List(StoredScalar.Text(EntityTable.uniqueValue(values)))
        )
      )

    def undecoded: List[(Ref, EntityInstance)] =
      rows(RowQuery(s"$selectRows WHERE ${EntityTable.UndecodedColumn} = 1", Nil))

    /** Two rows with the same values in the fields of `key`. */
    def sharing(key: UniqueKey): Option[(Ref, Ref)] =
      val column = EntityTable.quoted(table.uniqueColumn(key))
      select(
        RowQuery(
          s"SELECT min($ref), max($ref) $from WHERE $column IS NOT NULL " +
            s"GROUP BY $column HAVING count(*) > 1 LIMIT 1",
          Nil
        )
      )(row => Ref(row.getString(1)) -> Ref(row.getString(2))).headOption

    private def rows(query: RowQuery): List[(Ref, EntityInstance)] =
      select(query)(row => Ref(row.getString(1)) -> instanceOf(row.getString(2)))

    private def select[A](query: RowQuery)(read: ResultSet => A): List[A] =
      Using.resource(connection.prepareStatement(query.sql)) { statement =>
        query.parameters.zipWithIndex.foreach((value, index) =>
          RowQuery.bind(statement, index + 1, Some(value))
        )
        Using.resource(statement.executeQuery())(found =>
          Iterator.continually(found).takeWhile(_.next()).map(read).toList
        )
      }

  private def instanceOf(stored: String): EntityInstance =
    decode[EntityInstance](stored).fold(
      failure => throw IllegalStateException(s"an entity table holds no JSON object: $failure"),
      identity
    )

  private def execute(connection: Connection, sql: String): Unit =
    Using.resource(connection.createStatement())(_.execute(sql): Unit)
