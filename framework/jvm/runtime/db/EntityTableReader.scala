package marcel.runtime.db

import marcel.core.*
import marcel.read.{RowCondition, RowGrouping, StoredScalar}
import marcel.values.DateTimeInterval

import io.circe.Json

import java.sql.{Connection, PreparedStatement, ResultSet}
import java.time.Instant
import scala.util.Using

/** Reads the rows of one entity from its table. Each call blocks the calling thread. */
private[marcel] final class EntityTableReader(table: EntityTable, reads: TableReads):
  import EntityTableReader.*

  def name: String = table.name

  def isReference(field: String): Boolean = table.isReference(field)

  def isGrouped(grouping: RowGrouping[?]): Boolean = table.isGrouped(grouping)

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

    def sharing(key: UniqueKey): Option[(Ref, Ref)] =
      val column = EntityTable.quoted(table.uniqueColumn(key))
      select(
        RowQuery(
          s"SELECT min($ref), max($ref) $from WHERE $column IS NOT NULL " +
            s"GROUP BY $column HAVING count(*) > 1 LIMIT 1",
          Nil
        )
      )(row => Ref(row.getString(1)) -> Ref(row.getString(2))).headOption

    /** The rows whose group or contribution the table lacks, each with its group if known. */
    def unplaced(grouping: RowGrouping[?]): List[(Ref, Option[String])] =
      val columns = table.columnsOf(grouping)
      select(RowQuery(s"SELECT $ref, ${columns.group} $from WHERE ${columns.failed} = 1", Nil))(
        row => Ref(row.getString(1)) -> Option(row.getString(2))
      )

    def groupSizes(grouping: RowGrouping[?]): Map[String, Int] =
      val group = table.columnsOf(grouping).group
      select(RowQuery(s"SELECT $group, count(*) $from WHERE $group NOTNULL GROUP BY $group", Nil))(
        row => row.getString(1) -> row.getInt(2)
      ).toMap

    /** The group of each of `refs` that has one. */
    def groupsOf(grouping: RowGrouping[?], refs: List[Ref]): List[String] =
      val group = table.columnsOf(grouping).group
      selectEach(s"SELECT $group $from WHERE $ref = ? AND $group NOTNULL", refs.map(_.value))(
        _.getString(1)
      )

    /** Up to `limit` rows of `group`, in ref order. */
    def rowsIn(grouping: RowGrouping[?], group: String, limit: Int): List[(Ref, EntityInstance)] =
      rows(
        RowQuery(
          s"$selectRows WHERE ${table.columnsOf(grouping).group} = ? ORDER BY $ref LIMIT ?",
          List(StoredScalar.Text(group), StoredScalar.Integer(limit))
        )
      )

    def totals(grouping: RowGrouping.Measured, groups: Set[String]): Map[String, Long] =
      val columns = table.columnsOf(grouping)
      // SQLite fails on a sum past 64 bits, so each half of the numbers has its own.
      val halves = s"sum(${columns.measure} >> 32), sum(${columns.measure} & 4294967295)"
      val selection = s"SELECT ${columns.group}, $halves $from WHERE ${columns.measure} NOTNULL"
      val found =
        if groups.sizeIs > MaxLookups then
          select(RowQuery(s"$selection GROUP BY ${columns.group}", Nil))(totalOf)
        else
          selectEach(
            s"$selection AND ${columns.group} = ? GROUP BY ${columns.group}",
            groups.toList
          )(totalOf)
      found.toMap

    private def totalOf(row: ResultSet): (String, Long) =
      row.getString(1) -> ((row.getLong(2) << 32) + row.getLong(3))

    /** The group and measure of each of `refs` that counts. */
    def measuresOf(grouping: RowGrouping.Measured, refs: List[Ref]): List[(String, Long)] =
      val columns = table.columnsOf(grouping)
      selectEach(
        s"SELECT ${columns.group}, ${columns.measure} $from " +
          s"WHERE $ref = ? AND ${columns.measure} NOTNULL",
        refs.map(_.value)
      )(row => row.getString(1) -> row.getLong(2))

    def periods(
        grouping: RowGrouping.Timed,
        groups: Set[String]
    ): List[(String, (Ref, DateTimeInterval))] =
      val columns = table.columnsOf(grouping)
      selectEach(
        s"SELECT ${columns.group}, $ref, ${columns.start}, ${columns.end} $from " +
          s"WHERE ${columns.start} NOTNULL AND ${columns.group} = ?",
        groups.toList
      )(row =>
        row.getString(1) -> (Ref(row.getString(2)) -> periodOf(row.getLong(3), row.getLong(4)))
      )

    // An interval has whole milliseconds, so this equals the stored one.
    private def periodOf(start: Long, end: Long): DateTimeInterval =
      DateTimeInterval(Instant.ofEpochMilli(start), Instant.ofEpochMilli(end))()

    private def rows(query: RowQuery): List[(Ref, EntityInstance)] =
      select(query)(row => Ref(row.getString(1)) -> EntityTable.instanceOf(row.getString(2)))

    private def select[A](query: RowQuery)(read: ResultSet => A): List[A] =
      Using.resource(connection.prepareStatement(query.sql))(run(_, query.parameters, read))

    private def selectEach[A](sql: String, values: List[String])(read: ResultSet => A): List[A] =
      Using.resource(connection.prepareStatement(sql))(statement =>
        values.flatMap(value => run(statement, List(StoredScalar.Text(value)), read))
      )

    private def run[A](
        statement: PreparedStatement,
        parameters: List[StoredScalar],
        read: ResultSet => A
    ): List[A] =
      parameters.zipWithIndex.foreach((value, index) =>
        RowQuery.bind(statement, index + 1, Some(value))
      )
      Using.resource(statement.executeQuery())(found =>
        Iterator.continually(found).takeWhile(_.next()).map(read).toList
      )

  // Above it, one pass over all groups is cheaper than a lookup of each.
  private val MaxLookups = 200

  private def execute(connection: Connection, sql: String): Unit =
    Using.resource(connection.createStatement())(_.execute(sql): Unit)
