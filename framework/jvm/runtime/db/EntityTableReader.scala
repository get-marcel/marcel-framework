package marcel.runtime.db

import marcel.core.*
import marcel.read.{RowCondition, RowGrouping, RowLookup, StoredScalar}
import marcel.values.DateTimeInterval

import io.circe.Json
import io.circe.syntax.*

import java.sql.{Connection, PreparedStatement, ResultSet}
import java.time.Instant
import scala.util.Using

/** Reads the rows of one entity from its table. Each call blocks the calling thread. */
private[marcel] final class EntityTableReader(table: EntityTable, reads: TableReads):
  import EntityTableReader.*

  def name: String = table.name

  def isReference(field: String): Boolean = table.isReference(field)

  def columnsOf[A](grouping: RowGrouping[A]): Option[GroupColumns[A]] = table.columnsOf(grouping)

  def keyTableOf(lookup: RowLookup[?]): KeyTable =
    table.keys
      .filter(_.lookup eq lookup)
      .getOrElse(
        throw IllegalArgumentException(
          s"no table holds the keys of this ${lookup.entity.value} lookup"
        )
      )

  def recencyColumn: Option[String] = table.recencyColumn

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
    private val selectRows = s"SELECT ${table.selection} $from"

    def find(id: Ref): Option[EntityInstance] =
      rows(RowQuery(s"$selectRows WHERE $ref = ?", List(StoredScalar.Text(id.value)))).headOption
        .map(_._2)

    def count: Int = select(RowQuery(s"SELECT count(*) $from", Nil))(_.getInt(1)).head

    /** Up to `limit` rows in ref order, from the first one after `after`. */
    def page(after: Option[Ref], limit: Int): List[(Ref, EntityInstance)] =
      rows(paged(selectRows, after, limit))

    def refPage(after: Option[Ref], limit: Int): List[(Ref, Unit)] =
      select(paged(s"SELECT $ref $from", after, limit))(row => Ref(row.getString(1)) -> ())

    /** Up to `limit` rows, each with its recency, from the first one after `after`. */
    def newestPage(
        recency: String,
        after: Option[(Long, Ref)],
        limit: Int
    ): List[(Ref, (Long, EntityInstance))] =
      val start = after.fold("")(_ => s" WHERE ($recency, $ref) > (?, ?)")
      val bounds = after.toList.flatMap((passed, id) =>
        List(StoredScalar.Integer(passed), StoredScalar.Text(id.value))
      )
      select(
        RowQuery(
          s"SELECT ${table.selection}, $recency AS $NewestRecency $from$start " +
            s"ORDER BY $recency, $ref LIMIT ?",
          bounds :+ StoredScalar.Integer(limit)
        )
      ) { row =>
        val (id, instance) = table.recordIn(row)
        id -> (row.getLong(NewestRecency) -> instance)
      }

    private def paged(selection: String, after: Option[Ref], limit: Int): RowQuery =
      RowQuery(
        s"$selection${after.fold("")(_ => s" WHERE $ref > ?")} ORDER BY $ref LIMIT ?",
        after.map(id => StoredScalar.Text(id.value)).toList :+ StoredScalar.Integer(limit)
      )

    def meeting(condition: RowCondition[?]): List[(Ref, EntityInstance)] =
      // No column tells whether a record they do not hold meets it.
      select(RowQuery.select(table, condition))(row =>
        Option.when(row.getObject(EntityTable.UndecodedColumn) == null)(table.recordIn(row))
      ).flatten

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

    def present(refs: Set[Ref]): List[Ref] =
      select(
        RowQuery(
          s"SELECT $ref $from WHERE $ref IN (SELECT value FROM json_each(?))",
          List(StoredScalar.Text(refs.map(_.value).asJson.noSpaces))
        )
      )(row => Ref(row.getString(1)))

    def foundBy(keys: KeyTable, key: String): List[(Ref, EntityInstance)] =
      rows(
        RowQuery(
          s"$selectRows WHERE $ref IN (${keys.selectRefs})",
          List(StoredScalar.Text(key), StoredScalar.Text(KeyTable.AnyKey))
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
    def failedRows(columns: GroupColumns[?]): List[(Ref, Option[String])] =
      select(RowQuery(s"SELECT $ref, ${columns.group} $from WHERE ${columns.failedMark} = 1", Nil))(
        row => Ref(row.getString(1)) -> Option(row.getString(2))
      )

    /** Each group with a row outside `excluded`, and the first such row. */
    def firstRefs(columns: GroupColumns[?], excluded: List[Ref]): List[(String, Ref)] =
      select(
        RowQuery(
          s"SELECT ${columns.group}, min($ref) $from WHERE ${columns.group} NOTNULL " +
            s"AND $ref NOT IN (SELECT value FROM json_each(?)) GROUP BY ${columns.group}",
          List(StoredScalar.Text(excluded.map(_.value).asJson.noSpaces))
        )
      )(row => row.getString(1) -> Ref(row.getString(2)))

    def totals(columns: GroupColumns.Measured, groups: Set[String]): Map[String, Long] =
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
    def measuresOf(columns: GroupColumns.Measured, refs: List[Ref]): List[(String, Long)] =
      selectEach(
        s"SELECT ${columns.group}, ${columns.measure} $from " +
          s"WHERE $ref = ? AND ${columns.measure} NOTNULL",
        refs.map(_.value)
      )(row => row.getString(1) -> row.getLong(2))

    def periods(
        columns: GroupColumns.Timed,
        groups: Set[String]
    ): List[(String, (Ref, DateTimeInterval))] =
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
      select(query)(table.recordIn)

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

  private val NewestRecency = "_recency_read"

  // Above it, one pass over all groups is cheaper than a lookup of each.
  private val MaxLookups = 200

  private def execute(connection: Connection, sql: String): Unit =
    Using.resource(connection.createStatement())(_.execute(sql): Unit)
