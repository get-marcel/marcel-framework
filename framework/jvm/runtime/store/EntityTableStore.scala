package marcel.runtime.store

import marcel.core.*
import marcel.policy.RowKey
import marcel.read.{CommittedState, StoredScalar}
import marcel.write.Projection

import cats.effect.std.Mutex
import cats.effect.{IO, Outcome}
import cats.syntax.all.*

import java.sql.{Connection, PreparedStatement, ResultSet}
import scala.util.Using

/** The entity tables in the event store's file: a copy of the published state, never its source.
  * Each write moves the rows and the log position they reflect in one transaction, so a crash
  * leaves tables that are behind the log, never tables that disagree with it.
  */
private[marcel] trait EntityTableStore:
  /** Brings the tables to `state`, a prefix of this log. It reads only the events after the tables'
    * own position, unless the tables have another stamp or a position the log lacks.
    */
  def catchUp(tables: EntityTables, state: CommittedState): IO[EntityTableStore.CaughtUp]

  /** Replaces every table with the rows of `state`. */
  def rebuild(tables: EntityTables, state: CommittedState): IO[Unit]

  /** Applies a published commit that the log holds. */
  def record(tables: EntityTables, commit: Commit): IO[Unit]

  def compare(tables: EntityTables, state: CommittedState): IO[EntityTableStore.Comparison]

private[marcel] object EntityTableStore:
  enum CaughtUp:
    case Rebuilt
    case Followed(rowCount: Int)

  enum Comparison:
    case Equal

    /** `firstDifference` names the row and the column, never their values. */
    case Different(firstDifference: String)

    /** The tables reflect another position of the log, or have another stamp. */
    case AtAnotherPosition

  private val PositionTable = "published_position"
  private val RowsPerTransaction = 5_000

  private final case class Position(stamp: String, cursor: EventId)

  /** `changedAfter` reads the rows that events after a cursor change, or None for a cursor the log
    * does not hold. `connection` has autocommit off, and `writes` guards the store's writers.
    */
  def over(
      connection: Connection,
      writes: Mutex[IO],
      changedAfter: EventId => IO[Option[Set[RowKey]]]
  ): EntityTableStore = new EntityTableStore:

    def catchUp(tables: EntityTables, state: CommittedState): IO[CaughtUp] =
      val followed =
        for
          position <- transaction(readPosition())
          changed <- position
            .filter(_.stamp == tables.stamp)
            .flatTraverse(current => changedAfter(current.cursor))
          _ <- changed.traverse_(keys => transaction(writeRows(tables, state, keys)))
        yield changed.map(_.size)
      followed.flatMap {
        case Some(rowCount) => analyze(tables).as(CaughtUp.Followed(rowCount))
        case None => rebuild(tables, state).as(CaughtUp.Rebuilt)
      }

    def rebuild(tables: EntityTables, state: CommittedState): IO[Unit] =
      transaction {
        // Dropping the position first makes an interrupted rebuild start over.
        execute(s"DROP TABLE IF EXISTS $PositionTable")
        entityTableNames().foreach(name => execute(s"DROP TABLE ${EntityTable.quoted(name)}"))
        tables.tables.foreach(table => execute(table.createTable))
      } *>
        tables.tables.traverse_ { table =>
          rowsOf(state, table).iterator
            .grouped(RowsPerTransaction)
            .toList
            .traverse_(rows => transaction(upsert(table, rows)))
        } *>
        transaction(tables.tables.flatMap(_.createIndexes).foreach(execute)) *>
        analyze(tables) *>
        transaction {
          execute(s"CREATE TABLE $PositionTable (stamp TEXT NOT NULL, cursor TEXT NOT NULL)")
          Using.resource(connection.prepareStatement(s"INSERT INTO $PositionTable VALUES (?, ?)")) {
            insert =>
              insert.setString(1, tables.stamp)
              insert.setString(2, state.cursor.value)
              insert.executeUpdate(): Unit
          }
        }

    def record(tables: EntityTables, commit: Commit): IO[Unit] =
      transaction(
        writeRows(tables, commit.afterState, commit.events.flatMap(Projection.changedRows).toSet)
      )

    def compare(tables: EntityTables, state: CommittedState): IO[Comparison] =
      transaction {
        if readPosition().contains(Position(tables.stamp, state.cursor)) then
          tables.tables.iterator
            .flatMap(tableDifference(_, state))
            .nextOption()
            .fold(Comparison.Equal)(Comparison.Different(_))
        else Comparison.AtAnotherPosition
      }

    // An uncommitted statement would otherwise join the next transaction.
    private def transaction[A](body: => A): IO[A] =
      writes.lock.surround(
        IO.blocking {
          val result = body
          connection.commit()
          result
        }.guaranteeCase {
          case Outcome.Succeeded(_) => IO.unit
          case Outcome.Errored(_) | Outcome.Canceled() => IO.blocking(connection.rollback())
        }
      )

    // PRAGMA optimize would also change the query plans of the event log.
    private def analyze(tables: EntityTables): IO[Unit] =
      transaction {
        execute("PRAGMA analysis_limit=1000")
        tables.tables.foreach(table => execute(table.analyze))
      }

    private def readPosition(): Option[Position] =
      val isWritten =
        select(s"SELECT 1 FROM sqlite_schema WHERE name = '$PositionTable'")(_.hasNext)
      if isWritten then
        select(s"SELECT stamp, cursor FROM $PositionTable")(
          _.map(row => Position(row.getString(1), EventId(row.getString(2)))).nextOption()
        )
      else None

    private def execute(sql: String): Unit =
      Using.resource(connection.createStatement())(_.execute(sql): Unit)

    private def writeRows(tables: EntityTables, state: CommittedState, keys: Set[RowKey]): Unit =
      keys.groupBy(_.entity).foreach { (entity, changed) =>
        tables.tableOf(entity).foreach { table =>
          val rows = rowsOf(state, table)
          val (present, absent) = changed.toList.map(_.ref).partition(rows.contains)
          upsert(table, present.map(ref => ref -> rows(ref)))
          delete(table, absent)
        }
      }
      Using.resource(connection.prepareStatement(s"UPDATE $PositionTable SET cursor = ?")) {
        update =>
          update.setString(1, state.cursor.value)
          update.executeUpdate(): Unit
      }

    private def upsert(table: EntityTable, rows: Iterable[(Ref, EntityInstance)]): Unit =
      if rows.nonEmpty then
        Using.resource(connection.prepareStatement(table.upsert)) { statement =>
          rows.foreach { (ref, instance) =>
            table.row(ref, instance).zipWithIndex.foreach { (value, index) =>
              bind(statement, index + 1, value)
            }
            statement.executeUpdate(): Unit
          }
        }

    private def delete(table: EntityTable, refs: List[Ref]): Unit =
      if refs.nonEmpty then
        Using.resource(connection.prepareStatement(table.delete)) { statement =>
          refs.foreach { ref =>
            statement.setString(1, ref.value)
            statement.executeUpdate(): Unit
          }
        }

    private def entityTableNames(): List[String] =
      select(
        s"SELECT name FROM sqlite_schema WHERE type = 'table' AND " +
          s"substr(name, 1, ${EntityTable.NamePrefix.length}) = '${EntityTable.NamePrefix}'"
      )(_.map(_.getString(1)).toList)

    private def tableDifference(table: EntityTable, state: CommittedState): Option[String] =
      val expected = rowsOf(state, table)
      val refIndex = table.columns.indexOf(table.refColumn)
      select(table.selectAll) { rows =>
        val (rowCount, firstDifference) =
          rows.foldLeft((0, Option.empty[String])) { case ((count, found), row) =>
            (count + 1, found.orElse(rowDifference(table, expected, refIndex, readRow(table, row))))
          }
        firstDifference.orElse(
          Option.when(rowCount != expected.size)(
            s"${table.name} has $rowCount rows, expected ${expected.size}"
          )
        )
      }

    private def select[A](sql: String)(read: Iterator[ResultSet] => A): A =
      Using.resource(connection.prepareStatement(sql)) { statement =>
        Using.resource(statement.executeQuery())(found =>
          read(Iterator.continually(found).takeWhile(_.next()))
        )
      }

  private def rowsOf(state: CommittedState, table: EntityTable): Map[Ref, EntityInstance] =
    state.rows.getOrElse(table.entity, Map.empty)

  private def rowDifference(
      table: EntityTable,
      expected: Map[Ref, EntityInstance],
      refIndex: Int,
      stored: List[Option[StoredScalar]]
  ): Option[String] =
    stored(refIndex) match
      case Some(StoredScalar.Text(id)) =>
        expected.get(Ref(id)) match
          case None => Some(s"${table.name}/$id is not in the state")
          case Some(instance) =>
            table.columns
              .lazyZip(stored)
              .lazyZip(table.row(Ref(id), instance))
              .collectFirst {
                case (column, found, wanted) if found != wanted =>
                  s"${table.name}/$id.$column differs from the state"
              }
      case other => Some(s"${table.name} has the row id $other")

  private def readRow(table: EntityTable, row: ResultSet): List[Option[StoredScalar]] =
    table.columns.indices.toList.map(index =>
      row.getObject(index + 1) match
        case null => None
        case text: String => Some(StoredScalar.Text(text))
        case real: java.lang.Double => Some(StoredScalar.Real(real))
        case integer: Number => Some(StoredScalar.Integer(integer.longValue))
        case other => sys.error(s"${table.name} holds a ${other.getClass.getName}")
    )

  private def bind(statement: PreparedStatement, index: Int, value: Option[StoredScalar]): Unit =
    value match
      case None => statement.setObject(index, null)
      case Some(StoredScalar.Text(text)) => statement.setString(index, text)
      case Some(StoredScalar.Integer(integer)) => statement.setLong(index, integer)
      case Some(StoredScalar.Real(real)) => statement.setDouble(index, real)
