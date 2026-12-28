package marcel.runtime.db

import marcel.core.*
import marcel.policy.RowKey
import marcel.read.{CommittedState, StoredScalar}
import marcel.write.Projection

import cats.effect.std.Mutex
import cats.effect.{IO, Outcome}
import cats.syntax.all.*

import java.sql.{Connection, ResultSet}
import scala.util.Using

/** The entity tables beside the log in the event store's file: a disposable copy of the state the
  * runtime publishes. Rows and the log position they reflect move in one transaction.
  */
private[marcel] trait EntityTableRepo:
  /** Makes the tables equal to `state`, which holds the whole log. It writes only the rows changed
    * after the tables' own position when their stamp, that position and the other rows allow it.
    */
  def catchUp(state: CommittedState): IO[EntityTableRepo.CaughtUp]

  /** Moves the tables from a commit's base state to the state after it, and raises when they are at
    * another one.
    */
  def record(commit: Commit): IO[Unit]

  def compare(state: CommittedState): IO[EntityTableRepo.Comparison]

private[marcel] object EntityTableRepo:
  enum CaughtUp:
    /** The tables were missing, or had another stamp or a position the log lacks. */
    case Built
    case Followed(rowCount: Int)

    /** The tables held something the log no longer means, as after an edited migration. */
    case Repaired(difference: Difference)

    /** The tables could not be read or written, for instance because one was missing. */
    case Replaced(error: Throwable)

  enum Comparison:
    case Equal
    case Different(difference: Difference)

    /** `cursor` is None when the tables are missing or have another stamp. */
    case AtAnotherPosition(cursor: Option[EventId])

  /** The first difference found. It carries no value of a record. */
  enum Difference:
    case Column(entity: EntityName, ref: Ref, column: String)
    case UnexpectedRow(entity: EntityName, ref: Ref)
    case RowCount(entity: EntityName, stored: Int, expected: Int)

  private val PositionTable = "published_position"
  private val RowsPerTransaction = 5_000

  private final case class Position(stamp: String, cursor: EventId)

  /** `changedAfter` reads the rows that events after a cursor change, or None for a cursor the log
    * does not hold. `connection` has autocommit off, and `writes` guards the store's writers.
    */
  def over(
      tables: EntityTables,
      connection: Connection,
      writes: Mutex[IO],
      changedAfter: EventId => IO[Option[Set[RowKey]]]
  ): EntityTableRepo = new EntityTableRepo:

    def catchUp(state: CommittedState): IO[CaughtUp] =
      followAndVerify(state)
        .handleError(CaughtUp.Replaced(_))
        .flatTap {
          case CaughtUp.Followed(_) => analyze
          case CaughtUp.Built | CaughtUp.Repaired(_) | CaughtUp.Replaced(_) => rebuild(state)
        }

    private def followAndVerify(state: CommittedState): IO[CaughtUp] =
      follow(state).flatMap {
        case None => IO.pure(CaughtUp.Built)
        case Some(rowCount) =>
          transaction(firstDifference(state))
            .map(_.fold(CaughtUp.Followed(rowCount))(CaughtUp.Repaired(_)))
      }

    private def follow(state: CommittedState): IO[Option[Int]] =
      for
        position <- transaction(readPosition())
        base = position.filter(_.stamp == tables.stamp).map(_.cursor)
        changed <- base.flatTraverse(cursor => changedAfter(cursor).map(_.map(cursor -> _)))
        _ <- changed.traverse_((cursor, keys) => transaction(writeRows(cursor, state, keys)))
      yield changed.map(_._2.size)

    private def rebuild(state: CommittedState): IO[Unit] =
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
        analyze *>
        transaction {
          execute(s"CREATE TABLE $PositionTable (stamp TEXT NOT NULL, cursor TEXT NOT NULL)")
          Using.resource(connection.prepareStatement(s"INSERT INTO $PositionTable VALUES (?, ?)")) {
            insert =>
              insert.setString(1, tables.stamp)
              insert.setString(2, state.cursor.value)
              insert.executeUpdate(): Unit
          }
        }

    def record(commit: Commit): IO[Unit] =
      val rows = commit.after.collect { case (entity, stored: TableRows) => entity -> stored }
      val changed = commit.events.flatMap(Projection.changedRows).toSet
      transaction {
        writeRows(
          commit.baseCursor,
          commit.afterState,
          changed.filterNot(key => rows.contains(key.entity))
        )
        val moved = rows.filter((_, stored) => stored.isAhead)
        moved.foreach { (entity, stored) =>
          tables.tableOf(entity).foreach(table => writeChanges(table, stored.startMove()))
        }
        moved.values
      }.flatMap(moved => IO(moved.foreach(_.finishMove())))

    def compare(state: CommittedState): IO[Comparison] =
      transaction {
        readPosition().filter(_.stamp == tables.stamp).map(_.cursor) match
          case Some(state.cursor) =>
            firstDifference(state).fold(Comparison.Equal)(Comparison.Different(_))
          case other => Comparison.AtAnotherPosition(other)
      }

    private def firstDifference(state: CommittedState): Option[Difference] =
      tables.tables.iterator.flatMap(tableDifference(_, state)).nextOption()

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
    private def analyze: IO[Unit] =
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

    private def writeRows(base: EventId, state: CommittedState, keys: Set[RowKey]): Unit =
      moveCursor(base, state.cursor)
      keys.groupBy(_.entity).foreach { (entity, changed) =>
        tables.tableOf(entity).foreach { table =>
          val rows = rowsOf(state, table)
          writeChanges(table, changed.map(key => key.ref -> rows.get(key.ref)))
        }
      }

    private def writeChanges(
        table: EntityTable,
        changes: Iterable[(Ref, Option[EntityInstance])]
    ): Unit =
      upsert(table, changes.collect { case (ref, Some(row)) => ref -> row })
      delete(table, changes.collect { case (ref, None) => ref })

    private def moveCursor(from: EventId, to: EventId): Unit =
      val sql = s"UPDATE $PositionTable SET cursor = ? WHERE cursor = ? AND stamp = ?"
      val movedCount = Using.resource(connection.prepareStatement(sql)) { update =>
        update.setString(1, to.value)
        update.setString(2, from.value)
        update.setString(3, tables.stamp)
        update.executeUpdate()
      }
      if movedCount != 1 then
        throw IllegalStateException(s"the entity tables are not at event '${from.value}'")

    private def upsert(table: EntityTable, rows: Iterable[(Ref, EntityInstance)]): Unit =
      if rows.nonEmpty then
        Using.resource(connection.prepareStatement(table.upsert)) { statement =>
          rows.foreach { (ref, instance) =>
            table.row(ref, instance).zipWithIndex.foreach { (value, index) =>
              RowQuery.bind(statement, index + 1, value)
            }
            statement.executeUpdate(): Unit
          }
        }

    private def delete(table: EntityTable, refs: Iterable[Ref]): Unit =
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

    private def tableDifference(table: EntityTable, state: CommittedState): Option[Difference] =
      val expected = rowsOf(state, table)
      val refIndex = table.columns.indexOf(table.refColumn)
      select(table.selectAll) { rows =>
        val (rowCount, firstDifference) =
          rows.foldLeft((0, Option.empty[Difference])) { case ((count, found), row) =>
            (count + 1, found.orElse(rowDifference(table, expected, refIndex, readRow(table, row))))
          }
        firstDifference.orElse(
          Option.when(rowCount != expected.size)(
            Difference.RowCount(table.entity, rowCount, expected.size)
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
  ): Option[Difference] =
    val ref = stored(refIndex) match
      case Some(StoredScalar.Text(id)) => Ref(id)
      case other => sys.error(s"${table.name} has the row id $other")
    expected.get(ref) match
      case None => Some(Difference.UnexpectedRow(table.entity, ref))
      case Some(instance) =>
        table.columns.lazyZip(stored).lazyZip(table.row(ref, instance)).collectFirst {
          case (column, found, wanted) if found != wanted =>
            Difference.Column(table.entity, ref, column)
        }

  private def readRow(table: EntityTable, row: ResultSet): List[Option[StoredScalar]] =
    table.columns.indices.toList.map(index =>
      row.getObject(index + 1) match
        case null => None
        case text: String => Some(StoredScalar.Text(text))
        case real: java.lang.Double => Some(StoredScalar.Real(real))
        case integer: Number => Some(StoredScalar.Integer(integer.longValue))
        case other => sys.error(s"${table.name} holds a ${other.getClass.getName}")
    )
