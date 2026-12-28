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
  /** The position in the log of the state that the tables hold. Tables that cannot be used, or are
    * at a position the log lacks, are emptied first.
    */
  def open: IO[EventId]

  /** Leaves the tables with no rows, at the start of the log. */
  def empty: IO[Unit]

  /** Moves the tables from the state at `base` to `state`, which differs in the `changed` rows.
    * Raises when the tables are at another position. Rows read from the tables must be opened
    * again.
    */
  def save(base: EventId, state: CommittedState, changed: Set[RowKey]): IO[Unit]

  /** Adds the indexes that [[empty]] left out. Lookups work without them, but visit every row. */
  def addIndexes: IO[Unit]

  /** Moves the tables from a commit's base state to the state after it, and raises when they are at
    * another one.
    */
  def record(commit: Commit): IO[Unit]

  def compare(state: CommittedState): IO[EntityTableRepo.Comparison]

private[marcel] object EntityTableRepo:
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

  private final case class Position(stamp: Option[String], cursor: EventId)

  /** `connection` has autocommit off, `writes` guards the store's writers, and `isLogged` tells
    * whether the log holds an event.
    */
  def over(
      tables: EntityTables,
      connection: Connection,
      writes: Mutex[IO],
      isLogged: EventId => IO[Boolean]
  ): EntityTableRepo = new EntityTableRepo:

    def open: IO[EventId] =
      usablePosition.handleError(_ => None).flatMap {
        case Some(cursor) => IO.pure(cursor)
        case None => empty.as(EventId.logStart)
      }

    private def usablePosition: IO[Option[EventId]] =
      transaction {
        val names = entityTableNames().toSet
        currentPosition().filter(_ => tables.tables.forall(table => names.contains(table.name)))
      }.flatMap(
        _.filterA(cursor => if cursor == EventId.logStart then IO.pure(true) else isLogged(cursor))
      )

    def empty: IO[Unit] =
      transaction {
        execute(s"DROP TABLE IF EXISTS $PositionTable")
        entityTableNames().foreach(name => execute(s"DROP TABLE ${EntityTable.quoted(name)}"))
        tables.tables.foreach(table => execute(table.createTable))
        execute(s"CREATE TABLE $PositionTable (stamp TEXT, cursor TEXT NOT NULL)")
        Using.resource(connection.prepareStatement(s"INSERT INTO $PositionTable VALUES (?, ?)")) {
          insert =>
            insert.setString(1, tables.stamp.orNull)
            insert.setString(2, EventId.logStart.value)
            insert.executeUpdate(): Unit
        }
      }

    def save(base: EventId, state: CommittedState, changed: Set[RowKey]): IO[Unit] =
      transaction(writeRows(base, state, changed))

    // PRAGMA optimize would also change the query plans of the event log.
    def addIndexes: IO[Unit] =
      transaction {
        tables.tables.flatMap(_.createIndexes).foreach(execute)
        execute("PRAGMA analysis_limit=1000")
        tables.tables.foreach(table => execute(table.analyze))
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
        storedPosition().filter(_.stamp == tables.stamp).map(_.cursor) match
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

    // Without a stamp nothing tells which build wrote the tables.
    private def currentPosition(): Option[EventId] =
      storedPosition().filter(_.stamp.isDefined).filter(_.stamp == tables.stamp).map(_.cursor)

    private def storedPosition(): Option[Position] =
      val isWritten =
        select(s"SELECT 1 FROM sqlite_schema WHERE name = '$PositionTable'")(_.hasNext)
      if isWritten then
        select(s"SELECT stamp, cursor FROM $PositionTable")(
          _.map(row => Position(Option(row.getString(1)), EventId(row.getString(2)))).nextOption()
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
      val sql = s"UPDATE $PositionTable SET cursor = ? WHERE cursor = ? AND stamp IS ?"
      val movedCount = Using.resource(connection.prepareStatement(sql)) { update =>
        update.setString(1, to.value)
        update.setString(2, from.value)
        update.setString(3, tables.stamp.orNull)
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
