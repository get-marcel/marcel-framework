package marcel.runtime.db

import marcel.core.*
import marcel.policy.RowKey
import marcel.read.{CommittedState, StoredScalar}
import marcel.write.Projection

import cats.data.EitherT
import cats.effect.std.Mutex
import cats.effect.{IO, Outcome}
import cats.syntax.all.*
import io.circe.syntax.*

import java.sql.{Connection, ResultSet}
import scala.util.Using

/** The entity tables beside the log in the event store's file: a disposable copy of the state the
  * runtime publishes. Rows and the log position they reflect move in one transaction.
  */
private[marcel] trait EntityTableRepo:
  /** The last event of the state that the tables hold, whether or not the log holds it. */
  def position: IO[Either[EntityTableRepo.Unusable, EventId]]

  /** How tables that other code computed can become those of this code. It changes nothing. A Left
    * when a stored row or an event up to their position shows that a replay may give other rows.
    */
  def adoption: IO[Either[EntityTableRepo.Unusable, EntityTableRepo.Adoption]]

  /** Turns the tables into those of this code. On a Left, and after a crash, they stand nowhere and
    * need [[clear]].
    */
  def adopt(
      adoption: EntityTableRepo.Adoption
  ): IO[Either[EntityTableRepo.Unusable, Unit]]

  /** Leaves the tables with no rows, at the start of the log. */
  def clear: IO[Unit]

  /** The logged rows of entities without a table of their own, all in memory at once. */
  def rowsWithoutTable: IO[RawDb]

  /** Moves the tables from the state at `base` to `state`, which differs in the `changed` rows.
    * Raises when the tables are at another position. Rows read from the tables must be opened
    * again.
    */
  def save(base: EventId, state: CommittedState, changed: Set[RowKey]): IO[Unit]

  /** Adds the indexes that [[clear]] left out. Lookups work without them, but visit every row. The
    * query planner gets new statistics when an index is new, or when the log has at least twice the
    * events it had at the last ones.
    */
  def addIndexes: IO[Unit]

  /** Moves the tables from a commit's base state to the state after it, and raises when they are at
    * another one.
    */
  def record(commit: Commit): IO[Unit]

  def compare(state: CommittedState): IO[EntityTableRepo.Comparison]

private[marcel] object EntityTableRepo:
  /** Why nothing says that this code computed what the tables hold. */
  enum Unusable:
    case UnknownBuild(cause: BuildFingerprint.Unavailable)
    case Missing, FromOtherCode
    case CannotAdopt(obstacle: TablesUpdate.Obstacle)
    case Unreadable(error: Throwable)

  /** An `update` that was checked against the rows and the events of the tables at `cursor`. */
  final case class Adoption private[EntityTableRepo] (cursor: EventId, update: TablesUpdate)

  enum Comparison:
    case Equal
    case Different(difference: Difference)

    /** `cursor` is None when the tables are missing or have another stamp. */
    case AtAnotherPosition(cursor: Option[EventId])

  /** The first difference found. It carries no value of a record. */
  enum Difference:
    case Column(entity: EntityName, ref: Ref, column: String)
    case UnexpectedRow(entity: EntityName, ref: Ref)
    case Keys(entity: EntityName, ref: Ref)
    case RowCount(entity: EntityName, stored: Int, expected: Int)

  private val PositionTable = "published_position"

  // Removed entities, and @ephemeral ones the log holds events of.
  private val WithoutTable = "rows_without_table"

  // The JSON of a whole record in a table that is not of its entity.
  private val InstanceColumn = "instance"

  private val EventCountAtAnalysisTable = "event_count_at_analysis"

  private val ReplacedTablePrefix = "replaced_"

  private val RowsPerAdoptedBatch = 5_000

  private val FieldsPerPass = 200

  // One pass over the log is faster than finding each entity's events by index.
  private val EntityPastSql =
    """SELECT json_extract(payload, '$.entity') FROM events
      |WHERE seq <= (SELECT seq FROM events WHERE id = ?1)
      |  AND json_extract(payload, '$.version') > (
      |    SELECT value FROM json_each(?2) WHERE key = json_extract(payload, '$.entity')
      |  ) LIMIT 1""".stripMargin

  /** `values` are those of all columns, unless the row moves to another table. */
  private final case class StoredRow(
      ref: Ref,
      instance: EntityInstance,
      values: Option[List[Option[StoredScalar]]]
  )

  private[runtime] final case class Position(stamp: Option[TablesStamp], cursor: EventId)

  /** Where the tables in this file stand, whether or not they are whole. */
  private[runtime] def storedPosition(connection: Connection): Option[Position] =
    val isWritten = select(
      connection,
      s"SELECT 1 FROM sqlite_schema WHERE name = '$PositionTable'"
    )(_.hasNext)
    if isWritten then
      select(connection, s"SELECT stamp, cursor FROM $PositionTable")(
        _.map(row =>
          Position(Option(row.getString(1)).flatMap(TablesStamp.read), EventId(row.getString(2)))
        ).nextOption()
      )
    else None

  // Every seq up to the last holds an event.
  private[runtime] def eventCount(connection: Connection): Long =
    select(connection, "SELECT coalesce(max(seq), 0) FROM events")(_.map(_.getLong(1)).next())

  private def select[A](connection: Connection, sql: String)(
      read: Iterator[ResultSet] => A
  ): A =
    Using.resource(connection.prepareStatement(sql)) { statement =>
      Using.resource(statement.executeQuery())(found =>
        read(Iterator.continually(found).takeWhile(_.next()))
      )
    }

  /** `connection` has autocommit off, and `writes` guards the store's writers. */
  def over(
      tables: EntityTables,
      connection: Connection,
      writes: Mutex[IO]
  ): EntityTableRepo = new EntityTableRepo:
    private val stamp = tables.stamp.toOption

    private val stampText = stamp.map(_.asJson.noSpacesSortKeys).orNull

    def position: IO[Either[Unusable, EventId]] = tables.stamp match
      case Left(cause) => IO.pure(Left(Unusable.UnknownBuild(cause)))
      case Right(_) =>
        transaction {
          storedPosition(connection) match
            case Some(stored) if stored.stamp != stamp => Left(Unusable.FromOtherCode)
            case Some(stored) if areAllPresent() => Right(stored.cursor)
            case Some(_) | None => Left(Unusable.Missing)
        }.handleError(error => Left(Unusable.Unreadable(error)))

    private val keyTables = tables.tables.flatMap(_.keys)

    private def areAllPresent(): Boolean =
      (WithoutTable :: UndecodedRows.Name :: tables.tables.map(_.name) ++ keyTables.map(
        _.name
      )).toSet
        .subsetOf(tableNames().toSet)

    def adoption: IO[Either[Unusable, Adoption]] =
      transaction {
        for
          position <- storedPosition(connection).toRight(Unusable.Missing)
          before <- position.stamp.toRight(Unusable.FromOtherCode)
          _ <- Either.cond(
            arePresent(before.entities.keys.filter(before.hasTable)),
            (),
            Unusable.Missing
          )
          update <- tables.updateFrom(before)
          _ <- obstacleInRows(update)
            .orElse(obstacleInEvents(update, position.cursor))
            .map(Unusable.CannotAdopt(_))
            .toLeft(())
        yield Adoption(position.cursor, update)
      }.handleError(error => Left(Unusable.Unreadable(error)))

    def adopt(adoption: Adoption): IO[Either[Unusable, Unit]] =
      EitherT
        .liftF(transaction(startAdoption(adoption.update)))
        .flatMap(replaced =>
          adoption.update.changes.traverse_(change =>
            EitherT(adoptRows(change, replaced(change.table.entity), after = None))
          )
        )
        .semiflatMap(_ => transaction(writePosition(adoption.cursor)))
        .value
        .handleError(error => Left(Unusable.Unreadable(error)))

    /** The entities whose rows have to move to a new table. */
    private def startAdoption(update: TablesUpdate): Set[EntityName] =
      execute(s"DELETE FROM $PositionTable")
      update.removedEntities.foreach(entity => dropTable(EntityTable.nameOf(entity)))
      update.addedTables.foreach(createTables)
      val (extensible, replaced) = update.changes.partition(change => isExtensible(change.table))
      extensible.foreach(extendTable)
      replaced.map(_.table).foreach { table =>
        val (name, replacedTable) = (table.name, replacedName(table))
        execute(
          s"ALTER TABLE ${EntityTable.quoted(name)} RENAME TO ${EntityTable.quoted(replacedTable)}"
        )
        execute(table.createTable)
      }
      replaced.map(_.table.entity).toSet

    /** Whether the stored table needs nothing but more columns. */
    private def isExtensible(table: EntityTable): Boolean =
      storedColumnTypes(table).forall((column, kind) =>
        table.columnTypes.get(column).contains(kind)
      )

    private def extendTable(change: TablesUpdate.Change): Unit =
      val table = change.table
      val stored = storedColumnTypes(table)
      dropOtherIndexes(table)
      table.columns
        .filterNot(stored.contains)
        .foreach(column => execute(table.addColumn(column, change.expectedValue(column))))

    private def storedColumnTypes(table: EntityTable): Map[String, String] =
      select(connection, s"SELECT name, type FROM pragma_table_info('${table.name}')")(
        _.map(row => row.getString(1) -> row.getString(2)).toMap
      )

    private def dropOtherIndexes(table: EntityTable): Unit =
      // SQLite keeps the statement without this clause.
      val declared = table.createIndexes.map(_.replaceFirst("IF NOT EXISTS ", "")).toSet
      select(
        connection,
        s"SELECT name, sql FROM sqlite_schema WHERE type = 'index' AND sql NOTNULL " +
          s"AND tbl_name = '${table.name}'"
      )(_.map(row => row.getString(1) -> row.getString(2)).toList)
        .collect { case (name, sql) if !declared(sql) => name }
        .foreach(name => execute(s"DROP INDEX ${EntityTable.quoted(name)}"))

    private def arePresent(entities: Iterable[EntityName]): Boolean =
      (WithoutTable :: UndecodedRows.Name :: entities.map(EntityTable.nameOf).toList).toSet
        .subsetOf(tableNames().toSet)

    private def obstacleInRows(update: TablesUpdate): Option[TablesUpdate.Obstacle] =
      val stored = update.removedEntities.filter(entity => hasRows(EntityTable.nameOf(entity))) ++
        select(connection, s"SELECT DISTINCT entity FROM $WithoutTable")(
          _.map(row => EntityName(row.getString(1))).toList
        )
      stored
        .collectFirst(update.onlyWithoutRows)
        .orElse(update.changes.collectFirst {
          case change if hasRestatedRows(change.table) =>
            TablesUpdate.Obstacle.RestatedRows(change.table.entity)
        })

    private def hasRestatedRows(table: EntityTable): Boolean =
      select(
        connection,
        s"SELECT 1 FROM ${EntityTable.quoted(table.name)} " +
          s"WHERE ${EntityTable.RestatedColumn} = 1 LIMIT 1"
      )(_.hasNext)

    private def obstacleInEvents(
        update: TablesUpdate,
        cursor: EventId
    ): Option[TablesUpdate.Obstacle] =
      laterEvents(update, cursor).orElse(earlierValues(update.addedFields, cursor))

    // In parts, since SQLite limits how deep an expression is.
    private def earlierValues(
        fields: List[(EntityName, String)],
        cursor: EventId
    ): Option[TablesUpdate.Obstacle] =
      fields.grouped(FieldsPerPass).flatMap(earlierValue(_, cursor)).nextOption()

    private def earlierValue(
        fields: List[(EntityName, String)],
        cursor: EventId
    ): Option[TablesUpdate.Obstacle] =
      val isWritten = "(json_extract(payload, '$.entity') = ? AND json_type(payload, ?) NOTNULL)"
      val sql = "SELECT json_extract(payload, '$.entity') FROM events " +
        "WHERE seq <= (SELECT seq FROM events WHERE id = ?) " +
        s"AND (${fields.map(_ => isWritten).mkString(" OR ")}) LIMIT 1"
      val parameters = cursor.value :: fields.flatMap((entity, field) =>
        List(entity.value, s"$$.data.${EntityTable.quoted(field)}")
      )
      Using.resource(connection.prepareStatement(sql)) { statement =>
        parameters.zipWithIndex.foreach((value, index) => statement.setString(index + 1, value))
        Using.resource(statement.executeQuery())(found =>
          Option.when(found.next())(
            TablesUpdate.Obstacle.EarlierValues(EntityName(found.getString(1)))
          )
        )
      }

    private def laterEvents(
        update: TablesUpdate,
        cursor: EventId
    ): Option[TablesUpdate.Obstacle] =
      val versions = update.newestVersions
      if versions.isEmpty then None
      else
        Using.resource(connection.prepareStatement(EntityPastSql)) { statement =>
          statement.setString(1, cursor.value)
          statement.setString(2, versions.asJson.noSpaces)
          Using.resource(statement.executeQuery())(found =>
            Option.when(found.next())(
              TablesUpdate.Obstacle.LaterEvents(EntityName(found.getString(1)))
            )
          )
        }

    private def hasRows(table: String): Boolean =
      select(connection, s"SELECT 1 FROM ${EntityTable.quoted(table)} LIMIT 1")(_.hasNext)

    private def replacedName(table: EntityTable): String = s"$ReplacedTablePrefix${table.name}"

    private def dropTable(name: String): Unit =
      execute(s"DROP TABLE IF EXISTS ${EntityTable.quoted(name)}")

    private def createTables(table: EntityTable): Unit =
      (table.createTable :: table.keys.map(_.createTable).toList).foreach(execute)

    private def writePosition(cursor: EventId): Unit =
      Using.resource(connection.prepareStatement(s"INSERT INTO $PositionTable VALUES (?, ?)")) {
        insert =>
          insert.setString(1, stampText)
          insert.setString(2, cursor.value)
          insert.executeUpdate(): Unit
      }

    // In batches, since one transaction would write all rows to the WAL first.
    private def adoptRows(
        change: TablesUpdate.Change,
        isReplaced: Boolean,
        after: Option[Ref]
    ): IO[Either[Unusable, Unit]] =
      transaction(adoptBatch(change, isReplaced, after)).flatMap {
        case Left(obstacle) => IO.pure(Left(Unusable.CannotAdopt(obstacle)))
        case Right(Some(lastRef)) => adoptRows(change, isReplaced, Some(lastRef))
        case Right(None) =>
          IO.whenA(isReplaced)(transaction(dropReplaced(change.table))).as(Right(()))
      }

    private def dropReplaced(table: EntityTable): Unit =
      val (adopted, replaced) = (rowCount(table.name), rowCount(replacedName(table)))
      if adopted != replaced then
        throw IllegalStateException(s"${table.name} took $adopted of $replaced rows")
      dropTable(replacedName(table))

    private def rowCount(table: String): Long =
      select(connection, s"SELECT count(*) FROM ${EntityTable.quoted(table)}")(
        _.map(_.getLong(1)).next()
      )

    private def adoptBatch(
        change: TablesUpdate.Change,
        isReplaced: Boolean,
        after: Option[Ref]
    ): Either[TablesUpdate.Obstacle, Option[Ref]] =
      val table = change.table
      val stored = storedRows(change, isReplaced, after)
      stored
        .traverse { row =>
          change.evolution(row.instance).map { instance =>
            val adopted = table.row(row.ref, instance)
            val isInPlace = adopted.undecoded.isEmpty && row.values.contains(adopted.values)
            Option.unless(isInPlace)(row.ref -> adopted)
          }
        }
        .map { rows =>
          upsert(table, rows.flatten)
          stored.lastOption.map(_.ref)
        }

    private def storedRows(
        change: TablesUpdate.Change,
        isReplaced: Boolean,
        after: Option[Ref]
    ): List[StoredRow] =
      val table = change.table
      val source = if isReplaced then replacedName(table) else table.name
      val quotedSource = EntityTable.quoted(source)
      val key = EntityTable.quoted(table.refColumn)
      val record = change.stored
      val columns = if isReplaced then record.names else table.columns
      val recordIndexes = record.names.map(columns.indexOf)
      val selected = (table.refColumn :: columns).map(EntityTable.quoted)
      val sql =
        s"SELECT ${UndecodedRows.recordOf(table.entity, s"$quotedSource.$key")} AS undecoded, " +
          s"${selected.mkString(", ")} " +
          s"FROM $quotedSource ${after.fold("")(_ => s"WHERE $key > ? ")}" +
          s"ORDER BY $key LIMIT $RowsPerAdoptedBatch"
      Using.resource(connection.prepareStatement(sql)) { statement =>
        after.foreach(ref => statement.setString(1, ref.value))
        Using.resource(statement.executeQuery())(rows =>
          Iterator
            .continually(rows)
            .takeWhile(_.next())
            .map { row =>
              val ref = Ref(row.getString(2))
              val values = RowQuery.values(row, 3, columns.size)
              StoredRow(
                ref,
                Option(row.getString(1))
                  .map(EntityTable.instanceOf)
                  .getOrElse(record.instanceOf(ref, recordIndexes.map(values.toIndexedSeq))),
                Option.unless(isReplaced)(values)
              )
            }
            .toList
        )
      }

    def clear: IO[Unit] =
      transaction {
        execute(s"DROP TABLE IF EXISTS $PositionTable")
        List(WithoutTable, UndecodedRows.Name).foreach(dropTable)
        tableNames()
          .filter(name =>
            List(EntityTable.NamePrefix, KeyTable.NamePrefix, ReplacedTablePrefix)
              .exists(name.startsWith)
          )
          .foreach(dropTable)
        tables.tables.foreach(createTables)
        execute(UndecodedRows.createTable)
        execute(
          s"CREATE TABLE $WithoutTable (entity TEXT NOT NULL, ref TEXT NOT NULL, " +
            "instance TEXT NOT NULL, PRIMARY KEY (entity, ref))"
        )
        execute(s"CREATE TABLE $PositionTable (stamp TEXT, cursor TEXT NOT NULL)")
        writePosition(EventId.logStart)
      }

    def save(base: EventId, state: CommittedState, changed: Set[RowKey]): IO[Unit] =
      transaction {
        writeRows(base, state, changed)
        writeRowsWithoutTable(state, changed.filter(key => tables.tableOf(key.entity).isEmpty))
      }

    def rowsWithoutTable: IO[RawDb] = transaction(storedRowsWithoutTable())

    def addIndexes: IO[Unit] =
      transaction {
        val indexNamesBefore = indexNames()
        (tables.tables.flatMap(_.createIndexes) ++ keyTables.map(_.createIndex)).foreach(execute)
        val eventCount = EntityTableRepo.eventCount(connection)
        if indexNames() != indexNamesBefore || !eventCountAtAnalysis().exists(eventCount < _ * 2)
        then analyze(eventCount)
      }

    // PRAGMA optimize would also change the query plans of the event log.
    private def analyze(eventCount: Long): Unit =
      execute("PRAGMA analysis_limit=1000")
      (tables.tables.map(_.analyze) ++ keyTables.map(_.analyze)).foreach(execute)
      execute(s"DROP TABLE IF EXISTS $EventCountAtAnalysisTable")
      execute(s"CREATE TABLE $EventCountAtAnalysisTable AS SELECT $eventCount AS event_count")

    private def eventCountAtAnalysis(): Option[Long] =
      if tableNames().contains(EventCountAtAnalysisTable) then
        select(connection, s"SELECT event_count FROM $EventCountAtAnalysisTable")(
          _.map(_.getLong(1)).nextOption()
        )
      else None

    // A live commit logs no change to a row that has no table.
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
        storedPosition(connection).filter(_.stamp == stamp).map(_.cursor) match
          case Some(state.cursor) =>
            firstDifference(state).fold(Comparison.Equal)(Comparison.Different(_))
          case other => Comparison.AtAnotherPosition(other)
      }

    private def firstDifference(state: CommittedState): Option[Difference] =
      tables.tables.iterator
        .flatMap(table =>
          tableDifference(table, state).orElse(
            table.keys.flatMap(keysDifference(_, rowsOf(state, table)))
          )
        )
        .nextOption()
        .orElse(differenceWithoutTable(state))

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

    private def execute(sql: String): Unit =
      Using.resource(connection.createStatement())(_.execute(sql): Unit)

    private def writeRows(base: EventId, state: CommittedState, keys: Set[RowKey]): Unit =
      moveCursor(base, state.cursor)
      keys.groupBy(_.entity).foreach { (entity, changed) =>
        tables.tableOf(entity).foreach { table =>
          val rows = rowsOf(state, table)
          // A set of the rows would hash each one whole.
          writeChanges(table, changed.toList.map(key => key.ref -> rows.get(key.ref)))
        }
      }

    private def writeRowsWithoutTable(state: CommittedState, keys: Set[RowKey]): Unit =
      keys.foreach { key =>
        state.rows.get(key.entity).flatMap(_.get(key.ref)) match
          case Some(instance) =>
            update(
              s"INSERT OR REPLACE INTO $WithoutTable VALUES (?, ?, ?)",
              key.entity.value,
              key.ref.value,
              EntityTable.instanceText(instance)
            )
          case None =>
            update(
              s"DELETE FROM $WithoutTable WHERE entity = ? AND ref = ?",
              key.entity.value,
              key.ref.value
            )
      }

    private def update(sql: String, parameters: String*): Unit =
      Using.resource(connection.prepareStatement(sql)) { statement =>
        parameters.zipWithIndex.foreach((value, index) => statement.setString(index + 1, value))
        statement.executeUpdate(): Unit
      }

    private def storedRowsWithoutTable(): RawDb =
      select(connection, s"SELECT entity, ref, instance FROM $WithoutTable")(
        _.map(row =>
          EntityName(row.getString(1)) ->
            (Ref(row.getString(2)) -> EntityTable.instanceOf(row.getString(3)))
        ).toList
      ).groupMap(_._1)(_._2).map((entity, rows) => entity -> rows.toMap)

    private def writeChanges(
        table: EntityTable,
        changes: Iterable[(Ref, Option[EntityInstance])]
    ): Unit =
      upsert(table, changes.toList.collect { case (ref, Some(row)) => ref -> table.row(ref, row) })
      delete(table, changes.collect { case (ref, None) => ref })
      table.keys.foreach(writeKeys(_, changes))

    private def writeKeys(
        keys: KeyTable,
        changes: Iterable[(Ref, Option[EntityInstance])]
    ): Unit =
      val texts = changes.map((ref, row) => ref -> keys.keysText(row))
      List(keys.deleteOthers, keys.insertMissing).foreach { sql =>
        Using.resource(connection.prepareStatement(sql)) { statement =>
          texts.foreach { (ref, text) =>
            statement.setString(1, ref.value)
            statement.setString(2, text)
            statement.executeUpdate(): Unit
          }
        }
      }

    private def moveCursor(from: EventId, to: EventId): Unit =
      val sql = s"UPDATE $PositionTable SET cursor = ? WHERE cursor = ? AND stamp IS ?"
      val movedCount = Using.resource(connection.prepareStatement(sql)) { update =>
        update.setString(1, to.value)
        update.setString(2, from.value)
        update.setString(3, stampText)
        update.executeUpdate()
      }
      if movedCount != 1 then
        throw IllegalStateException(s"the entity tables are not at event '${from.value}'")

    private def upsert(table: EntityTable, rows: List[(Ref, EntityTable.Row)]): Unit =
      if rows.nonEmpty then
        Using.resource(connection.prepareStatement(table.upsert)) { statement =>
          rows.foreach { (_, row) =>
            row.values.zipWithIndex.foreach { (value, index) =>
              RowQuery.bind(statement, index + 1, value)
            }
            statement.executeUpdate(): Unit
          }
        }

        deleteUndecoded(table, rows.collect { case (ref, row) if row.undecoded.isEmpty => ref })
        rows.foreach((ref, row) =>
          row.undecoded.foreach(instance =>
            update(
              s"INSERT OR REPLACE INTO ${UndecodedRows.Name} VALUES (?, ?, ?)",
              table.entity.value,
              ref.value,
              EntityTable.instanceText(instance)
            )
          )
        )

    private def deleteUndecoded(table: EntityTable, refs: Iterable[Ref]): Unit =
      if hasRows(UndecodedRows.Name) then
        refs.foreach(ref =>
          update(
            s"DELETE FROM ${UndecodedRows.Name} WHERE entity = ? AND ref = ?",
            table.entity.value,
            ref.value
          )
        )

    private def delete(table: EntityTable, refs: Iterable[Ref]): Unit =
      if refs.nonEmpty then
        deleteUndecoded(table, refs)
        Using.resource(connection.prepareStatement(table.delete)) { statement =>
          refs.foreach { ref =>
            statement.setString(1, ref.value)
            statement.executeUpdate(): Unit
          }
        }

    private def tableNames(): List[String] = namesOf("table")

    private def indexNames(): Set[String] = namesOf("index").toSet

    private def namesOf(kind: "table" | "index"): List[String] =
      select(connection, s"SELECT name FROM sqlite_schema WHERE type = '$kind'")(
        _.map(_.getString(1)).toList
      )

    private def differenceWithoutTable(state: CommittedState): Option[Difference] =
      val stored = storedRowsWithoutTable()
      val expected = state.rows.filter((entity, _) => tables.tableOf(entity).isEmpty)
      (stored.keySet ++ expected.keySet).iterator
        .flatMap(entity =>
          rowsDifference(
            entity,
            stored.getOrElse(entity, Map.empty),
            expected.getOrElse(entity, Map.empty)
          )
        )
        .nextOption()

    private def keysDifference(
        keys: KeyTable,
        rows: Map[Ref, EntityInstance]
    ): Option[Difference] =
      val stored = select(connection, keys.selectAll)(
        _.map(row => Ref(row.getString(1)) -> row.getString(2)).toList
      ).groupMap(_._1)(_._2)
      (stored.keysIterator.filterNot(rows.contains) ++ rows.iterator.collect {
        case (ref, row) if stored.getOrElse(ref, Nil).toSet != keys.keysOf(row) => ref
      }).nextOption().map(Difference.Keys(keys.entity, _))

    private def tableDifference(table: EntityTable, state: CommittedState): Option[Difference] =
      val expected = rowsOf(state, table)
      val refIndex = table.columns.indexOf(table.refColumn)
      select(connection, table.selectAll) { rows =>
        val (rowCount, firstDifference) =
          rows.foldLeft((0, Option.empty[Difference])) { case ((count, found), row) =>
            (
              count + 1,
              found.orElse(
                rowDifference(
                  table,
                  expected,
                  refIndex,
                  RowQuery.values(row, 1, table.columns.size)
                )
              )
            )
          }
        firstDifference
          .orElse(undecodedDifference(table, expected))
          .orElse(
            Option.when(rowCount != expected.size)(
              Difference.RowCount(table.entity, rowCount, expected.size)
            )
          )
      }

    private def undecodedDifference(
        table: EntityTable,
        expected: Map[Ref, EntityInstance]
    ): Option[Difference] =
      val stored = select(connection, s"SELECT entity, ref, instance FROM ${UndecodedRows.Name}")(
        _.filter(_.getString(1) == table.entity.value)
          .map(row => Ref(row.getString(2)) -> EntityTable.instanceOf(row.getString(3)))
          .toMap
      )
      rowsDifference(table.entity, stored, expected.filterNot((_, row) => table.decodes(row)))

  private def rowsOf(state: CommittedState, table: EntityTable): Map[Ref, EntityInstance] =
    state.rows.getOrElse(table.entity, Map.empty)

  private def rowsDifference(
      entity: EntityName,
      stored: Map[Ref, EntityInstance],
      expected: Map[Ref, EntityInstance]
  ): Option[Difference] =
    stored
      .collectFirst {
        case (ref, _) if !expected.contains(ref) => Difference.UnexpectedRow(entity, ref)
        case (ref, row) if !expected.get(ref).contains(row) =>
          Difference.Column(entity, ref, InstanceColumn)
      }
      .orElse(
        Option.when(stored.size != expected.size)(
          Difference.RowCount(entity, stored.size, expected.size)
        )
      )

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
        table.columns.lazyZip(stored).lazyZip(table.row(ref, instance).values).collectFirst {
          case (column, found, wanted) if !isAlike(column, found, wanted) =>
            Difference.Column(table.entity, ref, column)
        }

  // The mark stays after the log writes the field again in the form of its column.
  private def isAlike(
      column: String,
      found: Option[StoredScalar],
      wanted: Option[StoredScalar]
  ): Boolean =
    found == wanted || (column == EntityTable.RestatedColumn && wanted.isEmpty)
