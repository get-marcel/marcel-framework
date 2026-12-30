package marcel.test

import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.CommandPortRegistry
import marcel.entity.*
import marcel.evolution.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.InvariantSet
import marcel.runtime.*
import marcel.runtime.ReplayedLog.RebuildReason
import marcel.runtime.store.*
import marcel.runtime.db.*
import marcel.runtime.db.EntityTableRepo.{Comparison, Difference, Unusable}
import marcel.runtime.db.TablesUpdate.Obstacle
import marcel.server.AppPublicUrl
import marcel.values.MoneyCents
import marcel.write.Projection

import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import munit.CatsEffectSuite

import java.nio.file.{Files, Path}
import java.sql.DriverManager
import java.time.{Instant, LocalDate, LocalTime}
import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.duration.*
import scala.util.Using

class EntityTableRepoSpec extends CatsEffectSuite:
  import EntityTableRepoSpec.*

  private val entities = marcel.entity.Schema.entitiesOf[Schema]
  private val defs = Runtime.entityDefsByName(entities)
  private val tables = tablesOf(entities, build = "a")
  private val room = MarcelEntity.of[Room].name

  private def tablesOf(declared: List[EntityDef[?]], build: String): EntityTables =
    EntityTables.of(declared, Nil, InvariantSet.empty, Right(TestBuild(build)))

  private val freshPath: IO[Path] = IO(Files.createTempFile("entity-tables-", ".db"))

  private def envelope(id: String): EventEnvelope =
    EventEnvelope(EventId(id), Instant.ofEpochMilli(1_000L), TxnId(s"txn-$id"), None)

  private def createdRoom(eventId: String, ref: String, fields: (String, Json)*): Event =
    Event.EntityCreated(envelope(eventId), room, Ref(ref), roomFields ++ fields, Version(1))

  private def changedRoom(eventId: String, ref: String, fields: (String, Json)*): Event =
    Event.FieldUpdated(envelope(eventId), room, Ref(ref), fields.toMap, Version(1), None)

  private def after(state: CommittedState, events: List[Event]): CommittedState =
    state.advance(Projection.projectFrom(state.rows, events, defs), events)

  private val start = CommittedState.start(None)

  private def appendAndRecord(
      store: EventStore,
      state: CommittedState,
      events: Event*
  ): IO[CommittedState] =
    val next = after(state, events.toList)
    store.append(events.toList) *>
      store
        .entityTables(tables)
        .record(Commit.between(events.toList, state, next))
        .as(next)

  private def query(path: Path, sql: String): List[List[Any]] =
    Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path")) { connection =>
      Using.resource(connection.createStatement()) { statement =>
        val rows = statement.executeQuery(sql)
        val columnCount = rows.getMetaData.getColumnCount
        Iterator
          .continually(rows)
          .takeWhile(_.next())
          .map(row => (1 to columnCount).toList.map(row.getObject))
          .toList
      }
    }

  test("a column holds the encoded form of the decoded value, and a Json field its stored JSON"):
    for
      path <- freshPath
      _ <- EventStore.open(path).use { store =>
        fillTables(store.entityTables(tables), start) *>
          appendAndRecord(
            store,
            start,
            createdRoom(
              "e1",
              "r1",
              "opensAt" -> "09:00".asJson,
              "note" -> Json.Null,
              "layout" -> Json.obj("seats" -> 4.asJson, "legacy" -> true.asJson)
            )
          )
      }
    yield assertEquals(
      query(
        path,
        "SELECT id, createdAt, isOpen, opensAt, builtOn, kind, price, ratio, note, layout, " +
          "typeof(ratio) FROM entity_room"
      ),
      List(
        List[Any](
          "r1",
          1_000,
          1,
          "09:00:00",
          "2026-12-27",
          "Suite",
          1_250,
          2.0,
          null,
          """{"seats":4,"legacy":true}""",
          "real"
        )
      )
    )

  private def replay(store: EventStore, tables: EntityTables): IO[(ReplayedLog, Comparison)] =
    val repo = store.entityTables(tables)
    ReplayedLog
      .intoTables(
        defs,
        MigrationRegistry.empty,
        store,
        repo,
        StoredEntities(tables, store.tableReads)
      )
      .flatMap(replayed =>
        ReplayedLog
          .inMemoryAt(replayed.state.cursor, defs, MigrationRegistry.empty, store)
          .flatMap(repo.compare)
          .tupleLeft(replayed)
      )

  test("the tables follow creates, updates and deletes, and a reopened store goes on from there"):
    val unrecorded =
      List(createdRoom("e5", "r3"), changedRoom("e6", "r3", "isOpen" -> false.asJson))
    for
      path <- freshPath
      _ <- EventStore.open(path).use { store =>
        for
          _ <- fillTables(store.entityTables(tables), start)
          created <- appendAndRecord(store, start, createdRoom("e1", "r1"), createdRoom("e2", "r2"))
          changed <- appendAndRecord(
            store,
            created,
            changedRoom("e3", "r1", "note" -> "new".asJson)
          )
          deleted <- appendAndRecord(
            store,
            changed,
            Event.EntityDeleted(envelope("e4"), room, Ref("r2"), Version(1))
          )
          compared <- store.entityTables(tables).compare(deleted)
          _ = assertEquals(compared, Comparison.Equal)
          _ <- store.append(unrecorded)
        yield ()
      }
      (replayed, compared) <- EventStore.open(path).use(replay(_, tables))
    yield
      assertEquals(replayed.start, ReplayedLog.Start.AtTables(EventId("e4")))
      assertEquals(replayed.state.cursor, EventId("e6"))
      assertEquals(replayed.eventCount, 6L)
      assertEquals(compared, Comparison.Equal)
      assertEquals(
        query(path, "SELECT id, note, isOpen FROM entity_room ORDER BY id"),
        List(List[Any]("r1", "new", 1), List[Any]("r3", null, 0))
      )

  private val renamesLabel = TablesStamp.Step.RenameField("label", "note")

  private def rebuiltFor(reason: Unusable): ReplayedLog.Start =
    ReplayedLog.Start.AtLogStart(RebuildReason.Unusable(reason))

  test(
    "other stored samples or an evolution of events rebuild, and a removed entity loses its table"
  ):
    for
      path <- freshPath
      starts <- EventStore.open(path).use { store =>
        val build = Right(TestBuild("b", "others"))
        val rooms = entities.filter(_.name == room)
        val newBuild = EntityTables.of(entities, Nil, InvariantSet.empty, build)
        val roomsOnly = EntityTables.of(rooms, Nil, InvariantSet.empty, build)
        val migrated = EntityTables.of(rooms, List(LabelsToNotes), InvariantSet.empty, build)
        store.append(List(createdRoom("e1", "r1"))) *>
          List(tables, tables, newBuild, roomsOnly, migrated, migrated)
            .traverse(replay(store, _))
            .map(_.map { (replayed, compared) =>
              assertEquals(compared, Comparison.Equal)
              replayed.start
            })
      }
    yield
      assertEquals(
        starts,
        List(
          rebuiltFor(Unusable.Missing),
          ReplayedLog.Start.AtTables(EventId("e1")),
          rebuiltFor(Unusable.CannotAdopt(Obstacle.OtherStoredSamples)),
          ReplayedLog.Start.AtAdoptedTables(EventId("e1"), Nil),
          rebuiltFor(Unusable.CannotAdopt(Obstacle.EvolutionOfEvents(room, renamesLabel))),
          ReplayedLog.Start.AtTables(EventId("e1"))
        )
      )
      assertEquals(
        query(path, "SELECT name FROM sqlite_schema WHERE type = 'table' AND name LIKE 'entity%'"),
        List(List[Any]("entity_room"))
      )

  test("tables of an unknown build are rebuilt at every boot"):
    val cause = BuildFingerprint.Unavailable.ClassesNotOnClassPath
    val unknown = EntityTables.of(entities, Nil, InvariantSet.empty, Left(cause))
    for
      path <- freshPath
      starts <- EventStore.open(path).use { store =>
        store.append(List(createdRoom("e1", "r1"))) *> replay(store, unknown).replicateA(2)
      }
    yield assertEquals(
      starts.map((replayed, compared) => (replayed.start, compared)),
      List.fill(2)((rebuiltFor(Unusable.UnknownBuild(cause)), Comparison.Equal))
    )

  test("tables at a position the canonical log lacks are rebuilt"):
    for
      path <- freshPath
      (replayed, compared) <- EventStore.open(path).use { store =>
        fillTables(store.entityTables(tables), start) *>
          appendAndRecord(store, start, createdRoom("local", "lost")) *>
          store.replaceAfter(0L, fs2.Stream.emit(createdRoom("e1", "r1"))) *>
          replay(store, tables)
      }
    yield assertEquals(
      (replayed.start, compared),
      (
        ReplayedLog.Start.AtLogStart(RebuildReason.NotInLog(EventId("local"))),
        Comparison.Equal
      )
    )

  test("tables that refuse the log are rebuilt from its start"):
    for
      path <- freshPath
      (replayed, compared) <- EventStore.open(path).use { store =>
        fillTables(store.entityTables(tables), start) *>
          appendAndRecord(store, start, createdRoom("e1", "r1")) *>
          IO.blocking(execute(path, refuseRooms)) *>
          store.append(List(createdRoom("e2", "r2"))) *>
          replay(store, tables)
      }
    yield
      assert(
        replayed.start match
          case ReplayedLog.Start.AtLogStart(RebuildReason.Refused(error)) =>
            error.getMessage.contains("refused")
          case _ => false,
        replayed.start
      )
      assertEquals(compared, Comparison.Equal)

  test("a row that cannot be read while the log is projected rebuilds the tables"):
    for
      path <- freshPath
      (replayed, compared) <- EventStore.open(path).use { store =>
        fillTables(store.entityTables(tables), start) *>
          appendAndRecord(store, start, createdRoom("e1", "r1")) *>
          IO.blocking(execute(path, "UPDATE entity_room SET layout = 'broken'")) *>
          store.append(List(changedRoom("e2", "r1", "note" -> "new".asJson))) *>
          replay(store, tables)
      }
    yield
      assert(
        replayed.start match
          case ReplayedLog.Start.AtLogStart(RebuildReason.Refused(_: UnreadableTable)) => true
          case _ => false,
        replayed.start
      )
      assertEquals(compared, Comparison.Equal)

  test("a log that cannot be read stops the boot and leaves the tables as they are"):
    for
      path <- freshPath
      (failed, position) <- EventStore.open(path).use { store =>
        val repo = store.entityTables(tables)
        for
          _ <- fillTables(repo, start)
          _ <- appendAndRecord(store, start, createdRoom("e1", "r1"))
          _ <- IO.blocking(
            execute(path, "INSERT INTO events (id, payload) VALUES ('e2', '{\"kind\":\"none\"}')")
          )
          failed <- replay(store, tables).attempt
          position <- repo.position
        yield (failed, position)
      }
    yield
      assert(failed.isLeft, failed)
      assertEquals(position, Right(EventId("e1")))

  test("a comparison covers logged rows of entities that have no table"):
    val legacy = EntityName("legacy")
    def created(eventId: String, ref: String) =
      Event.EntityCreated(
        envelope(eventId),
        legacy,
        Ref(ref),
        Map("n" -> 1.asJson),
        Version(1)
      )
    for
      path <- freshPath
      differences <- EventStore.open(path).use { store =>
        val repo = store.entityTables(tables)
        val events = List(created("e1", "l1"), created("e2", "l2"))
        val state = after(start, events)
        def withRows(change: Map[Ref, EntityInstance] => Map[Ref, EntityInstance]) =
          state.copy(rows = state.rows.updatedWith(legacy)(_.map(change)))
        store.append(events) *> replay(store, tables) *>
          List(
            state,
            withRows(_.updatedWith(Ref("l1"))(_.map(_.updated("n", 2.asJson)))),
            withRows(_.removed(Ref("l2"))),
            withRows(rows => rows.updated(Ref("l3"), rows(Ref("l1"))))
          ).traverse(repo.compare)
      }
    yield assertEquals(
      differences,
      List(
        Comparison.Equal,
        Comparison.Different(Difference.Column(legacy, Ref("l1"), "instance")),
        Comparison.Different(Difference.UnexpectedRow(legacy, Ref("l2"))),
        Comparison.Different(Difference.RowCount(legacy, stored = 2, expected = 3))
      )
    )

  test("a comparison names the row and the column, or the missing row"):
    for
      path <- freshPath
      differences <- EventStore.open(path).use { store =>
        for
          _ <- fillTables(store.entityTables(tables), start)
          state <- appendAndRecord(store, start, createdRoom("e1", "r1"))
          changed = after(state, List(changedRoom("e2", "r1", "note" -> "x".asJson)))
          more = after(state, List(createdRoom("e2", "r2")))
          results <- List(
            state.copy(rows = changed.rows.updatedWith(room)(_.map(_.map(withoutUpdate)))),
            state.copy(rows = more.rows),
            state.copy(rows = Map.empty),
            changed
          ).traverse(store.entityTables(tables).compare(_))
        yield results
      }
    yield assertEquals(
      differences,
      List(
        Comparison.Different(Difference.Column(room, Ref("r1"), "note")),
        Comparison.Different(Difference.RowCount(room, stored = 1, expected = 2)),
        Comparison.Different(Difference.UnexpectedRow(room, Ref("r1"))),
        Comparison.AtAnotherPosition(Some(EventId("e1")))
      )
    )

  private def withoutUpdate(ref: Ref, instance: EntityInstance): (Ref, EntityInstance) =
    ref -> instance.updated("updatedAt", instance("createdAt"))

  test("one index serves each unique key, reference, enum and date"):
    assertEquals(
      EntityTable(MarcelEntity.of[Visit], Nil, None).createIndexes,
      List(
        """CREATE INDEX IF NOT EXISTS "entity_visit.roomId+startsOn" ON "entity_visit" ("roomId", "startsOn")""",
        """CREATE INDEX IF NOT EXISTS "entity_visit._unique_0" ON "entity_visit" ("_unique_0")""",
        """CREATE INDEX IF NOT EXISTS "entity_visit.createdAt" ON "entity_visit" ("createdAt")""",
        """CREATE INDEX IF NOT EXISTS "entity_visit.startsOn" ON "entity_visit" ("startsOn")""",
        """CREATE INDEX IF NOT EXISTS "entity_visit._undecoded" ON "entity_visit" (_undecoded) """ +
          "WHERE _undecoded = 1",
        """CREATE INDEX IF NOT EXISTS "entity_visit._restated" ON "entity_visit" (_restated) """ +
          "WHERE _restated = 1"
      )
    )

  test("only an entity read through `latest` has an index by recency"):
    def recencyIndexes(definition: EntityDef[?]) =
      EntityTable(definition, Nil, None).createIndexes.filter(_.contains("_recency"))
    assertEquals(recencyIndexes(MarcelEntity.of[Visit]), Nil)
    assertEquals(
      recencyIndexes(MarcelEntity.of[TableRowsSpec.Note]),
      List(
        """CREATE INDEX IF NOT EXISTS "entity_note._recency" ON "entity_note" ("_recency", "id")"""
      )
    )

  test("the group of a row, and what the row gives it, are in one index"):
    val byRoom = RowGrouping.Measured(EntityName("visit"), _ => None)
    val byDay = RowGrouping.Timed(EntityName("visit"), _ => None)
    assertEquals(
      EntityTable(MarcelEntity.of[Visit], List(byRoom, byDay), None).createIndexes
        .filter(index => index.contains("_group_") || index.contains("_failed_")),
      List(
        """CREATE INDEX IF NOT EXISTS "entity_visit._group_0" ON "entity_visit" ("_group_0", "_measure_0", "id")""",
        """CREATE INDEX IF NOT EXISTS "entity_visit._group_1" ON "entity_visit" ("_group_1", "_start_1", "_end_1", "id")""",
        """CREATE INDEX IF NOT EXISTS "entity_visit._failed_0" ON "entity_visit" (_failed_0) WHERE _failed_0 = 1""",
        """CREATE INDEX IF NOT EXISTS "entity_visit._failed_1" ON "entity_visit" (_failed_1) WHERE _failed_1 = 1"""
      )
    )

  test("an entity without framework fields keeps its ref in a column of its own"):
    val raw = EntityDef[Json](EntityName("events"), Map("name" -> FieldDef.Str(required = true)))
    val table = EntityTable(raw, Nil, None)
    assertEquals(table.name, "entity_events")
    assertEquals(
      table.columns,
      List("_ref", "_createdAt", "_updatedAt", "name", "_undecoded", "_restated")
    )
    val stored = Map("name" -> "a".asJson, "_createdAt" -> 1.asJson, "_updatedAt" -> 2.asJson)
    assertEquals(
      table.row(Ref("x"), stored),
      EntityTable.Row(
        List(
          Some(StoredScalar.Text("x")),
          Some(StoredScalar.Integer(1)),
          Some(StoredScalar.Integer(2)),
          Some(StoredScalar.Text("a")),
          None,
          None
        ),
        undecoded = None
      )
    )

  test("a row that does not decode keeps its ref, references and unique keys, and its record"):
    val table = EntityTable(MarcelEntity.of[Visit], Nil, None)
    val stored = Map("roomId" -> "r1".asJson, "startsOn" -> "2026-12-27".asJson)
    val row = table.row(Ref("v1"), stored)
    val values = table.columns.zip(row.values).toMap
    assertEquals(row.undecoded, Some(stored))
    assertEquals(
      values.collect { case (column, Some(value)) => column -> value },
      Map(
        "id" -> StoredScalar.Text("v1"),
        "roomId" -> StoredScalar.Text("r1"),
        "_unique_0" -> StoredScalar.Text("""["r1","2026-12-27"]"""),
        "_undecoded" -> StoredScalar.Integer(1)
      )
    )

  test("the writer finds a row by its unique key in any spelling of the log"):
    val user = MarcelEntity.of[User]
    val users = tablesOf(List(user), build = "a")
    val usersByName = Runtime.entityDefsByName(List(user))
    def created(id: String, email: String) = Event.EntityCreated(
      envelope(id),
      user.name,
      Ref(id),
      Map(
        "email" -> email.asJson,
        "isActive" -> true.asJson,
        "scopes" -> PermissionScopes.empty.asJson
      ),
      Version(1)
    )
    def stored(events: Event*) =
      CommittedState(Projection.projectAll(events.toList, usersByName), EventId("u"), None)
    def readBy[A](state: CommittedState)(read: RawDb => A): IO[A] =
      freshPath.flatMap(EventStore.open(_).use { store =>
        fillTables(store.entityTables(users), state) *>
          IO(read(StoredEntities(users, store.tableReads).reopen(state.rows)))
      })
    for
      written <- readBy(stored(created("u1", "Bob@x.com")))(rows =>
        List("bob@x.com", "BOB@X.com", "ana@x.com")
          .map(email => Uniqueness.validate(usersByName, rows, List(created("u2", email))).isRight)
      )
      booted <- readBy(stored(created("u1", "Bob@x.com"), created("u2", "bob@x.com")))(
        Uniqueness.validateState(usersByName, _).isRight
      )
    yield assertEquals((written, booted), (List(false, false, true), false))

  test("a record that does not decode is kept whole until it is repaired or deleted"):
    val undecoded = "SELECT ref, json_extract(instance, '$.opensAt') FROM undecoded_rows"
    def broken(eventId: String, ref: String) =
      createdRoom(eventId, ref, "opensAt" -> "soon".asJson)
    for
      path <- freshPath
      kept <- EventStore.open(path).use { store =>
        val repo = store.entityTables(tables)
        for
          _ <- fillTables(repo, start)
          both <- appendAndRecord(store, start, broken("e1", "r1"), broken("e2", "r2"))
          kept <- IO.blocking(query(path, s"$undecoded ORDER BY ref"))
          held = StoredEntities(tables, store.tableReads).reopen(both.rows)(room)
          _ = assertEquals(held.iterator.toMap, both.rows(room))
          after <- appendAndRecord(
            store,
            both,
            changedRoom("e3", "r1", "opensAt" -> "10:00".asJson),
            Event.EntityDeleted(envelope("e4"), room, Ref("r2"), Version(1))
          )
          compared <- repo.compare(after)
          _ = assertEquals(compared, Comparison.Equal)
        yield kept
      }
    yield
      assertEquals(kept, List(List[Any]("r1", "soon"), List[Any]("r2", "soon")))
      assertEquals(query(path, undecoded), Nil)
      assertEquals(
        query(path, "SELECT id, opensAt, _undecoded FROM entity_room"),
        List(List[Any]("r1", "10:00:00", null))
      )

  test("a unique value has one text for equal JSON, and others for the rest"):
    def text(json: String) = EntityTable.uniqueValue(List(parse(json).fold(throw _, identity)))
    val equal = List(
      List("1", "1.0", "1e0", "10e-1"),
      List("0", "0.0"),
      List("-0.0", "-0"),
      List("1.5", "15e-1", "1.50"),
      List("""{"a":1,"b":[2,{"c":3,"d":4}]}""", """{"b":[2.0,{"d":4,"c":3.0}],"a":1.0}"""),
      List(""""1"""", """"\u0031""""),
      List("9007199254740993"),
      List("9007199254740992"),
      List("[1,2]"),
      List("[2,1]")
    )
    assertEquals(equal.map(_.map(text).distinct.size), equal.map(_ => 1))
    assertEquals(equal.map(group => text(group.head)).distinct.size, equal.size)
    equal.foreach(group => assertEquals(group.map(parse(_)).distinct.size, 1, clue(group)))

  test("names that SQLite takes for one another are refused at boot"):
    def raw(name: String, fields: String*): EntityDef[?] =
      EntityDef[Json](
        EntityName(name),
        fields.map(_ -> FieldDef.Str(required = false)).toMap
      )
    val clashing = List(raw("roomType", "url", "URL"), raw("roomtype"))
    assertEquals(
      EntityTables.nameClashes(clashing, Nil),
      List(
        "entities roomType, roomtype differ only in letter case",
        "roomType: fields URL, url differ only in letter case"
      )
    )
    assertEquals(EntityTables.nameClashes(defs.values.toList, Nil), Nil)
    val taken = EntityDef[Json](
      EntityName("seat"),
      List("_UNDECODED", "_unique_0", "row").map(_ -> FieldDef.Str(required = false)).toMap,
      uniqueness = List(UniqueKey(List("row")))
    )
    assertEquals(
      EntityTables.nameClashes(List(taken), Nil),
      List(
        "seat: field _UNDECODED has the name of a column the framework adds",
        "seat: field _unique_0 has the name of a column the framework adds"
      )
    )
    val grouped = EntityDef[Json](
      EntityName("seat"),
      Map("_Group_0" -> FieldDef.Str(required = false))
    )
    assertEquals(
      EntityTables.nameClashes(
        List(grouped),
        List(RowGrouping.Measured(EntityName("seat"), _ => None))
      ),
      List("seat: field _Group_0 has the name of a column the framework adds")
    )
    for
      path <- freshPath
      boot <- Runtime.create(options(path).copy(entities = clashing)).use_.attempt
    yield assert(boot.left.exists(_.getMessage.contains("differ only in letter case")), boot)

  private def options(path: Path): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      dbPath = path,
      entities = entities,
      ports = (),
      startJobWorker = false
    )

  private def optionsOf(path: Path, build: String): RuntimeOptions[Unit, Unit, Unit] =
    options(path).copy(buildFingerprint = _ => IO.pure(Right(TestBuild(build))))

  // Clearing the tables drops the index.
  private def markTables(path: Path): IO[Unit] =
    IO.blocking(execute(path, "CREATE INDEX marker ON entity_room (note)"))

  private def areMarked(path: Path): IO[Boolean] =
    IO.blocking(query(path, "SELECT 1 FROM sqlite_schema WHERE name = 'marker'").nonEmpty)

  private def newRoom(note: Option[String]): EventDraft =
    EventDraft.EntityCreated(room, roomFields ++ note.map(text => "note" -> text.asJson))

  test("a commit reaches the tables when the log it ships to holds it, not before"):
    def notes(path: Path): IO[List[List[Any]]] =
      IO.blocking(query(path, "SELECT note FROM entity_room"))
    for
      path <- freshPath
      reached <- Deferred[IO, Unit]
      acknowledged <- Deferred[IO, Unit]
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          reached.complete(()) *> acknowledged.get
      seen <- Runtime.create(options(path).copy(shipperOverride = Some(shipper))).use { runtime =>
        for
          write <- runtime.append(newRoom(Some("shipped"))).start
          _ <- reached.get.timeout(10.seconds)
          logged <- EventStore.readAll(path)
          unshipped <- notes(path)
          _ <- acknowledged.complete(())
          _ <- write.joinWithNever.timeout(10.seconds)
          shipped <- notes(path)
        yield (logged.count(_.isInstanceOf[Event.EntityCreated]), unshipped, shipped)
      }
    yield assertEquals(seen, (1, Nil, List(List[Any]("shipped"))))

  test("an ephemeral entity has no table, and its commits leave the position alone"):
    for
      path <- freshPath
      _ <- Runtime.create(options(path)).use { runtime =>
        runtime.append(newRoom(None)) *>
          runtime.append(
            EventDraft.EntityCreated(EntityName("cursor"), Map("column" -> 3.asJson))
          )
      }
      logged <- EventStore.readAll(path)
    yield
      assertEquals(
        query(path, "SELECT cursor FROM published_position"),
        List(List[Any](logged.last.envelope.id.value))
      )
      assertEquals(
        query(path, "SELECT 1 FROM sqlite_schema WHERE name = 'entity_cursor'"),
        Nil
      )

  test("a migration that reshapes and repairs old rows leaves the tables equal to the state"):
    val legacy = List("r1", "r2").map(ref =>
      Event.EntityCreated(
        envelope(ref),
        room,
        Ref(ref),
        roomFields - "kind" + ("label" -> s"old $ref".asJson),
        Version(1)
      )
    )
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(legacy)
      migrated = options(path).copy(migrations = List(LabelsToNotes))
      roomCount <- Runtime.create(migrated).use { runtime =>
        runtime.append(newRoom(Some("fresh"))) *> runtime.state.map(_(room).size)
      }
      stored = query(path, "SELECT note, kind FROM entity_room ORDER BY note")
      _ <- Runtime.create(migrated).use_
      _ <- IO.blocking(execute(path, "DROP TABLE published_position"))
      _ <- Runtime.create(migrated).use_
    yield
      assertEquals(roomCount, 3)
      assertEquals(
        stored,
        List(
          List[Any]("fresh", "Suite"),
          List[Any]("old r1", "Single"),
          List[Any]("repaired", "Single")
        )
      )
      assertEquals(query(path, "SELECT note, kind FROM entity_room ORDER BY note"), stored)

  private val withoutKind =
    Event.EntityCreated(envelope("r1"), room, Ref("r1"), roomFields - "kind", Version(1))

  test("an edited migration under the same name comes with another build, which rebuilds"):
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(List(withoutKind))
      single = optionsOf(path, "a").copy(migrations = List(KindMigration("Single")))
      suite = optionsOf(path, "b").copy(migrations = List(KindMigration("Suite")))
      _ <- Runtime.create(single).use_
      _ <- Runtime.create(suite).use_
    yield assertEquals(query(path, "SELECT kind FROM entity_room"), List(List[Any]("Suite")))

  test("a build that boots with one more migration rebuilds"):
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(List(withoutKind))
      refused <- Runtime.create(optionsOf(path, "a")).use_.attempt
      migrated = optionsOf(path, "a").copy(migrations = List(KindMigration("Single")))
      _ <- Runtime.create(migrated).use_
    yield
      assert(refused.isLeft, refused)
      assertEquals(query(path, "SELECT kind FROM entity_room"), List(List[Any]("Single")))

  test("a boot from the tables refuses what the boot that built them refused"):
    def visit(id: String) = Event.EntityCreated(
      envelope(id),
      MarcelEntity.of[Visit].name,
      Ref(id),
      Map("roomId" -> "r1".asJson, "startsOn" -> "2026-12-27".asJson),
      Version(1)
    )
    val duplicates = List(createdRoom("r1", "r1"), visit("v1"), visit("v2"))
    List(List(withoutKind) -> "kind", duplicates -> "UNIQUENESS_VIOLATION").traverse {
      (events, reason) =>
        for
          path <- freshPath
          _ <- EventStore.appendTo(path)(events)
          boot = Runtime.create(optionsOf(path, "a")).use_.attempt
          first <- boot.map(_.left.map(_.getMessage))
          _ <- markTables(path)
          second <- boot.map(_.left.map(_.getMessage))
          isMarked <- areMarked(path)
        yield
          assert(first.left.exists(_.contains(reason)), first)
          assertEquals((second, isMarked), (first, true))
    }

  test("an event that a migration cannot read stops the boot and leaves the tables"):
    for
      path <- freshPath
      booting = optionsOf(path, "a").copy(migrations = List(LabelsRenamed))
      _ <- EventStore.appendTo(path)(List(createdRoom("e1", "r1", "label" -> "old".asJson)))
      _ <- Runtime.create(booting).use_
      _ <- markTables(path)
      _ <- EventStore.appendTo(path)(
        List(changedRoom("z1", "r1", "label" -> "a".asJson, "note" -> "b".asJson))
      )
      failed <- Runtime.create(booting).use_.attempt
      isMarked <- areMarked(path)
    yield
      assert(failed.left.exists(_.isInstanceOf[RenameFieldCollisionError]), failed)
      assertEquals(isMarked, true)

  test("another boot of the same build goes on from the tables"):
    val cron = AppCron(
      key = "nightly",
      schedule = AppCronSchedule.Every(3_600_000L),
      drafts = List(newRoom(Some("nightly")))
    )
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(List(withoutKind))
      booting = optionsOf(path, "a")
        .copy(migrations = List(KindMigration("Single")), crons = List(cron))
      first <- Runtime.create(booting).use(_.state.map(rowsInMemory))
      logged <- EventStore.readAll(path)
      _ <- markTables(path)
      second <- Runtime.create(booting).use(_.state.map(rowsInMemory))
      loggedAgain <- EventStore.readAll(path)
      isMarked <- areMarked(path)
      added <- Runtime
        .create(booting.copy(crons = List(cron, cron.copy(key = "hourly"))))
        .use(runtime =>
          runtime.append(newRoom(Some("live"))) *>
            runtime.state.map(_(MarcelEntity.of[TrackedJob].name).size)
        )
      isStillMarked <- areMarked(path)
    yield
      assertEquals(second, first)
      assertEquals(loggedAgain, logged)
      assertEquals((isMarked, isStillMarked), (true, true))
      assertEquals(added, 2)

  test("a rebuild that stopped goes on from the last rows it saved"):
    val events =
      List.tabulate(ReplayedLog.RowsPerSave + 1)(index => createdRoom(f"e$index%04d", s"r$index"))
    def setLastPayload(path: Path, payload: String): IO[Unit] =
      IO.blocking(
        Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path")) { connection =>
          Using.resource(
            connection.prepareStatement("UPDATE events SET payload = ? WHERE id = ?")
          ) { update =>
            update.setString(1, payload)
            update.setString(2, events.last.envelope.id.value)
            update.executeUpdate(): Unit
          }
        }
      )
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(events)
      lastPayload <- EventStore.readAllPayloads(path).map(_.last)
      _ <- setLastPayload(path, """{"kind":"none"}""")
      stopped <- Runtime.create(optionsOf(path, "a")).use_.attempt
      position <- IO.blocking(query(path, "SELECT cursor FROM published_position"))
      _ <- markTables(path)
      _ <- setLastPayload(path, lastPayload)
      roomCount <- Runtime.create(optionsOf(path, "a")).use(_.state.map(_(room).size))
      isMarked <- areMarked(path)
    yield
      assert(stopped.isLeft, stopped)
      assertEquals(position, List(List[Any]("e4999")))
      assertEquals((roomCount, isMarked), (events.size, true))

  test("a migration that failed once finds the rows of a removed entity at the next boot"):
    val legacy = List("l1", "l2").map(ref =>
      Event.EntityCreated(
        envelope(ref),
        EntityName("legacy"),
        Ref(ref),
        Map("text" -> s"text of $ref".asJson),
        Version(1)
      )
    )
    val removed = Event.EntityDeleted(envelope("l3"), EntityName("legacy"), Ref("l2"), Version(1))
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(legacy :+ removed)
      booting = optionsOf(path, "a").copy(migrations = List(LegacyToRooms()))
      failed <- Runtime.create(booting).use_.attempt
      _ <- markTables(path)
      _ <- Runtime.create(booting).use_
      isMarked <- areMarked(path)
    yield
      assert(failed.left.exists(_.getMessage.contains("not yet")), failed)
      assertEquals(isMarked, true)
      assertEquals(
        query(path, "SELECT note FROM entity_room"),
        List(List[Any]("text of l1"))
      )

  test("an ephemeral row that the log holds is back after a boot, without its live changes"):
    val cursor = EntityName("cursor")
    val logged = Event.EntityCreated(
      envelope("c1"),
      cursor,
      Ref("c1"),
      Map("column" -> 3.asJson),
      Version(1)
    )
    def columnOf(state: RawDb) = state(cursor)(Ref("c1"))("column")
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(List(logged))
      live <- Runtime.create(optionsOf(path, "a")).use { runtime =>
        runtime.append(EventDraft.FieldUpdated(cursor, Ref("c1"), Map("column" -> 4.asJson))) *>
          runtime.append(newRoom(None)) *> runtime.state.map(columnOf)
      }
      _ <- markTables(path)
      booted <- Runtime.create(optionsOf(path, "a")).use(_.state.map(columnOf))
      isMarked <- areMarked(path)
    yield assertEquals((live, booted, isMarked), (4.asJson, 3.asJson, true))

  test("a promoted candidate carries its tables into the canonical file"):
    for
      path <- freshPath
      _ <- Runtime.create(optionsOf(path, "a")).use(_.append(newRoom(Some("before"))))
      _ <- markTables(path)
      _ <- Runtime.create(optionsOf(path, "a"), Promotion.BySupervisor).use { candidate =>
        candidate.promote.map(result => assertEquals(result, Right(()))) *>
          candidate.append(newRoom(Some("after")))
      }
      isMarked <- areMarked(path)
    yield
      assertEquals(
        query(path, "SELECT note FROM entity_room ORDER BY note"),
        List(List[Any]("after"), List[Any]("before"))
      )
      assertEquals(isMarked, true)

  test("a table that disagrees with the log fails the close, and the next boot rebuilds it"):
    for
      path <- freshPath
      closed <- Runtime
        .create(optionsOf(path, "a"))
        .use(
          _.append(newRoom(Some("written"))) *>
            IO.blocking(execute(path, "UPDATE entity_room SET note = 'altered'"))
        )
        .attempt
      _ <- Runtime.create(optionsOf(path, "a")).use_
    yield
      assert(closed.left.exists(_.getMessage.contains("Column(room,")), closed)
      assertEquals(query(path, "SELECT note FROM entity_room"), List(List[Any]("written")))

  test("a table that cannot be compared fails the close, and the next boot rebuilds it"):
    for
      path <- freshPath
      closed <- Runtime
        .create(optionsOf(path, "a"))
        .use(
          _.append(newRoom(Some("written"))) *>
            IO.blocking(execute(path, "UPDATE entity_room SET note = x'00'"))
        )
        .attempt
      _ <- Runtime.create(optionsOf(path, "a")).use_
    yield
      assert(closed.left.exists(_.getMessage.contains("entity_room.note holds a")), closed)
      assertEquals(query(path, "SELECT note FROM entity_room"), List(List[Any]("written")))

  test("tables that differ and cannot be cleared either are reported as both"):
    for
      path <- freshPath
      closed <- Runtime
        .create(optionsOf(path, "a"))
        .use(
          _.append(newRoom(Some("written"))) *> IO.blocking {
            execute(path, "UPDATE entity_room SET note = 'altered'")
            execute(path, "ALTER TABLE published_position RENAME TO moved")
            execute(path, "CREATE VIEW published_position AS SELECT * FROM moved")
          }
        )
        .attempt
    yield closed match
      case Left(error) =>
        assert(error.getMessage.contains("Column(room,"), error)
        assert(error.getSuppressed.exists(_.getMessage.contains("DROP VIEW")), error)
      case Right(()) => fail("the tables differ from the log")

  test("a commit is refused by tables that lack an earlier one"):
    for
      path <- freshPath
      result <- EventStore.open(path).use { store =>
        for
          _ <- fillTables(store.entityTables(tables), start)
          skipped = after(start, List(createdRoom("e1", "r1")))
          attempted <- appendAndRecord(store, skipped, createdRoom("e2", "r2")).attempt
          compared <- store.entityTables(tables).compare(start)
        yield (attempted.isLeft, compared)
      }
    yield assertEquals(result, (true, Comparison.Equal))

  private val refuseRooms =
    "CREATE TRIGGER refuse BEFORE INSERT ON entity_room BEGIN SELECT RAISE(ABORT, 'refused'); END"

  test("a table that cannot be written stops the writer, and the next boot rebuilds the tables"):
    for
      path <- freshPath
      attempts <- Runtime
        .create(options(path))
        .use(runtime =>
          runtime.append(newRoom(Some("first"))) *>
            IO.blocking(execute(path, refuseRooms)) *>
            runtime.append(newRoom(Some("second"))).attempt.replicateA(2)
        )
      _ <- Runtime.create(options(path)).use_
    yield
      def refusals(error: Throwable): List[String] =
        Iterator.iterate(error)(_.getCause).takeWhile(_ != null).map(_.getMessage).toList
      attempts match
        case List(Left(first), Left(next: Runtime.WritePoisonedException)) =>
          assert(refusals(first).exists(_.contains("refused")), first)
          assert(refusals(next).exists(_.contains("refused")), next)
        case other => fail(s"expected two refused writes, got $other")
      assertEquals(
        query(path, "SELECT note FROM entity_room ORDER BY note"),
        List(List[Any]("first"), List[Any]("second"))
      )

  test("the planner has statistics for the entity tables, and none for the log"):
    for
      path <- freshPath
      _ <- EventStore.open(path).use { store =>
        val events = List(createdRoom("e1", "r1"), createdRoom("e2", "r2"))
        store.append(events) *> fillTables(store.entityTables(tables), after(start, events))
      }
    yield assertEquals(
      query(path, "SELECT DISTINCT tbl FROM sqlite_stat1 ORDER BY tbl"),
      List(List[Any]("entity_room"), List[Any]("entity_visit"))
    )

  test("the planner gets new statistics once the log has doubled, or when an index is new"):
    val analyzedRowCount = "SELECT max(CAST(stat AS INTEGER)) FROM sqlite_stat1 " +
      "WHERE tbl = 'entity_room'"
    for
      path <- freshPath
      rowCounts <- EventStore.open(path).use { store =>
        val repo = store.entityTables(tables)
        def addRooms(state: CommittedState, ids: Int*): IO[(CommittedState, List[Any])] =
          for
            next <- appendAndRecord(store, state, ids.map(id => createdRoom(s"e$id", s"r$id"))*)
            _ <- repo.addIndexes
            rowCount <- IO.blocking(query(path, analyzedRowCount).flatten)
          yield (next, rowCount)
        for
          _ <- fillTables(repo, start)
          (two, atTwo) <- addRooms(start, 1, 2)
          (three, atThree) <- addRooms(two, 3)
          (four, atFour) <- addRooms(three, 4)
          _ <- IO.blocking(execute(path, "DROP INDEX \"entity_visit.startsOn\""))
          (_, withNewIndex) <- addRooms(four, 5)
        yield List(atTwo, atThree, atFour, withNewIndex)
      }
    yield assertEquals(rowCounts, List(2, 2, 4, 5).map(List[Any](_)))

  private def execute(path: Path, sql: String): Unit =
    Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path")) { connection =>
      Using.resource(connection.createStatement())(_.execute(sql): Unit)
    }

object EntityTableRepoSpec:
  enum Kind derives EnumCodec:
    case Single, Suite

  final case class Layout(seats: Int) derives MarcelCodec

  final case class Room(
      id: RefTo[Room],
      createdAt: Instant,
      updatedAt: Instant,
      isOpen: Boolean,
      opensAt: LocalTime,
      builtOn: LocalDate,
      kind: Kind,
      price: MoneyCents["USD"],
      ratio: Double,
      note: Option[String],
      layout: Layout
  ) extends Entity[Room] derives MarcelCodec, MarcelEntity:
    def visits(using db: TypedDb[Schema]): List[Visit] = db.visits.where(_.roomId == this.id)

  @uniqueKeys("roomId", "startsOn")
  final case class Visit(
      id: RefTo[Visit],
      createdAt: Instant,
      updatedAt: Instant,
      roomId: RefTo[Room],
      startsOn: LocalDate
  ) extends Entity[Visit] derives MarcelCodec, MarcelEntity:
    def room(using db: TypedDb[Schema]): Option[Room] = roomId.resolve

  @ephemeral
  final case class Cursor(
      id: RefTo[Cursor],
      createdAt: Instant,
      updatedAt: Instant,
      column: Int
  ) extends Entity[Cursor] derives MarcelCodec, MarcelEntity

  final case class Schema(rooms: Room, visits: Visit, cursors: Cursor)

  private val roomFields: Map[String, Json] = Map(
    "isOpen" -> true.asJson,
    "opensAt" -> "10:00:00".asJson,
    "builtOn" -> "2026-12-27".asJson,
    "kind" -> "Suite".asJson,
    "price" -> 1_250.asJson,
    "ratio" -> 2.asJson,
    "layout" -> Json.obj("seats" -> 2.asJson)
  )

  private object LabelsToNotes extends Migration[Schema]:
    val date = LocalDate.of(2026, 12, 27)
    val slug = "labels_to_notes"
    override val schemaEvolutions: List[SchemaEvolution] = List(
      evolutionFor[Room].renameField("label", "note").addField("kind", Kind.Single).build
    )
    override def run(using
        db: TypedDb[Schema],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      List(
        EventDraft.FieldUpdated(
          MarcelEntity.of[Room].name,
          Ref("r2"),
          Map("note" -> "repaired".asJson)
        )
      )

  private object LabelsRenamed extends Migration[Schema]:
    val date = LocalDate.of(2026, 12, 27)
    val slug = "labels_renamed"
    override val schemaEvolutions: List[SchemaEvolution] = List(
      evolutionFor[Room].renameField("label", "note").build
    )

  private final case class Legacy(text: String) derives MarcelCodec

  /** Fails the first time it runs. */
  private final class LegacyToRooms extends Migration[Schema]:
    private val hasFailed = AtomicBoolean()
    val date = LocalDate.of(2026, 12, 27)
    val slug = "legacy_to_rooms"
    override def run(using
        db: TypedDb[Schema],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      if !hasFailed.getAndSet(true) then throw IllegalStateException("not yet")
      given EntityDef[Legacy] = EntityDef(EntityName("legacy"), Map.empty)
      db.view[Legacy]
        .all
        .map(row =>
          EventDraft.EntityCreated(
            MarcelEntity.of[Room].name,
            roomFields + ("note" -> row.text.asJson)
          )
        )

  private final class KindMigration(kind: String) extends Migration[Schema]:
    val date = LocalDate.of(2026, 12, 27)
    val slug = "add_kind"
    override val schemaEvolutions: List[SchemaEvolution] = List(
      evolutionFor[Room].addField("kind", Kind.valueOf(kind)).build
    )
