package marcel.test

import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.CommandPortRegistry
import marcel.entity.*
import marcel.evolution.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.*
import marcel.runtime.db.*
import marcel.runtime.db.EntityTableRepo.{CaughtUp, Comparison, Difference}
import marcel.server.{AppPublicUrl, FrameworkVersion}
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
import scala.concurrent.duration.*
import scala.util.Using

class EntityTableRepoSpec extends CatsEffectSuite:
  import EntityTableRepoSpec.*

  private val entities = marcel.entity.Schema.entitiesOf[Schema]
  private val defs = Runtime.entityDefsByName(entities)
  private val tables = tablesOf(entities, version = "1.0.0")
  private val room = MarcelEntity.of[Room].name

  private def tablesOf(declared: List[EntityDef[?]], version: String): EntityTables =
    EntityTables.of(declared, Nil, FrameworkVersion.parse(version))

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
        store.entityTables(tables).catchUp(start) *>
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

  test("the tables follow creates, updates and deletes, and a reopened store goes on from there"):
    for
      path <- freshPath
      state <- EventStore.open(path).use { store =>
        for
          _ <- store.entityTables(tables).catchUp(start)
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
          unrecorded = List(
            createdRoom("e5", "r3"),
            changedRoom("e6", "r3", "isOpen" -> false.asJson)
          )
          _ <- store.append(unrecorded)
        yield after(deleted, unrecorded)
      }
      reopened <- EventStore.open(path).use { store =>
        store.entityTables(tables).catchUp(state).product(store.entityTables(tables).compare(state))
      }
    yield
      assertEquals(reopened, (CaughtUp.Followed(1), Comparison.Equal))
      assertEquals(
        query(path, "SELECT id, note, isOpen FROM entity_room ORDER BY id"),
        List(List[Any]("r1", "new", 1), List[Any]("r3", null, 0))
      )

  test("another stamp rebuilds the tables, and drops the table of a removed entity"):
    for
      path <- freshPath
      caughtUp <- EventStore.open(path).use { store =>
        for
          _ <- store.entityTables(tables).catchUp(start)
          state <- appendAndRecord(store, start, createdRoom("e1", "r1"))
          newVersion = tablesOf(entities, version = "1.0.1")
          upgraded <- store.entityTables(newVersion).catchUp(state)
          roomsOnly = tablesOf(entities.filter(_.name == room), version = "1.0.1")
          reduced <- store.entityTables(roomsOnly).catchUp(state)
          compared <- store.entityTables(roomsOnly).compare(state)
        yield (upgraded, reduced, compared)
      }
    yield
      assertEquals(caughtUp, (CaughtUp.Built, CaughtUp.Built, Comparison.Equal))
      assertEquals(
        query(path, "SELECT name FROM sqlite_schema WHERE type = 'table' AND name LIKE 'entity%'"),
        List(List[Any]("entity_room"))
      )

  test("tables at a position the canonical log lacks are rebuilt"):
    val canonical = List(createdRoom("e1", "r1"))
    for
      path <- freshPath
      result <- EventStore.open(path).use { store =>
        for
          _ <- store.entityTables(tables).catchUp(start)
          _ <- appendAndRecord(store, start, createdRoom("local", "lost"))
          _ <- store.replaceAllWith(fs2.Stream.emits(canonical))
          state = after(start, canonical)
          caughtUp <- store.entityTables(tables).catchUp(state)
          compared <- store.entityTables(tables).compare(state)
        yield (caughtUp, compared)
      }
    yield assertEquals(result, (CaughtUp.Built, Comparison.Equal))

  test("a comparison names the row and the column, or the missing row"):
    for
      path <- freshPath
      differences <- EventStore.open(path).use { store =>
        for
          _ <- store.entityTables(tables).catchUp(start)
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
      EntityTable(MarcelEntity.of[Visit]).createIndexes,
      List(
        """CREATE INDEX "entity_visit.roomId+startsOn" ON "entity_visit" ("roomId", "startsOn")""",
        """CREATE INDEX "entity_visit._unique_0" ON "entity_visit" ("_unique_0")""",
        """CREATE INDEX "entity_visit.createdAt" ON "entity_visit" ("createdAt")""",
        """CREATE INDEX "entity_visit.startsOn" ON "entity_visit" ("startsOn")"""
      )
    )

  test("an entity without framework fields keeps its ref in a column of its own"):
    val raw = EntityDef[Json](EntityName("events"), Map("name" -> FieldDef.Str(required = true)))
    val table = EntityTable(raw)
    assertEquals(table.name, "entity_events")
    assertEquals(table.columns, List("_ref", "name", "_row"))
    assertEquals(
      table.row(Ref("x"), Map("name" -> "a".asJson)),
      List(
        Some(StoredScalar.Text("x")),
        Some(StoredScalar.Text("a")),
        Some(StoredScalar.Text("""{"name":"a"}"""))
      )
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
      EntityTables.nameClashes(clashing),
      List(
        "entities roomType, roomtype differ only in letter case",
        "roomType: fields URL, url differ only in letter case"
      )
    )
    assertEquals(EntityTables.nameClashes(defs.values.toList), Nil)
    val taken = EntityDef[Json](
      EntityName("seat"),
      List("_ROW", "_unique_0", "row").map(_ -> FieldDef.Str(required = false)).toMap,
      uniqueness = List(UniqueKey(List("row")))
    )
    assertEquals(
      EntityTables.nameClashes(List(taken)),
      List(
        "seat: field _ROW has the name of a column the framework adds",
        "seat: field _unique_0 has the name of a column the framework adds"
      )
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

  test("an edited migration under the same name is found at the next local boot"):
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(
        List(
          Event.EntityCreated(envelope("r1"), room, Ref("r1"), roomFields - "kind", Version(1))
        )
      )
      _ <- Runtime.create(options(path).copy(migrations = List(KindMigration("Single")))).use_
      _ <- Runtime.create(options(path).copy(migrations = List(KindMigration("Suite")))).use_
    yield assertEquals(query(path, "SELECT kind FROM entity_room"), List(List[Any]("Suite")))

  test("a promoted candidate carries its tables into the canonical file"):
    for
      path <- freshPath
      _ <- Runtime.create(options(path)).use(_.append(newRoom(Some("before"))))
      _ <- Runtime.create(options(path), Promotion.BySupervisor).use { candidate =>
        candidate.promote.map(result => assertEquals(result, Right(()))) *>
          candidate.append(newRoom(Some("after")))
      }
    yield assertEquals(
      query(path, "SELECT note FROM entity_room ORDER BY note"),
      List(List[Any]("after"), List[Any]("before"))
    )

  test("a runtime with a local log fails on close when a table disagrees with its state"):
    for
      path <- freshPath
      closed <- Runtime
        .create(options(path))
        .use(
          _.append(newRoom(Some("written"))) *>
            IO.blocking(execute(path, "UPDATE entity_room SET note = 'altered'"))
        )
        .attempt
    yield assert(closed.left.exists(_.getMessage.contains("Column(room,")), closed)

  test("a commit is refused by tables that lack an earlier one"):
    for
      path <- freshPath
      result <- EventStore.open(path).use { store =>
        for
          _ <- store.entityTables(tables).catchUp(start)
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
        store.append(events) *> store.entityTables(tables).catchUp(after(start, events))
      }
    yield assertEquals(
      query(path, "SELECT DISTINCT tbl FROM sqlite_stat1"),
      List(List[Any]("entity_room"))
    )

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

  private final class KindMigration(kind: String) extends Migration[Schema]:
    val date = LocalDate.of(2026, 12, 27)
    val slug = "add_kind"
    override val schemaEvolutions: List[SchemaEvolution] = List(
      evolutionFor[Room].addField("kind", Kind.valueOf(kind)).build
    )
