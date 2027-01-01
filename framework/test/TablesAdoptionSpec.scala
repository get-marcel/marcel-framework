package marcel.test

import marcel.codec.*
import marcel.codec.Codecs.given
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.read.*
import marcel.rules.InvariantSet
import marcel.runtime.*
import marcel.runtime.ReplayedLog.{RebuildReason, Start}
import marcel.runtime.db.*
import marcel.runtime.db.EntityTableRepo.{Comparison, Unusable}
import marcel.runtime.db.TablesUpdate.Obstacle
import marcel.runtime.store.*
import marcel.write.Projection

import cats.effect.IO
import cats.syntax.all.*
import fs2.Stream
import io.circe.{Decoder, Json}
import io.circe.syntax.*
import munit.CatsEffectSuite

import java.nio.file.{Files, Path}
import java.sql.DriverManager
import java.time.{Instant, LocalDate}
import scala.util.{Success, Try, Using}

/** Tables that one version of an app left, opened by the next version. */
class TablesAdoptionSpec extends CatsEffectSuite:
  import TablesAdoptionSpec.*

  private val note = EntityName("note")

  private final case class Release(
      entities: List[EntityDef[?]],
      migrations: List[Migration[?]] = Nil,
      invariants: InvariantSet = InvariantSet.empty,
      build: String = "first",
      rows: String = "rows",
      editedClasses: Set[Class[?]] = Set.empty
  ):
    private val classes = AppCode.reachedFrom(
      EntityTables.codeRoots(entities, migrations, invariants),
      getClass.getClassLoader
    )
    val registry: MigrationRegistry = MigrationRegistry.fromMigrations(migrations)
    val defs: Map[EntityName, EntityDef[?]] = Runtime.entityDefsByName(entities)
    val tables: EntityTables = EntityTables.of(
      entities,
      migrations,
      invariants,
      Right(
        TestBuild(build, rows)
          .copy(code = classes ++ editedClasses.map(_ -> Digest.of[Digest.Code](build)))
      )
    )

  private val before = MarcelEntity.of[Before.Note]
  private val after = MarcelEntity.of[After.Note]
  private val tag = MarcelEntity.of[Tag]
  private val first = Release(List(before))

  private def created(id: String, entity: EntityName, fields: (String, Json)*): Event =
    Event.EntityCreated(envelope(id), entity, Ref(id), fields.toMap, Version(1))

  private def changed(id: String, ref: String, fields: (String, Json)*): Event =
    Event.FieldUpdated(envelope(id), note, Ref(ref), fields.toMap, Version(1), None)

  private def envelope(id: String): EventEnvelope =
    EventEnvelope(EventId(id), Instant.ofEpochMilli(1_000L), TxnId(s"txn-$id"), None)

  private val notes = List(
    created("n1", note, "title" -> "one".asJson, "color" -> "red".asJson),
    created("n2", note, "title" -> "two".asJson, "color" -> "blue".asJson),
    changed("n3", "n1", "title" -> "changed".asJson),
    Event.EntityDeleted(envelope("n4"), note, Ref("n2"), Version(1)),
    created("n5", note, "title" -> "five".asJson, "color" -> "red".asJson)
  )

  private val freshPath: IO[Path] = IO(Files.createTempFile("tables-adoption-", ".db"))

  private def bootLikeReplay(path: Path, release: Release): IO[Start] =
    EventStore.open(path).use { store =>
      val repo = store.entityTables(release.tables)
      for
        replayed <- ReplayedLog.intoTables(
          release.defs,
          release.registry,
          store,
          repo,
          StoredEntities(release.tables, store.tableReads)
        )
        expected <- ReplayedLog
          .inMemoryAt(replayed.state.cursor, release.defs, release.registry, store)
        compared <- repo.compare(expected)
      yield
        assertEquals(compared, Comparison.Equal)
        replayed.start
    }

  private def startAfter(
      previous: Release,
      next: Release,
      events: List[Event] = notes,
      later: List[Event] = Nil
  ): IO[Start] =
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(events)
      _ <- bootLikeReplay(path, previous)
      _ <- EventStore.appendTo(path)(later)
      start <- bootLikeReplay(path, next)
      again <- bootLikeReplay(path, next)
    yield
      assertEquals(again, Start.AtTables((events ++ later).last.envelope.id))
      start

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

  private def adopted(changed: EntityName*): Start =
    Start.AtAdoptedTables(EventId("n5"), changed.toList)

  private def rebuilt(obstacle: Obstacle): Start =
    Start.AtLogStart(RebuildReason.Unusable(Unusable.CannotAdopt(obstacle)))

  test("another build with the same entity code goes on from the tables"):
    startAfter(first, first.copy(build = "second"))
      .map(assertEquals(_, Start.AtTables(EventId("n5"))))

  test("a framework that stores other rows rebuilds the tables"):
    startAfter(first, first.copy(rows = "others"))
      .map(assertEquals(_, rebuilt(Obstacle.OtherStoredSamples)))

  test("a new schema evolution reshapes the stored rows, and then the events since"):
    val next = Release(List(after), List(NotesToAfter), build = "second")
    val later = List(
      changed("n6", "n5", "title" -> "later".asJson),
      created("n7", note, "title" -> "seven".asJson, "color" -> "green".asJson)
    )
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(notes)
      _ <- bootLikeReplay(path, first)
      _ <- EventStore.appendTo(path)(later)
      start <- bootLikeReplay(path, next)
    yield
      assertEquals(start, adopted(note))
      assertEquals(
        query(path, "SELECT id, title, stars, pinned FROM entity_note ORDER BY id"),
        List(
          List[Any]("n1", "changed", 3, null),
          List[Any]("n5", "later", 3, null),
          List[Any]("n7", "seven", 3, null)
        )
      )
      assertEquals(
        query(path, "SELECT name FROM sqlite_schema WHERE name LIKE 'replaced%'"),
        Nil
      )

  test("a renamed field rebuilds the tables, and fails on a collision that no row shows"):
    val next = Release(List(MarcelEntity.of[Renamed.Note]), List(TitleToText), build = "second")
    val rename = TablesStamp.Step.RenameField("title", "text")
    val collides = List(
      created("n1", note, "title" -> "one".asJson, "text" -> "other".asJson),
      Event.EntityDeleted(envelope("n2"), note, Ref("n1"), Version(1))
    )
    startAfter(first, next)
      .map(assertEquals(_, rebuilt(Obstacle.EvolutionOfEvents(note, rename)))) *>
      startAfter(first, next, collides).intercept[RenameFieldCollisionError]

  test("rows past one batch are all reshaped"):
    val many = List.tabulate(10_001)(index =>
      created(f"m$index%05d", note, "title" -> s"$index".asJson, "color" -> "red".asJson)
    )
    val next = Release(List(after), List(NotesToAfter), build = "second")
    startAfter(first, next, many)
      .map(assertEquals(_, Start.AtAdoptedTables(EventId("m10000"), List(note))))

  private def byLength(offset: Int): InvariantSet = TestInvariants.grouping(
    before,
    RowGrouping.Measured(
      note,
      row =>
        row
          .get("title")
          .flatMap(_.asString)
          .map(title => RowMembership((title.length + offset).asJson, Some(1L)))
    )
  )

  test("a grouping of another build is computed again, for its entity alone"):
    val both = Release(List(before, tag), invariants = byLength(0))
    val edited = both.copy(invariants = byLength(10), build = "second")
    val ungrouped = both.copy(invariants = InvariantSet.empty, build = "second")
    val events = created("t1", tag.name, "label" -> "home".asJson) :: notes
    List(edited, ungrouped)
      .traverse(startAfter(both, _, events))
      .map(assertEquals(_, List.fill(2)(adopted(note))))

  test("a build that leaves the code of the groupings alone uses the tables as they are"):
    startAfter(shelved, shelved.copy(build = "second"), loaves)
      .map(assertEquals(_, Start.AtTables(EventId("l2"))))

  test("another set of invariants that one object declares has its own groups"):
    startAfter(shelved, shelved.copy(invariants = bakery.ShelfLimits.byName), loaves)
      .map(assertEquals(_, Start.AtAdoptedTables(EventId("l2"), List(loaf.name))))

  private val loaf = MarcelEntity.of[bakery.Loaf]
  private val shelved = Release(List(loaf), invariants = bakery.ShelfLimits.byShelf)
  private val loaves = List("l1" -> "rye", "l2" -> "oat").map((id, name) =>
    created(
      id,
      loaf.name,
      "id" -> id.asJson,
      "createdAt" -> 1_000L.asJson,
      "updatedAt" -> 1_000L.asJson,
      "name" -> name.asJson,
      "price" -> 100.asJson,
      "email" -> Json.Null,
      "bakedOn" -> "2026-12-01".asJson,
      "shelf" -> "Counter".asJson
    )
  )

  test("an entity comes and goes without the log while it has no rows"):
    val both = Release(List(before, tag), build = "second")
    val tagged = notes.prepended(created("t1", tag.name, "label" -> "home".asJson))
    List(
      startAfter(first, both),
      startAfter(both, first),
      startAfter(first, both, tagged),
      startAfter(both, first, tagged)
    ).sequence.map(
      assertEquals(
        _,
        List(
          adopted(),
          adopted(),
          rebuilt(Obstacle.MovedRows(tag.name)),
          rebuilt(Obstacle.MovedRows(tag.name))
        )
      )
    )

  test("an adoption that adds no index leaves the planner its statistics"):
    val both = Release(List(before, tag), build = "second")
    val later = created("n6", note, "title" -> "six".asJson, "color" -> "red".asJson)
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(notes)
      _ <- bootLikeReplay(path, both)
      _ <- EventStore.appendTo(path)(List(later))
      start <- bootLikeReplay(path, first)
    yield
      assertEquals(start, adopted())
      assertEquals(
        query(
          path,
          "SELECT max(CAST(stat AS INTEGER)), (SELECT count(*) FROM entity_note) " +
            "FROM sqlite_stat1 WHERE tbl = 'entity_note'"
        ),
        List(List[Any](2, 3))
      )

  test("events of deleted rows still decide which evolutions an entity without a table can gain"):
    def withTagSteps(release: Release, steps: SchemaEvolutionStep*) =
      release.copy(migrations = List(HandWritten(1, SchemaEvolution(tag.name, steps.toList))))
    val both = Release(List(before, tag), build = "second")
    val renames = SchemaEvolutionStep.RenameField("label", "text")
    val removes = SchemaEvolutionStep.RemoveField("label")
    val deletedTag = List(
      created("t1", tag.name, "label" -> "home".asJson),
      Event.EntityDeleted(envelope("t2"), tag.name, Ref("t1"), Version(1))
    ) ++ notes
    val needsEvents =
      rebuilt(Obstacle.EvolutionOfEvents(tag.name, TablesStamp.Step.RenameField("label", "text")))
    List(
      startAfter(first, withTagSteps(both, renames), deletedTag),
      startAfter(first, withTagSteps(first, renames), deletedTag),
      startAfter(withTagSteps(both, removes, renames), withTagSteps(first, renames), deletedTag),
      startAfter(withTagSteps(both, renames), first, deletedTag),
      startAfter(first, withTagSteps(both, addsWeight, removes), deletedTag)
    ).sequence
      .map(assertEquals(_, List.fill(3)(needsEvents) ++ List.fill(2)(adopted())))

  test("rows without a table stay only while a replay makes the same ones"):
    val ephemeral = Release(
      List(
        before,
        EntityDef[Json](
          tag.name,
          tag.fields,
          frameworkFields = tag.frameworkFields,
          ephemeral = true
        )
      ),
      build = "second"
    )
    val evolved =
      first.copy(migrations = List(HandWritten(1, SchemaEvolution(tag.name, List(addsWeight)))))
    val tagged = notes.prepended(created("t1", tag.name, "label" -> "home".asJson))
    List(
      startAfter(first, ephemeral),
      startAfter(first, evolved),
      startAfter(first, ephemeral, tagged),
      startAfter(first, evolved, tagged),
      startAfter(ephemeral, ephemeral.copy(build = "third"), tagged)
    ).sequence.map(
      assertEquals(
        _,
        List(
          adopted(),
          adopted(),
          rebuilt(Obstacle.RowsWithoutTable(tag.name)),
          rebuilt(Obstacle.RowsWithoutTable(tag.name)),
          Start.AtTables(EventId("n5"))
        )
      )
    )

  test("an evolution of an entity with keys beside its table rebuilds the tables"):
    val users = Release(List(before, MarcelEntity.of[User]))
    val user = MarcelEntity.of[User].name
    val evolved =
      users.copy(migrations = List(HandWritten(1, SchemaEvolution(user, List(addsWeight)))))
    startAfter(users, evolved).map(assertEquals(_, rebuilt(Obstacle.RowsWithKeys(user))))

  private def notesMigration(day: Int)(steps: SchemaEvolutionStep*): Migration[?] =
    HandWritten(day, SchemaEvolution(note, steps.toList))

  private val addsWeight = SchemaEvolutionStep.AddField("weight", 1.asJson)
  private val addsPlace = SchemaEvolutionStep.AddField("place", "home".asJson)

  test("evolutions whose result depends on each event rebuild the tables"):
    val custom = SchemaEvolutionStep.Custom(identity)
    val transform = SchemaEvolutionStep.TransformField("title", identity)
    val addsExisting = SchemaEvolutionStep.AddField("color", "none".asJson)
    val renamesOver = SchemaEvolutionStep.RenameField("title", "color")
    val removesId = SchemaEvolutionStep.RemoveField("id")
    def obstacle(step: SchemaEvolutionStep) =
      Obstacle.EvolutionOfEvents(note, TablesStamp.Step.of(step, Digest.of("first")))
    List(custom, transform, addsExisting, removesId)
      .traverse(step =>
        startAfter(first, first.copy(migrations = List(notesMigration(1)(step))))
          .map(assertEquals(_, rebuilt(obstacle(step))))
      ) *>
      startAfter(
        first,
        first.copy(migrations = List(notesMigration(1)(renamesOver))),
        // Each event has one of the two fields, so a replay finds no collision.
        List(
          created("n1", note, "color" -> "red".asJson),
          changed("n5", "n1", "title" -> "one".asJson)
        )
      ).map(assertEquals(_, rebuilt(obstacle(renamesOver))))

  test("an evolution that was edited, removed or preceded by a new one rebuilds the tables"):
    val shipped = first.copy(migrations = List(notesMigration(2)(addsWeight)))
    val removesColor = SchemaEvolutionStep.RemoveField("color")
    val heavier = SchemaEvolutionStep.AddField("weight", 2.asJson)
    val writtenOtherwise = SchemaEvolutionStep.AddField("weight", 1.0.asJson)
    List(
      List(notesMigration(2)(heavier)),
      List(notesMigration(2)(writtenOtherwise)),
      Nil,
      List(notesMigration(1)(removesColor), notesMigration(2)(addsWeight))
    ).traverse(migrations => startAfter(shipped, shipped.copy(migrations = migrations)))
      .map(assertEquals(_, List.fill(4)(rebuilt(Obstacle.EditedEvolution(note)))))

  test("an old evolution with code keeps the tables only while that code is the same"):
    def withPlace(shipped: Release) =
      shipped.copy(migrations = shipped.migrations :+ notesMigration(30)(addsPlace))
    val custom = SchemaEvolutionStep.Custom(_.updated("weight", 1.asJson))
    val inInstance = first.copy(migrations = List(notesMigration(1)(custom)))
    val inObject = first.copy(migrations = List(TitlesInCapitals))
    val otherCode = rebuilt(Obstacle.OtherEvolutionCode(note))
    List(
      startAfter(inInstance, withPlace(inInstance)),
      startAfter(inInstance, withPlace(inInstance).copy(build = "second")),
      startAfter(inObject, withPlace(inObject).copy(build = "second")),
      startAfter(
        inObject,
        withPlace(inObject)
          .copy(build = "second", editedClasses = Set(TitlesInCapitals.getClass))
      )
    ).sequence.map(assertEquals(_, List(adopted(note), otherCode, adopted(note), otherCode)))

  private def withDefault(default: Option[Double]): Release =
    val size = FieldDef.Num(required = false, NumberKind.Decimal, default)
    Release(List(EntityDef[Json](note, Map("size" -> size))))

  test("a new field's default reaches the stored rows, and another default rebuilds them"):
    val sized = notes :+ created("n6", note, "size" -> 3.asJson)
    List(
      startAfter(Release(List(EntityDef[Json](note, Map.empty))), withDefault(Some(1.0))),
      startAfter(Release(List(EntityDef[Json](note, Map.empty))), withDefault(Some(1.0)), sized),
      startAfter(withDefault(None), withDefault(Some(1.0)), sized.takeRight(1)),
      startAfter(withDefault(None), withDefault(Some(1.0))),
      startAfter(withDefault(Some(1.0)), withDefault(Some(2.0))),
      startAfter(withDefault(Some(1.0)), withDefault(None))
    ).sequence.map(
      assertEquals(
        _,
        List(
          adopted(note),
          rebuilt(Obstacle.EarlierValues(note)),
          Start.AtAdoptedTables(EventId("n6"), List(note)),
          rebuilt(Obstacle.OtherDefaults(note)),
          rebuilt(Obstacle.OtherDefaults(note)),
          rebuilt(Obstacle.OtherDefaults(note))
        )
      )
    )

  private def raw(fields: (String, FieldDef)*): EntityDef[Json] =
    EntityDef[Json](note, fields.toMap)

  private val text = FieldDef.Str(required = false)

  test("new fields only add columns, and rows that already hold their defaults stay untouched"):
    val quoted = "it's new"
    val previous = Release(List(raw("title" -> text)))
    val next = Release(
      List(
        raw(
          "title" -> text,
          "label" -> FieldDef.Str(required = false, Some(quoted)),
          "size" -> FieldDef.Num(required = false, NumberKind.Decimal),
          "weight" -> FieldDef.Num(required = false, NumberKind.Decimal)
        )
      ),
      List(notesMigration(1)(addsWeight))
    )
    val refuseWrites = "CREATE TRIGGER refuse_writes BEFORE INSERT ON entity_note " +
      "BEGIN SELECT RAISE(ABORT, 'refused'); END"
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(notes)
      _ <- bootLikeReplay(path, previous)
      _ <- IO.blocking(execute(path, refuseWrites))
      start <- bootLikeReplay(path, next)
    yield
      assertEquals(start, adopted(note))
      assertEquals(
        query(path, "SELECT title, label, size, weight FROM entity_note ORDER BY title"),
        List(List[Any]("changed", quoted, null, 1.0), List[Any]("five", quoted, null, 1.0))
      )

  test("a removed field or another type moves the rows to a new table"):
    val previous = Release(List(raw("title" -> text, "color" -> text)))
    List(
      raw("title" -> text),
      raw("title" -> text, "color" -> FieldDef.Json(required = false))
    ).traverse(next => startAfter(previous, Release(List(next))))
      .map(assertEquals(_, List.fill(2)(adopted(note))))

  test("a new field that an event or an applied evolution may have written rebuilds the tables"):
    val titled = Release(List(raw("title" -> text)))
    val both = List(raw("title" -> text, "color" -> text))
    val weighed = titled.copy(migrations = List(notesMigration(1)(addsWeight)))
    val withWeight = raw("title" -> text, "weight" -> FieldDef.Num(false, NumberKind.Decimal))
    List(
      startAfter(titled, titled.copy(entities = both)),
      startAfter(weighed, weighed.copy(entities = List(withWeight)))
    ).sequence.map(assertEquals(_, List.fill(2)(rebuilt(Obstacle.EarlierValues(note)))))

  test("a value that the log writes otherwise than its column is read again from the log"):
    given Decoder[Json] = Decoder.decodeJson.map(json =>
      json.mapObject(_.mapValues(value => value.asString.fold(value)(_.trim.asJson)))
    )
    def trimmed(others: (String, FieldDef)*) =
      Release(List(EntityDef[Json](note, (others :+ ("title" -> text)).toMap)))
    val next = trimmed("size" -> FieldDef.Num(required = false, NumberKind.Decimal))
    val padded = created("n1", note, "title" -> " one".asJson)
    val plain = created("n5", note, "title" -> "one".asJson)
    List(
      startAfter(trimmed(), next, List(plain)),
      startAfter(trimmed(), next, List(padded, plain)),
      startAfter(trimmed(), next, List(padded, changed("n5", "n1", "size" -> Json.Null)))
    ).sequence.map(
      assertEquals(
        _,
        List(
          adopted(note),
          rebuilt(Obstacle.RestatedRows(note)),
          rebuilt(Obstacle.RestatedRows(note))
        )
      )
    )

  test("a row without a value for a field that is now required is read again from the log"):
    val optional = Release(List(MarcelEntity.of[Optional.Note]))
    val required = Release(List(MarcelEntity.of[Required.Note]), build = "second")
    val whole = created("n1", note, "size" -> 1.5.asJson, "body" -> "one".asJson)
    val incomplete = List(
      created("n2", note, "body" -> "two".asJson),
      created("n2", note, "body" -> "two".asJson, "size" -> Json.Null),
      created("n2", note, "size" -> 2.5.asJson)
    )
    startAfter(optional, required, List(whole))
      .map(assertEquals(_, Start.AtAdoptedTables(EventId("n1"), List(note)))) *>
      incomplete
        .traverse(event => startAfter(optional, required, List(whole, event)))
        .map(assertEquals(_, List.fill(3)(rebuilt(Obstacle.IncompleteRows(note)))))

  test("a row that no longer decodes is read again from the log, and one that never did is not"):
    val size = FieldDef.Num(required = false, NumberKind.Decimal)
    val colored = raw("title" -> text, "color" -> text)
    val typed = EntityDef[Before.Note](note, colored.fields)
    val sized = EntityDef[Before.Note](
      note,
      before.fields.updated("size", size),
      frameworkFields = before.frameworkFields
    )
    val uncolored = List(created("n5", note, "title" -> "one".asJson))
    List(
      startAfter(Release(List(colored)), Release(List(typed), build = "second"), uncolored),
      startAfter(first, Release(List(sized), build = "second"), uncolored)
    ).sequence.map(assertEquals(_, List(rebuilt(Obstacle.IncompleteRows(note)), adopted(note))))

  test("an adopted row is always the one that a replay gives"):
    val random = scala.util.Random(752L)
    val fields = Vector("a", "b", "c", "d")
    def oneOf[A](options: A*): A = options(random.nextInt(options.size))
    def field = oneOf(fields*)
    def values = List.fill(random.nextInt(4))(field -> random.nextInt(3).asJson).toMap
    def step = oneOf(
      SchemaEvolutionStep.AddField(field, random.nextInt(3).asJson),
      SchemaEvolutionStep.RemoveField(field),
      SchemaEvolutionStep.RenameField(field, field)
    )
    def migrations(days: Range) =
      days.toList.map(day => notesMigration(day)(List.fill(1 + random.nextInt(2))(step)*))
    def definition = EntityDef[Json](
      note,
      fields
        .filter(_ => random.nextBoolean())
        .map(_ -> FieldDef.Num(false, NumberKind.Decimal, oneOf(None, Some(1.0), Some(2.0))))
        .toMap
    )
    val outcomes = List.fill(20_000) {
      val shipped = migrations(1 to random.nextInt(3))
      val previous = Release(List(definition), shipped)
      val next = Release(
        List(if random.nextBoolean() then previous.entities.head else definition),
        shipped ++ migrations(10 until 10 + random.nextInt(3))
      )
      def version = Version(1 + random.nextInt(4))
      def life = Event.EntityCreated(envelope("n1"), note, Ref("n1"), values, version) ::
        List.fill(random.nextInt(4))(
          Event.FieldUpdated(envelope("n1"), note, Ref("n1"), values, version, None)
        )
      def earlierLife = life :+ Event.EntityDeleted(envelope("n1"), note, Ref("n1"), version)
      val events = (if random.nextBoolean() then earlierLife else Nil) ::: life
      def rowOf(release: Release) =
        Try(Projection.projectAll(events, release.defs, release.registry)(note)(Ref("n1")))
      for
        replayed <- rowOf(previous).toOption
        stored = previous.tables.tableOf(note).get.row(Ref("n1"), replayed)
        update <- next.tables.updateFrom(stampOf(previous)).toOption
        change <- update.changes.headOption
        if !change.newestVersion.exists(newest => events.exists(versionOf(_) > newest.value))
        if !change.addedFields.exists(events.flatMap(fieldsOf).contains)
        record = recordIn(previous.tables.tableOf(note).get, stored)
        adopted <- change.adopted(Ref("n1"), record, isWhole = false).toOption
      yield assertEquals(
        Success(adopted),
        rowOf(next).map(change.table.row(Ref("n1"), _)),
        (events, previous.migrations, next.migrations)
      )
    }
    assert(outcomes.flatten.sizeIs > 400, outcomes.flatten.size)

  private def recordIn(table: EntityTable, row: EntityTable.Row): EntityInstance =
    val values = table.columns.zip(row.values).toMap
    table.record.instanceOf(Ref("n1"), table.record.names.map(values))

  private def fieldsOf(event: Event): Set[String] = event match
    case Event.EntityCreated(_, _, _, data, _) => data.keySet
    case Event.FieldUpdated(_, _, _, data, _, _) => data.keySet
    case _ => Set.empty

  private def versionOf(event: Event): Int = event match
    case Event.EntityCreated(_, _, _, _, version) => version.value
    case Event.FieldUpdated(_, _, _, _, version, _) => version.value
    case Event.EntityDeleted(_, _, _, version) => version.value
    case other => fail(s"no entity event: $other")

  test("an event of a later version than the stored rows rebuilds the tables"):
    val next = first.copy(migrations = List(notesMigration(1)(addsWeight)))
    def ofVersion(id: String, entity: EntityName, version: Int) =
      Event.EntityCreated(
        envelope(id),
        entity,
        Ref(id),
        Map("title" -> id.asJson),
        Version(version)
      )
    val stored = List(ofVersion("n1", note, 1))
    val both = first.copy(entities = List(before, tag))
    val bothNext = next.copy(entities = both.entities)
    List(
      startAfter(first, next, stored),
      startAfter(first, next, stored, later = List(ofVersion("n2", note, 2))),
      startAfter(both, bothNext, stored :+ ofVersion("t1", tag.name, 2)),
      startAfter(first, next, stored :+ ofVersion("n2", note, 2)),
      startAfter(
        first,
        next,
        List(
          ofVersion("n1", note, 2),
          Event.EntityDeleted(envelope("n2"), note, Ref("n1"), Version(1))
        )
      ),
      startAfter(
        next,
        next.copy(migrations = next.migrations :+ notesMigration(2)(addsPlace)),
        stored :+ ofVersion("n2", note, 2)
      )
    ).sequence.map(
      assertEquals(
        _,
        List(
          Start.AtAdoptedTables(EventId("n1"), List(note)),
          Start.AtAdoptedTables(EventId("n1"), List(note)),
          Start.AtAdoptedTables(EventId("t1"), List(note)),
          rebuilt(Obstacle.LaterEvents(note)),
          rebuilt(Obstacle.LaterEvents(note)),
          Start.AtAdoptedTables(EventId("n2"), List(note))
        )
      )
    )

  test("an event whose version cannot be read keeps the tables from being adopted"):
    val next = first.copy(migrations = List(notesMigration(1)(addsWeight)))
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(notes)
      _ <- bootLikeReplay(path, first)
      _ <- IO.blocking(
        Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path"))(connection =>
          Using.resource(EventBlockRepo(connection)) { log =>
            log.truncateAfter(4L)
            log.append(List(notes.last.asJson.deepMerge(Json.obj("version" -> "one".asJson))))
          }
        )
      )
      adoption <- EventStore.open(path).use(_.entityTables(next.tables).adoption)
    yield adoption match
      case Left(Unusable.Unreadable(error)) =>
        assert(error.getMessage.startsWith("event 5 cannot be read"), error)
      case other => fail(s"expected unreadable tables, got $other")

  test("tables at an event that the log lacks are not gone through"):
    val next = first.copy(migrations = List(notesMigration(1)(addsWeight)))
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(notes)
      _ <- bootLikeReplay(path, first)
      _ <- EventStore.open(path).use(_.replaceAfter(0L, Stream.emits(notes.init)))
      _ <- IO.blocking(execute(path, refuse))
      start <- bootLikeReplay(path, next)
    yield assertEquals(start, Start.AtLogStart(RebuildReason.NotInLog(EventId("n5"))))

  private val refuse = "CREATE TRIGGER refuse BEFORE INSERT ON entity_note WHEN NEW.id = 'n5' " +
    "BEGIN SELECT RAISE(ABORT, 'refused'); END"

  private def stampOf(release: Release): TablesStamp =
    release.tables.stamp.fold(cause => fail(s"no stamp: $cause"), identity)

  test("rows are all kept when a field has the name of SQLite's own row number"):
    val byTitle = RowGrouping.Measured(
      note,
      row => row.get("title").map(title => RowMembership(title, Some(1L)))
    )
    val numbered = FieldDef.Num(required = false, NumberKind.Integer)
    val named = FieldDef.Str(required = false)
    val starts = for
      field <- List("rowId", "oid", "_ROWID_")
      (kind, values) <- List(
        numbered -> List(Some(7.asJson), None, Some(0.asJson)),
        named -> List(Some("b".asJson), None, Some("a".asJson))
      )
      previous = Release(
        List(EntityDef[Json](note, Map("title" -> FieldDef.Str(true), field -> kind)))
      )
      sameShape = previous.copy(migrations = List(notesMigration(1)(addsWeight)))
      otherShape = previous.copy(
        invariants = TestInvariants.grouping(previous.entities.head, byTitle)
      )
      next <- List(sameShape, otherShape)
    yield
      val events = values.zipWithIndex.map((value, index) =>
        created(
          s"n${index + 1}",
          note,
          ("title" -> "a title".asJson) :: value.map(field -> _).toList*
        )
      )
      startAfter(previous, next, events)
        .map(assertEquals(_, Start.AtAdoptedTables(EventId("n3"), List(note))))
    starts.sequence_

  test("a boot that stopped while it adopted the tables is followed by a rebuild"):
    val grouped = first.copy(invariants = byLength(0))
    val next = grouped.copy(invariants = byLength(10), build = "second")
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(notes)
      _ <- bootLikeReplay(path, grouped)
      _ <- IO.blocking(execute(path, refuse))
      stopped <- EventStore
        .open(path)
        .use { store =>
          val repo = store.entityTables(next.tables)
          repo.adoption.flatMap(_.flatTraverse(repo.adopt))
        }
      position <- IO.blocking(query(path, "SELECT * FROM published_position"))
      start <- bootLikeReplay(path, next)
    yield
      assert(stopped.left.exists(_.toString.contains("refused")), stopped)
      assertEquals(position, Nil)
      assertEquals(start, Start.AtLogStart(RebuildReason.Unusable(Unusable.Missing)))

  private def execute(path: Path, sql: String): Unit =
    Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path")) { connection =>
      Using.resource(connection.createStatement())(_.execute(sql): Unit)
    }

object TablesAdoptionSpec:
  object Before:
    final case class Note(
        id: RefTo[Note],
        createdAt: Instant,
        updatedAt: Instant,
        title: String,
        color: String
    ) extends Entity[Note] derives MarcelCodec, MarcelEntity

  object After:
    @uniqueKeysNormalized("title")
    final case class Note(
        id: RefTo[Note],
        createdAt: Instant,
        updatedAt: Instant,
        title: String,
        stars: Int,
        pinned: Option[Boolean]
    ) extends Entity[Note] derives MarcelCodec, MarcelEntity

  object Optional:
    final case class Note(
        id: RefTo[Note],
        createdAt: Instant,
        updatedAt: Instant,
        size: Option[Double],
        body: Option[Json]
    ) extends Entity[Note] derives MarcelCodec, MarcelEntity

  object Required:
    final case class Note(
        id: RefTo[Note],
        createdAt: Instant,
        updatedAt: Instant,
        size: Double,
        body: Json
    ) extends Entity[Note] derives MarcelCodec, MarcelEntity

  object Renamed:
    final case class Note(
        id: RefTo[Note],
        createdAt: Instant,
        updatedAt: Instant,
        text: String,
        color: String
    ) extends Entity[Note] derives MarcelCodec, MarcelEntity

  final case class Tag(id: RefTo[Tag], createdAt: Instant, updatedAt: Instant, label: String)
      extends Entity[Tag] derives MarcelCodec, MarcelEntity

  private object NotesToAfter extends Migration[Any]:
    val date = LocalDate.of(2026, 12, 28)
    val slug = "notes_to_after"
    override val schemaEvolutions: List[SchemaEvolution] = List(
      evolutionFor[After.Note]
        .removeField("color")
        .addField("stars", 3)
        .build
    )

  private object TitleToText extends Migration[Any]:
    val date = LocalDate.of(2026, 12, 28)
    val slug = "title_to_text"
    override val schemaEvolutions: List[SchemaEvolution] =
      List(evolutionFor[Renamed.Note].renameField("title", "text").build)

  private object TitlesInCapitals extends Migration[Any]:
    val date = LocalDate.of(2026, 12, 1)
    val slug = "titles_in_capitals"
    override val schemaEvolutions: List[SchemaEvolution] =
      List(evolutionFor[Before.Note].transformField[String]("title", _.toUpperCase).build)

  private final class HandWritten(day: Int, evolution: SchemaEvolution) extends Migration[Any]:
    val date = LocalDate.of(2026, 12, day)
    val slug = "hand_written"
    override val schemaEvolutions: List[SchemaEvolution] = List(evolution)
