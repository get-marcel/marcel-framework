package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.ReplayedLog.{RebuildReason, Start}
import marcel.runtime.db.*
import marcel.runtime.db.EntityTableRepo.{Comparison, Unusable}
import marcel.runtime.db.TablesUpdate.Obstacle
import marcel.runtime.store.*
import marcel.write.Projection

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import munit.CatsEffectSuite

import java.nio.file.{Files, Path}
import java.sql.DriverManager
import java.time.{Instant, LocalDate}
import scala.util.{Success, Try, Using}

/** Tables that one version of an app's code left, opened by the next version. */
class TablesAdoptionSpec extends CatsEffectSuite:
  import TablesAdoptionSpec.*

  private val note = EntityName("note")

  private final case class Release(
      entities: List[EntityDef[?]],
      migrations: List[Migration[?]] = Nil,
      groupings: List[RowGrouping[?]] = Nil,
      groupingsDefinedIn: Option[Class[?]] = None,
      build: String = "first",
      libraries: String = "libraries"
  ):
    val registry: MigrationRegistry = MigrationRegistry.fromMigrations(migrations)
    val defs: Map[EntityName, EntityDef[?]] = Runtime.entityDefsByName(entities)
    val tables: EntityTables = EntityTables.of(
      entities,
      migrations,
      groupings,
      Right(BuildFingerprint(build, libraries)),
      groupingsDefinedIn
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

  /** Boots `release` as far as its tables, which must equal a replay of the whole log. */
  private def boot(path: Path, release: Release): IO[Start] =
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

  /** How `next` starts from the tables that `previous` made of `events`. */
  private def startAfter(
      previous: Release,
      next: Release,
      events: List[Event] = notes,
      later: List[Event] = Nil
  ): IO[Start] =
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(events)
      _ <- boot(path, previous)
      _ <- EventStore.appendTo(path)(later)
      start <- boot(path, next)
      again <- boot(path, next)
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

  test("other libraries rebuild the tables"):
    startAfter(first, first.copy(libraries = "others"))
      .map(assertEquals(_, rebuilt(Obstacle.OtherLibraries)))

  test("a new schema evolution reshapes the stored rows, and then the events since"):
    val next = Release(List(after), List(NotesToAfter), build = "second")
    val later = List(
      changed("n6", "n5", "title" -> "later".asJson),
      created("n7", note, "title" -> "seven".asJson, "color" -> "green".asJson)
    )
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(notes)
      _ <- boot(path, first)
      _ <- EventStore.appendTo(path)(later)
      start <- boot(path, next)
    yield
      assertEquals(start, adopted(note))
      assertEquals(
        query(path, "SELECT id, text, stars, pinned FROM entity_note ORDER BY id"),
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

  test("rows past one batch are all reshaped"):
    val many = List.tabulate(10_001)(index =>
      created(f"m$index%05d", note, "title" -> s"$index".asJson, "color" -> "red".asJson)
    )
    val next = Release(List(after), List(NotesToAfter), build = "second")
    startAfter(first, next, many)
      .map(assertEquals(_, Start.AtAdoptedTables(EventId("m10000"), List(note))))

  test("a grouping of another build is computed again, for its entity alone"):
    def byLength(offset: Int) = RowGrouping.Measured(
      note,
      row =>
        row
          .get("title")
          .flatMap(_.asString)
          .map(title => RowMembership((title.length + offset).asJson, Some(1L)))
    )
    val both = Release(List(before, tag), groupings = List(byLength(0)))
    val edited = both.copy(groupings = List(byLength(10)), build = "second")
    val ungrouped = both.copy(groupings = Nil, build = "second")
    val events = created("t1", tag.name, "label" -> "home".asJson) :: notes
    List(edited, ungrouped)
      .traverse(startAfter(both, _, events))
      .map(assertEquals(_, List.fill(2)(adopted(note))))

  test("a build that leaves the code of the groupings alone uses the tables as they are"):
    val byTitle = RowGrouping.Measured(
      note,
      row => row.get("title").map(title => RowMembership(title, Some(1L)))
    )
    val grouped = Release(
      List(before),
      groupings = List(byTitle),
      groupingsDefinedIn = Some(classOf[TablesAdoptionSpec])
    )
    startAfter(grouped, grouped.copy(build = "second"))
      .map(assertEquals(_, Start.AtTables(EventId("n5"))))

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
    List(custom, transform, addsExisting, removesId)
      .traverse(step =>
        startAfter(first, first.copy(migrations = List(notesMigration(1)(step))))
          .map(assertEquals(_, rebuilt(Obstacle.EvolutionOfEvents(note, step))))
      ) *>
      startAfter(
        first,
        first.copy(migrations = List(notesMigration(1)(renamesOver))),
        // Each event has one of the two fields, so a replay finds no collision.
        List(
          created("n1", note, "color" -> "red".asJson),
          changed("n5", "n1", "title" -> "one".asJson)
        )
      ).map(assertEquals(_, rebuilt(Obstacle.EvolutionOfEvents(note, renamesOver))))

  test("an evolution that was edited, removed or preceded by a new one rebuilds the tables"):
    val shipped = first.copy(migrations = List(notesMigration(2)(addsWeight)))
    val removesColor = SchemaEvolutionStep.RemoveField("color")
    val heavier = SchemaEvolutionStep.AddField("weight", 2.asJson)
    List(
      List(notesMigration(2)(heavier)),
      Nil,
      List(notesMigration(1)(removesColor), notesMigration(2)(addsWeight))
    ).traverse(migrations => startAfter(shipped, shipped.copy(migrations = migrations)))
      .map(assertEquals(_, List.fill(3)(rebuilt(Obstacle.EditedEvolution(note)))))

  test("an old evolution with code keeps the tables only while its build is the same"):
    val custom = SchemaEvolutionStep.Custom(_.updated("weight", 1.asJson))
    val shipped = first.copy(migrations = List(notesMigration(1)(custom)))
    val withNew =
      shipped.copy(migrations = shipped.migrations :+ notesMigration(2)(addsPlace))
    List(withNew, withNew.copy(build = "second"))
      .traverse(startAfter(shipped, _))
      .map(assertEquals(_, List(adopted(note), rebuilt(Obstacle.EditedEvolution(note)))))

  private def withDefault(default: Option[Double]): Release =
    val size = FieldDef.Num(required = true, NumberKind.Decimal, default)
    Release(List(EntityDef[Json](note, Map("size" -> size))))

  test("a field's new default reaches the stored rows, and an edited one rebuilds them"):
    List(
      startAfter(withDefault(None), withDefault(Some(1.0))),
      startAfter(withDefault(Some(1.0)), withDefault(Some(2.0))),
      startAfter(withDefault(Some(1.0)), withDefault(None))
    ).sequence.map(
      assertEquals(
        _,
        List(
          adopted(note),
          rebuilt(Obstacle.OtherDefaults(note)),
          rebuilt(Obstacle.OtherDefaults(note))
        )
      )
    )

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
      val events = Event.EntityCreated(envelope("n1"), note, Ref("n1"), values, Version(1)) ::
        List.tabulate(random.nextInt(4))(index => changed(s"n${index + 2}", "n1", values.toSeq*))
      def rowOf(release: Release) =
        Try(Projection.projectAll(events, release.defs, release.registry)(note)(Ref("n1")))
      for
        stored <- rowOf(previous).toOption
        update <- next.tables.updateFrom(stampOf(previous), stampOf(next)).toOption
        change <- update.changed.headOption
        adopted <- change.evolution(stored).toOption
      yield assertEquals(Success(adopted), rowOf(next), (previous.migrations, next.migrations))
    }
    assert(outcomes.flatten.sizeIs > 1_000, outcomes.flatten.size)

  private def stampOf(release: Release): TablesStamp =
    release.tables.stamp.fold(cause => fail(s"no stamp: $cause"), identity)

  test("a boot that stopped while it adopted the tables is followed by a rebuild"):
    val refuse = "CREATE TRIGGER refuse BEFORE INSERT ON entity_note WHEN NEW.id = 'n5' " +
      "BEGIN SELECT RAISE(ABORT, 'refused'); END"
    val next = first.copy(migrations = List(notesMigration(1)(addsWeight)))
    for
      path <- freshPath
      _ <- EventStore.appendTo(path)(notes)
      _ <- boot(path, first)
      _ <- IO.blocking(execute(path, refuse))
      stopped <- EventStore.open(path).use(_.entityTables(next.tables).adopt)
      position <- IO.blocking(query(path, "SELECT * FROM published_position"))
      start <- boot(path, next)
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
    @uniqueKeysNormalized("text")
    final case class Note(
        id: RefTo[Note],
        createdAt: Instant,
        updatedAt: Instant,
        text: String,
        stars: Int,
        pinned: Option[Boolean]
    ) extends Entity[Note] derives MarcelCodec, MarcelEntity

  final case class Tag(id: RefTo[Tag], createdAt: Instant, updatedAt: Instant, label: String)
      extends Entity[Tag] derives MarcelCodec, MarcelEntity

  private object NotesToAfter extends Migration[Any]:
    val date = LocalDate.of(2026, 12, 28)
    val slug = "notes_to_after"
    override val schemaEvolutions: List[SchemaEvolution] = List(
      evolutionFor[After.Note]
        .renameField("title", "text")
        .removeField("color")
        .addField("stars", 3)
        .build
    )

  private final class HandWritten(day: Int, evolution: SchemaEvolution) extends Migration[Any]:
    val date = LocalDate.of(2026, 12, day)
    val slug = "hand_written"
    override val schemaEvolutions: List[SchemaEvolution] = List(evolution)
