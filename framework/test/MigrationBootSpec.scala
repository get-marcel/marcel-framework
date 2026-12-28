package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.{Codec, Encoder, Json}
import marcel.async.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.events.*
import marcel.evolution.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import java.time.LocalDate
import scala.concurrent.duration.*

/** End-to-end coverage for the `Migration` trait's *schema* facet (the half not exercised by
  * `MigrationsSpec`, which focuses on `run`). Tests cover the three concrete shapes:
  *
  *   - **schema-only migration**: only `schemaEvolutions` is overridden, `run = Nil` (inherited).
  *     The boot path still writes the marker (Rails/Flyway-style) and existing rows in the log
  *     reshape on read.
  *   - **mixed migration**: both `schemaEvolutions` AND `run` are populated. Both facets apply in
  *     the same boot.
  *   - **version stamping**: after a schema evolution is registered, new writes via handlers get
  *     the current version (1 + #evolutions) on their `EntityCreated` / `FieldUpdated` events.
  *
  * Plus a small `MigrationRegistry.fromMigrations` unit test that pins the lex-sort + group-by
  * behavior at the registry level (the boot-path test in `MigrationsSpec` exercises it indirectly).
  */
class MigrationBootSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  // Domain: a Widget that LOOKS LIKE v=2 in code (has `active`). Pre-existing
  // events stamped at v=1 (without `active`) are what the schema evolution
  // brings up to date on read.

  case class Widget(
      id: RefTo[Widget],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      active: Boolean
  ) extends Entity[Widget] derives MarcelCodec, MarcelEntity

  case class NewWidget(name: String, active: Boolean) derives Codec.AsObject

  case class Schema(widgets: Widget)

  /** Schema-only: adds the `active` field with default `true`. `run` is the inherited Nil. */
  object AddActiveField extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 1)
    val slug = "add_active_field"
    override val schemaEvolutions: List[SchemaEvolution] = List(
      evolutionFor[Widget].addField("active", true).build
    )

  /** Mixed: bumps the schema (adds `active`) AND seeds a brand-new widget via run. */
  object AddActiveAndSeed extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 2)
    val slug = "add_active_and_seed"
    override val schemaEvolutions: List[SchemaEvolution] = List(
      evolutionFor[Widget].addField("active", false).build
    )
    override def run(using
        db: TypedDb[Schema],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      List(
        EventDraft.createEntity[Widget](NewWidget(name = "seeded", active = true)).draft
      )

  case class WidgetSeeded(name: String) extends AppEvent derives MarcelCodec
  given AppEventMeta[WidgetSeeded] = AppEvent.derived[WidgetSeeded]

  /** Data migration that announces its seed via an AppEvent — the shape that must crash boot when
    * nobody subscribes (the event would persist and dispatch to nobody).
    */
  object SeedAndAnnounce extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 3)
    val slug = "seed_and_announce"
    override val asyncWriteScope: AsyncWriteScope =
      AsyncWriteScope(appEvents = Set("WidgetSeeded"))
    override def run(using
        db: TypedDb[Schema],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      List(WidgetSeeded("seeded").produced)

  class WidgetSeededHandler
      extends marcel.events.EventHandler[Any, Unit, WidgetSeeded]("widget_seeded"):
    val seen = new java.util.concurrent.atomic.AtomicInteger(0)
    // Dispatch from a boot migration is async (the JobWorker reacts to the persisted JobRequested
    // off the boot path), so the test must wait for a real signal rather than race a fixed poll
    // budget. The latch trips on first invocation.
    val ran = new java.util.concurrent.CountDownLatch(1)

    def handle(event: WidgetSeeded, ctx: marcel.events.EventCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[marcel.jobs.JobError, List[EventDraft]] =
      seen.incrementAndGet()
      ran.countDown()
      Right(Nil)

  private def freshLog: IO[Path] =
    IO(JFiles.createTempFile("migration-boot-spec-", ".db"))

  private def opts(
      logPath: Path,
      migrations: List[Migration[?]]
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      dbPath = logPath,
      entities = marcel.entity.Schema.entitiesOf[Schema],
      ports = (),
      migrations = migrations
    )

  /** Write a v=1 widget event directly to the log, no `active` field. Simulates the on-disk state
    * of an app that was bumped from a pre-evolution version of the framework.
    */
  private def seedLegacyWidget(logPath: Path, ref: String, name: String): IO[Unit] =
    val event: Event = Event.EntityCreated(
      EventEnvelope(EventId(ref), Instant.ofEpochMilli(1000L), TxnId("txn-" + ref), None),
      EntityName("widget"),
      Ref(ref),
      Map(
        "id" -> Json.fromString(ref),
        "createdAt" -> Json.fromLong(1000L),
        "updatedAt" -> Json.fromLong(1000L),
        "name" -> Json.fromString(name)
        // `active` deliberately absent — this is the v=1 shape pre-evolution.
      ),
      Version(1)
    )
    EventStore.open(logPath).use(_.append(List(event)).void)

  private val widgetEntity: EntityName = MarcelEntity.of[Widget].name
  private val migrationRecordEntity: EntityName = MarcelEntity.of[MigrationRecord].name

  private def appliedNames(db: RawDb): Set[String] =
    db.get(migrationRecordEntity)
      .map(_.values.flatMap(_.get("name").flatMap(_.asString)).toSet)
      .getOrElse(Set.empty)

  // Boot-time decode integrity: historical rows must not vanish from typed queries

  test("boot crashes if a historical row does not decode after migrations"):
    for
      logPath <- freshLog
      _ <- seedLegacyWidget(logPath, ref = "w1", name = "legacy")
      attempted <- Runtime.create(opts(logPath, Nil)).use(_.state).attempt
    yield attempted match
      case Left(thr) =>
        val msg = thr.getMessage
        assert(
          msg.contains("existing data failed to decode"),
          s"error should explain the decode integrity failure; got: $msg"
        )
        assert(
          msg.contains("widget/w1"),
          s"error should identify the broken row; got: $msg"
        )
      case Right(_) =>
        fail("boot should have crashed because the v=1 row was not repaired by a migration")

  // Schema-only migration: marker IS written even without `run` events

  test("schema-only migration writes the MigrationRecord marker (Rails/Flyway-style)"):
    for
      logPath <- freshLog
      _ <- Runtime.create(opts(logPath, List(AddActiveField))).use(_.state)
      events <- EventStore.readAll(logPath)
    yield
      // The whole batch should be exactly one event — the marker — for a schema-only migration.
      assertEquals(
        events.size,
        1,
        s"expected 1 event (marker only), got ${events.map(_.envelope.id.value)}"
      )
      events.head match
        case Event.EntityCreated(_, ent, _, data, _) =>
          assertEquals(ent, migrationRecordEntity)
          assertEquals(data.get("name").flatMap(_.asString), Some("2026-05-01_add_active_field"))
        case other => fail(s"expected the marker EntityCreated, got: $other")

  // Schema-only migration: pre-existing rows reshape on read

  test("schema-only migration reshapes pre-existing v=1 rows on read"):
    for
      logPath <- freshLog
      // Pre-seed a v=1 widget (no `active` field).
      _ <- seedLegacyWidget(logPath, ref = "w1", name = "legacy")
      // Boot with the addField evolution.
      finalDb <- Runtime.create(opts(logPath, List(AddActiveField))).use(_.state.map(rowsInMemory))
    yield
      val widget = finalDb.getOrElse(widgetEntity, Map.empty).getOrElse(Ref("w1"), Map.empty)
      assertEquals(
        widget.get("name").flatMap(_.asString),
        Some("legacy"),
        "the pre-existing name should be preserved"
      )
      assertEquals(
        widget.get("active").flatMap(_.asBoolean),
        Some(true),
        "the evolution's default should fill the missing `active` field on the v=1 row"
      )
      assertEquals(
        appliedNames(finalDb),
        Set("2026-05-01_add_active_field")
      )

  // Schema-only migration: second boot skips, evolutions still applied

  test("after a schema-only migration ships, second boot skips marker but keeps reshape"):
    for
      logPath <- freshLog
      _ <- seedLegacyWidget(logPath, ref = "w1", name = "legacy")
      _ <- Runtime.create(opts(logPath, List(AddActiveField))).use(_.state)
      // Second boot: marker present, migration skipped, but evolution still in the registry
      // so the v=1 event still reshapes on read.
      finalDb <- Runtime.create(opts(logPath, List(AddActiveField))).use(_.state.map(rowsInMemory))
      events <- EventStore.readAll(logPath)
    yield
      // Exactly ONE marker — the second boot did not write another.
      val markerCount = events.count {
        case Event.EntityCreated(_, ent, _, _, _) => ent == migrationRecordEntity
        case _ => false
      }
      assertEquals(markerCount, 1, "second boot must not duplicate the marker")
      // Reshape still works on the second boot.
      val widget = finalDb.getOrElse(widgetEntity, Map.empty).getOrElse(Ref("w1"), Map.empty)
      assertEquals(widget.get("active").flatMap(_.asBoolean), Some(true))

  // Version stamping: new writes after a schema evolution get the bumped version

  test("new writes after a schema evolution are stamped at the current (bumped) version"):
    for
      logPath <- freshLog
      _ <- Runtime
        .create(opts(logPath, List(AddActiveField)))
        .use { rt =>
          // Write a fresh widget AFTER the migration ran. The runtime should stamp v=2.
          rt.append(
            EventDraft.createEntity[Widget](NewWidget(name = "fresh", active = true)).draft
          )
        }
      events <- EventStore.readAll(logPath)
    yield
      val freshCreates = events.collect {
        case ec: Event.EntityCreated if ec.entity == widgetEntity => ec
      }
      assertEquals(freshCreates.size, 1, "exactly one widget should have been created")
      assertEquals(
        freshCreates.head.version,
        Version(2),
        "post-migration widget writes must be stamped at v=2 (1 + #evolutions)"
      )

  // Mixed migration: schemaEvolutions + run both fire in the same boot

  test("mixed migration: both schema evolutions and run apply in one boot"):
    for
      logPath <- freshLog
      // Pre-seed a v=1 row so the evolution has something to reshape.
      _ <- seedLegacyWidget(logPath, ref = "w-legacy", name = "legacy")
      finalDb <- Runtime
        .create(opts(logPath, List(AddActiveAndSeed)))
        .use(_.state.map(rowsInMemory))
    yield
      val widgets = finalDb.getOrElse(widgetEntity, Map.empty)
      assertEquals(widgets.size, 2, "expected the legacy widget + the run-emitted one")

      // Legacy widget: reshape applied — `active` defaults to false (the evolution's default).
      val legacy = widgets(Ref("w-legacy"))
      assertEquals(legacy.get("name").flatMap(_.asString), Some("legacy"))
      assertEquals(
        legacy.get("active").flatMap(_.asBoolean),
        Some(false),
        "legacy widget should have the evolution's default for `active`"
      )

      // The run-emitted widget: came in already shaped, `active = true`.
      val seeded = widgets.values.find(_.get("name").flatMap(_.asString).contains("seeded")).get
      assertEquals(seeded.get("active").flatMap(_.asBoolean), Some(true))

      assertEquals(appliedNames(finalDb), Set("2026-05-02_add_active_and_seed"))

  // MigrationRegistry.fromMigrations — lex sort + group-by-entity (unit-level)

  test("migration emitting an AppEvent with no registered handler crashes boot, no marker"):
    for
      logPath <- freshLog
      attempted <- Runtime.create(opts(logPath, List(SeedAndAnnounce))).use(_.state).attempt
      events <- EventStore.readAll(logPath)
    yield
      attempted match
        case Left(err) =>
          assert(
            err.getMessage.contains("APP_EVENT_UNHANDLED"),
            s"expected the unhandled-event code, got: ${err.getMessage}"
          )
          assert(
            err.getMessage.contains("seed_and_announce"),
            s"should name the migration, got: ${err.getMessage}"
          )
        case Right(_) => fail("boot should have crashed on the unhandled migration AppEvent")
      // Nothing persisted: the gate fires before the batch is written, so no marker exists and
      // the migration retries on the next boot (after the fix).
      assert(!events.exists(_.isInstanceOf[Event.AppEventProduced]))
      assert(
        !events.exists {
          case ec: Event.EntityCreated => ec.entity == migrationRecordEntity
          case _ => false
        },
        "no MigrationRecord marker may persist when the gate crashes boot"
      )

  // A migration whose `run` emits an AppEvent persists an AppEventProduced plus a synthesized
  // EventHandling JobRequested (see `expandBuiltInEvents`). The JobWorker, spawned at the end of
  // boot, picks the Queued row up via `bootScan` and dispatches it to the registered handler. That
  // dispatch is asynchronous (off the boot path), so we wait on a latch the handler trips rather
  // than racing a fixed poll budget — the wait is deterministic up to a generous timeout.
  test("migration-emitted AppEvent with a registered handler boots and dispatches"):
    val handler = new WidgetSeededHandler
    for
      logPath <- freshLog
      result <- Runtime
        .create(opts(logPath, List(SeedAndAnnounce)).copy(eventHandlers = List(handler)))
        .use { runtime =>
          for
            ran <- IO.interruptible(
              handler.ran.await(10, java.util.concurrent.TimeUnit.SECONDS)
            )
            state <- runtime.state
          yield (ran, state.trackedJobs.all.headOption.map(_.principal))
        }
    yield
      assert(result._1, "handler did not run for the migration-emitted AppEvent within 10s")
      assertEquals(handler.seen.get(), 1)
      assertEquals(
        result._2,
        Some(JobPrincipal.System(SeedAndAnnounce.asyncWriteScope))
      )

  // Three migrations declared OUT of lex order, two targeting widget, one targeting another
  // entity. The registry must rebuild them as: each entity's evolutions ordered by the
  // CONTRIBUTING migration's lex name.
  test("MigrationRegistry.fromMigrations orders evolutions by contributing migration lex name"):
    object M2 extends Migration[Any]:
      val date = LocalDate.of(2026, 5, 2)
      val slug = "b"
      override val schemaEvolutions: List[SchemaEvolution] = List(
        SchemaEvolution(EntityName("widget"), List(SchemaEvolutionStep.AddField("b", Json.True)))
      )

    object M1 extends Migration[Any]:
      val date = LocalDate.of(2026, 5, 1)
      val slug = "a"
      override val schemaEvolutions: List[SchemaEvolution] = List(
        SchemaEvolution(EntityName("widget"), List(SchemaEvolutionStep.AddField("a", Json.True))),
        SchemaEvolution(EntityName("other"), List(SchemaEvolutionStep.AddField("x", Json.True)))
      )

    object M3 extends Migration[Any]:
      val date = LocalDate.of(2026, 5, 3)
      val slug = "c"
      override val schemaEvolutions: List[SchemaEvolution] = List(
        SchemaEvolution(EntityName("widget"), List(SchemaEvolutionStep.AddField("c", Json.True)))
      )

    // Pass in shuffled order — the registry must still build them lex-sorted.
    val registry = MigrationRegistry.fromMigrations(List(M3, M1, M2))

    // widget: M1 → M2 → M3 (lex)
    val widgetEvolutions = registry.evolutionsFor(EntityName("widget"))
    val widgetFields = widgetEvolutions.flatMap(_.steps).collect {
      case SchemaEvolutionStep.AddField(n, _) => n
    }
    assertEquals(widgetFields, List("a", "b", "c"), s"got: $widgetFields")
    assertEquals(
      registry.currentVersionOf(EntityName("widget")),
      Version(4),
      "widget has 3 evolutions → currentVersion = 4"
    )

    // other: just M1's evolution
    assertEquals(
      registry.evolutionsFor(EntityName("other")).size,
      1
    )
    assertEquals(registry.currentVersionOf(EntityName("other")), Version(2))

    // An entity with no evolutions stays at v1.
    assertEquals(registry.currentVersionOf(EntityName("unrelated")), Version(1))
