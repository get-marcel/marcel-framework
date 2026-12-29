package marcel.test

import cats.effect.IO
import io.circe.syntax.*
import io.circe.{Codec, Json}
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.values.*
import marcel.write.Projection
import marcel.appaccess.{
  BuilderBootstrap,
  AccessApplication,
  AppMembership,
  ApplicationOutcome,
  DecidedBy,
  Decision,
  MembershipStatus,
  NewAccessApplication,
  NewAppMembership
}
import marcel.effects.{Clock, CommandPortRegistry}
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import java.time.{Instant, LocalDate}
import scala.concurrent.duration.*
import marcel.i18n.TestMessages

/** Covers the unified `Migration` machinery (replaces the legacy `DataMigration` +
  * `SchemaMigration` pair). Each test isolates one invariant:
  *   - first boot runs pending migrations, persists a marker
  *   - second boot skips already-applied migrations (idempotency by name)
  *   - failure in `run` aborts boot, no marker is written, retry succeeds
  *   - cross-migration db visibility (later sees earlier's events)
  *   - mixed batch (`EntityCreated` + `FieldUpdated`) via tempids is atomic
  *   - command handlers cannot emit events on `MigrationRecord` (system-entity guard)
  *   - pure helper `Migrations.runAllPure` mirrors the boot path
  *   - lex ordering by `name` overrides declaration order in `migrations`
  */
class MigrationsSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  // Test domain — `Note` and `Tag`. Migrations create / patch them, plus a
  // tempid-driven migration that creates a Tag and rewires existing Notes.

  case class Tag(
      id: RefTo[Tag],
      createdAt: Instant,
      updatedAt: Instant,
      label: String
  ) extends Entity[Tag] derives MarcelCodec, MarcelEntity:
    // Back-ref required by Schema.entitiesOf lint: Note.tagId → Tag.notes.
    def notes(using db: TypedDb[Any]): List[Note] =
      db.view[Note].where(_.tagId == Some(this.id))

  case class NewTag(label: String) derives Codec.AsObject

  case class Note(
      id: RefTo[Note],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      // Legacy free-text label; renamed from `tag` so the forward accessor name `tag` (derived
      // from `tagId`) doesn't collide with this field's auto-generated accessor.
      tagLabel: Option[String],
      tagId: Option[RefTo[Tag]]
  ) extends Entity[Note] derives MarcelCodec, MarcelEntity:
    def tag(using db: TypedDb[Any]): Option[Tag] = tagId.resolve

  case class NewNote(
      title: String,
      tagLabel: Option[String],
      tagId: Option[RefTarget[Tag]]
  ) derives Codec.AsObject

  case class NoteTagLabel(tagLabel: Option[String]) extends PatchShape[Note] derives PatchSchema
  case class NoteTag(tagId: Option[RefTo[Tag]]) extends PatchShape[Note] derives PatchSchema

  case class Schema(notes: Note, tags: Tag)
  type Db = TypedDb[Schema]

  // Two migrations exercising the typical flows.
  object SeedFirstNote extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 1)
    val slug = "seed_first_note"
    override def run(using
        db: TypedDb[Schema],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      List(
        EventDraft
          .createEntity[Note](NewNote(title = "first", tagLabel = None, tagId = None))
          .draft
      )

  /** Reads a note created by `SeedFirstNote` and tags it. Proves a later migration sees the earlier
    * one's events.
    */
  object TagFirstNote extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 2)
    val slug = "tag_first_note"
    override def run(using
        db: TypedDb[Schema],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      db.notes.all.find(_.title == "first") match
        case None => Nil
        case Some(note) =>
          List(
            EventDraft.updateEntity(Patch.of[NoteTagLabel](note.id).set(_.tagLabel, Some("seeded")))
          )

  /** Reads the injected `Clock` and stamps its `Instant` into the seeded note's title. Proves a
    * migration can follow the clock doctrine and that tests can pin the value with `FrozenClock`.
    */
  object ClockSeededNote extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 9)
    val slug = "clock_seeded_note"
    override def run(using
        db: TypedDb[Schema],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      List(
        EventDraft
          .createEntity[Note](
            NewNote(title = clock.now_!().toEpochMilli.toString, tagLabel = None, tagId = None)
          )
          .draft
      )

  /** Always raises — used to verify boot-failure semantics. */
  object FailingMigration extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 3)
    val slug = "failing_migration"
    override def run(using
        db: TypedDb[Schema],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      throw new RuntimeException("intentional failure")

  private def freshLog: IO[Path] =
    IO(JFiles.createTempFile("migration-spec-", ".db"))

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

  private val migrationRecordEntity: EntityName = MarcelEntity.of[MigrationRecord].name
  private val noteEntity: EntityName = MarcelEntity.of[Note].name

  private def appliedNames(db: RawDb): Set[String] =
    db.get(migrationRecordEntity)
      .map(_.values.flatMap(_.get("name").flatMap(_.asString)).toSet)
      .getOrElse(Set.empty)

  private def noteCount(db: RawDb): Int =
    db.get(noteEntity).map(_.size).getOrElse(0)

  test("first boot runs pending migrations and writes a marker"):
    for
      logPath <- freshLog
      finalDb <- Runtime.create(opts(logPath, List(SeedFirstNote))).use(_.state.map(rowsInMemory))
    yield
      assertEquals(noteCount(finalDb), 1, "SeedFirstNote should have created 1 Note")
      assertEquals(
        appliedNames(finalDb),
        Set("2026-05-01_seed_first_note"),
        "the marker for the migration must be in MigrationRecord"
      )

  test("second boot skips an already-applied migration"):
    for
      logPath <- freshLog
      _ <- Runtime.create(opts(logPath, List(SeedFirstNote))).use(_.state)
      // Boot a second time against the same log file with the same migration declared.
      // Should be a no-op: still exactly 1 Note, still exactly 1 marker.
      finalDb <- Runtime.create(opts(logPath, List(SeedFirstNote))).use(_.state.map(rowsInMemory))
    yield
      assertEquals(noteCount(finalDb), 1, "second boot must not create another Note")
      assertEquals(
        appliedNames(finalDb),
        Set("2026-05-01_seed_first_note"),
        "second boot must not write another marker"
      )

  // IO failure aborts boot; marker NOT written; retry after fix succeeds

  test("migration that raises IO error crashes boot and writes no marker"):
    for
      logPath <- freshLog
      attempted <- Runtime.create(opts(logPath, List(FailingMigration))).use(_.state).attempt
      // Boot the SAME log with a working migration: confirms no marker for the failing one was
      // written (otherwise the framework would still skip it on retry, but we never expect it
      // to skip — we just want the next boot to be free of stale state from the failed one).
      finalDb <- Runtime.create(opts(logPath, List(SeedFirstNote))).use(_.state.map(rowsInMemory))
    yield
      attempted match
        case Left(thr) =>
          assert(
            thr.getMessage.contains("2026-05-03_failing_migration"),
            s"error must mention the migration name; got: ${thr.getMessage}"
          )
        case Right(_) =>
          fail("FailingMigration should have crashed boot")
      assertEquals(
        appliedNames(finalDb).contains("2026-05-03_failing_migration"),
        false,
        "no marker should exist for the migration that crashed"
      )
      assertEquals(
        appliedNames(finalDb),
        Set("2026-05-01_seed_first_note"),
        "only the second-attempt migration should have run"
      )

  // Cross-migration visibility: a later migration sees the earlier one's events

  test("a later migration sees entities created by an earlier one in the same boot"):
    for
      logPath <- freshLog
      finalDb <- Runtime
        .create(opts(logPath, List(SeedFirstNote, TagFirstNote)))
        .use(_.state.map(rowsInMemory))
    yield
      val notes = finalDb.getOrElse(noteEntity, Map.empty).values.toList
      assertEquals(notes.size, 1)
      val tagged = notes.head.get("tagLabel").flatMap(_.asString)
      assertEquals(
        tagged,
        Some("seeded"),
        "TagFirstNote must have observed the Note SeedFirstNote created"
      )
      assertEquals(
        appliedNames(finalDb),
        Set("2026-05-01_seed_first_note", "2026-05-02_tag_first_note")
      )

  // Lex ordering: declaration order in `migrations` is irrelevant

  test("migrations apply in lex order by name, regardless of declaration order"):
    for
      logPath <- freshLog
      // Pass TagFirstNote BEFORE SeedFirstNote in the list. Lex order will still run
      // 2026-05-01_seed_first_note first, so TagFirstNote can see the Note.
      finalDb <- Runtime
        .create(opts(logPath, List(TagFirstNote, SeedFirstNote)))
        .use(_.state.map(rowsInMemory))
    yield
      val notes = finalDb.getOrElse(noteEntity, Map.empty).values.toList
      assertEquals(notes.size, 1)
      val tagged = notes.head.get("tagLabel").flatMap(_.asString)
      assertEquals(
        tagged,
        Some("seeded"),
        "lex ordering must have run SeedFirstNote before TagFirstNote"
      )

  // Cascade fires from a data migration's EntityDeleted (same expansion as runtime writes)

  object SeedTagAndNote extends Migration[Schema]:
    // Date-prefixed names sort lex into declaration order, matching how the rest of this spec
    // and the framework migrations apply in lex order.
    val date = LocalDate.of(2026, 5, 10)
    val slug = "seed_tag_and_note"
    override def run(using
        db: Db,
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      val tempTag = RefTo.temp[Tag]()
      List(
        EventDraft.createEntity[Tag](NewTag(label = "urgent"), refOverride = Some(tempTag)).draft,
        EventDraft
          .createEntity[Note](NewNote(title = "first", tagLabel = None, tagId = Some(tempTag)))
          .draft
      )

  /** Delete the tag we just seeded. Since `Note.tagId` is `Option[RefTo[Tag]]`, the default policy
    * is Nullify — the note must survive with tagId = None after this migration runs.
    */
  object DeleteTheTag extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 11)
    val slug = "delete_the_tag"
    override def run(using
        db: Db,
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      db.tags.all.find(_.label == "urgent") match
        case None => Nil
        case Some(t) => List(EventDraft.deleteEntity[Tag](t.id))

  test("data migration emitting EntityDeleted triggers cascade (Nullify on Note.tagId)"):
    for
      logPath <- freshLog
      finalDb <- Runtime
        .create(opts(logPath, List(SeedTagAndNote, DeleteTheTag)))
        .use(_.state.map(rowsInMemory))
    yield
      // The tag is gone…
      assertEquals(
        finalDb.getOrElse(MarcelEntity.of[Tag].name, Map.empty).size,
        0,
        "Tag should have been deleted by DeleteTheTag"
      )
      // …and the note survives with tagId nullified by the cascade.
      val notes = finalDb.getOrElse(noteEntity, Map.empty).values.toList
      assertEquals(notes.size, 1, "Note should survive — Nullify, not Cascade")
      val tagIdJson = notes.head.get("tagId")
      assert(
        tagIdJson.contains(io.circe.Json.Null) || tagIdJson.isEmpty,
        s"Note.tagId should be null after cascade, got: $tagIdJson"
      )

  // System-entity guard: handlers cannot emit MigrationRecord

  // Handler that tries to fake a marker — should be rejected by Writer.validateBatch.
  case class FakeMarkerArgs(name: String) derives Codec.AsObject
  object FakeMarkerSpec extends CommandSpec[Schema, Unit, FakeMarkerArgs, Unit]:
    override val name = CommandName("fake_marker")
    def access: AccessRule[Schema, Unit, FakeMarkerArgs, Unit] =
      AccessRule.public[Schema, FakeMarkerArgs]
    def validate(a: FakeMarkerArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(a: FakeMarkerArgs, db: TypedDb[Schema]) = Nil
  object FakeMarkerHandler
      extends CommandHandler[Schema, Unit, Any, FakeMarkerArgs, Unit](FakeMarkerSpec):
    def handle(args: FakeMarkerArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Schema]
    ) =
      Right(
        List(
          EventDraft.createEntity[MigrationRecord](NewMigrationRecord(name = args.name)).draft
        )
      )

  test("a handler emitting an event on MigrationRecord is rejected (system-entity guard)"):
    for
      logPath <- freshLog
      result <- Runtime
        .create(
          RuntimeOptions[Unit, Unit, Unit](
            appPublicUrl = AppPublicUrl.forScenarios,
            commandPorts = CommandPortRegistry(()),
            readPolicy = ReadPolicy.denyAll,
            authContextEncoder = io.circe.Encoder.encodeUnit,
            dbPath = logPath,
            entities = marcel.entity.Schema.entitiesOf[Schema],
            ports = (),
            handlers = List(FakeMarkerHandler)
          )
        )
        .use { rt =>
          rt.invoke(
            FakeMarkerHandler,
            FakeMarkerArgs(name = "manual"),
            actor = Some(RefTo[User]("test-actor-uuid")),
            clientReqId = ClientReqId(java.util.UUID.randomUUID().toString)
          ).attempt
        }
    yield result match
      case Left(err: CommandRejectedError) =>
        val codes = err.errors.map(OperationError.code)
        assertEquals(
          codes.contains("SYSTEM_ENTITY_NOT_WRITABLE"),
          true,
          s"expected SYSTEM_ENTITY_NOT_WRITABLE, got $codes"
        )
      case Left(other) => fail(s"expected CommandRejectedError, got $other")
      case Right(events) =>
        fail(s"system-entity guard should have rejected the command, got events $events")

  // Symmetric positive case: a handler that overrides `system = true` is allowed to write to a
  // system entity. The auth handlers (RegisterUserHandler, ChangePasswordHandler) rely on this
  // mechanism to manage the User system entity from inside the regular command pipeline.
  // NOTE: deliberately NOT registered in `RuntimeOptions.handlers` — boot rejects app-supplied
  // system handlers (see HandlerNameCollisionSpec); framework tests exercise the mechanism by
  // invoking the instance directly, same trust level as the internal injection path.
  object SystemMarkerHandler
      extends CommandHandler[Schema, Unit, Any, FakeMarkerArgs, Unit](FakeMarkerSpec),
        SystemHandlerMarker:
    override def name: CommandName = CommandName("system_marker")
    def handle(args: FakeMarkerArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Schema]
    ) =
      Right(
        List(
          EventDraft.createEntity[MigrationRecord](NewMigrationRecord(name = args.name)).draft
        )
      )

  test("a handler with system=true is allowed to emit on a system entity"):
    for
      logPath <- freshLog
      result <- Runtime
        .create(
          RuntimeOptions[Unit, Unit, Unit](
            appPublicUrl = AppPublicUrl.forScenarios,
            commandPorts = CommandPortRegistry(()),
            readPolicy = ReadPolicy.denyAll,
            authContextEncoder = io.circe.Encoder.encodeUnit,
            dbPath = logPath,
            entities = marcel.entity.Schema.entitiesOf[Schema],
            ports = (),
            handlers = Nil
          )
        )
        .use { rt =>
          rt.invoke(
            SystemMarkerHandler,
            FakeMarkerArgs(name = "via-system-handler"),
            actor = Some(RefTo[User]("test-actor-uuid")),
            clientReqId = ClientReqId(java.util.UUID.randomUUID().toString)
          ).attempt
        }
    yield result match
      case Right(events) =>
        val createdMigrationRecords = events.collect {
          case ev: Event.EntityCreated if ev.entity == EntityName("migrationRecord") => ev
        }
        assertEquals(
          createdMigrationRecords.size,
          1,
          s"expected exactly one migrationRecord create, got: $events"
        )
      case Left(err) =>
        fail(s"handler with system=true should write to MigrationRecord, got: $err")

  // Pure helper mirrors the boot path

  test("Migrations.runAllPure produces the same set of marker names as a real boot"):
    val defs: Map[EntityName, EntityDef[?]] =
      (marcel.entity.Schema.entitiesOf[Schema] :+ MarcelEntity.of[MigrationRecord])
        .map(e => e.name -> e)
        .toMap

    Migrations
      .runAllPure(
        initialDb = Map.empty,
        defs = defs,
        migrations = List(SeedFirstNote, TagFirstNote)
      )
      .map { case (afterDb, events) =>
        // Two migrations × (≥1 emitted draft + 1 marker draft each) = ≥4 events
        assert(events.size >= 4, s"expected at least 4 events, got ${events.size}")
        assertEquals(
          appliedNames(afterDb),
          Set("2026-05-01_seed_first_note", "2026-05-02_tag_first_note")
        )
        // Idempotent re-run: the same db fed back must yield zero events
        Migrations
          .runAllPure(afterDb, defs, List(SeedFirstNote, TagFirstNote))
          .map { case (_, evs2) =>
            assertEquals(
              evs2,
              List.empty[Event],
              "running the same migrations against post-migration db must be a no-op"
            )
          }
      }
      .flatten

  object LabelsFromRemovedColor extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 10)
    val slug = "labels_from_removed_color"
    override def run(using
        db: TypedDb[Schema],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      for
        (ref, row) <- db.rawDb.getOrElse(noteEntity, Map.empty).toList
        color <- row.get("color")
      yield EventDraft.FieldUpdated(noteEntity, ref, Map("tagLabel" -> color))

  test("Migrations.runAllPure gives a migration the rows that boot gives it"):
    val written = Map("title" -> "first".asJson, "color" -> "red".asJson)
    val created = Event.EntityCreated(
      EventEnvelope(EventId("e1"), Instant.EPOCH, TxnId("t1"), causation = None),
      noteEntity,
      Ref("n1"),
      written,
      Version(1)
    )
    val defs = Runtime.entityDefsByName(marcel.entity.Schema.entitiesOf[Schema])
    val migrations = List(LabelsFromRemovedColor)
    def noteIn(db: RawDb) = db(noteEntity)(Ref("n1"))
    for
      logPath <- freshLog
      _ <- EventStore.appendTo(logPath)(List(created))
      booted <- Runtime.create(opts(logPath, migrations)).use(_.state.map(rowsInMemory))
      (pure, _) <- Migrations.runAllPure(
        Projection.projectAll(List(created), defs),
        defs,
        migrations
      )
    yield
      assertEquals(noteIn(pure), noteIn(booted))
      assertEquals(
        noteIn(pure).removedAll(EntityRecord.frameworkFieldNames),
        Map(
          "id" -> "n1".asJson,
          "createdAt" -> 0.asJson,
          "updatedAt" -> 0.asJson,
          "title" -> "first".asJson,
          "tagLabel" -> Json.Null,
          "tagId" -> Json.Null
        )
      )

  test("run reads the injected Clock — FrozenClock yields a deterministic seed"):
    val defs: Map[EntityName, EntityDef[?]] =
      (marcel.entity.Schema.entitiesOf[Schema] :+ MarcelEntity.of[MigrationRecord])
        .map(e => e.name -> e)
        .toMap
    val frozen = Instant.parse("2026-05-09T12:00:00Z")
    Migrations
      .runAllPure(
        initialDb = Map.empty,
        defs = defs,
        migrations = List(ClockSeededNote),
        clock = marcel.effects.FrozenClock.at(frozen)
      )
      .map { case (afterDb, _) =>
        val titles = afterDb
          .get(noteEntity)
          .toList
          .flatMap(_.values)
          .flatMap(_.get("title").flatMap(_.asString))
        assertEquals(titles, List(frozen.toEpochMilli.toString))
      }

  test("pure migration verification applies write constraints with the same frozen instant"):
    val defs: Map[EntityName, EntityDef[?]] =
      (marcel.entity.Schema.entitiesOf[Schema] :+ MarcelEntity.of[MigrationRecord])
        .map(e => e.name -> e)
        .toMap
    val frozen = Instant.parse("2026-05-09T12:00:00Z")
    val seen = collection.mutable.ListBuffer.empty[Instant]
    val constraint = WriteConstraint.on[Note](
      ruleId = "seed-note-policy",
      code = "SEED_NOTE_REJECTED",
      verbs = Set(MutationVerb.Create)
    ) { context =>
      seen += context.instant
      WriteConstraint.rejectWhen(context.touchedAfter[Note]().nonEmpty)(
        TestMessages.text("seed note is forbidden")
      )
    }

    Migrations
      .runAllPure(
        initialDb = Map.empty,
        defs = defs,
        migrations = List(ClockSeededNote),
        writeConstraints = WriteConstraintSet(constraint),
        clock = marcel.effects.FrozenClock.at(frozen)
      )
      .attempt
      .map {
        case Left(error) =>
          assert(error.getMessage.contains("SEED_NOTE_REJECTED"), error.getMessage)
          assertEquals(seen.toList, List(frozen))
        case Right(value) => fail(s"expected migration rejection, got $value")
      }

  // Mixed batch via tempids: each Note must end up with the new Tag's minted id

  object BackfillNoteTagViaTempid extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 4)
    val slug = "backfill_note_tag_via_tempid"
    override def run(using
        db: TypedDb[Schema],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      val orphans = db.notes.all.filter(_.tagId.isEmpty)
      if orphans.isEmpty then Nil
      else
        val Created(tag, tagDraft) = EventDraft.createEntity[Tag](NewTag(label = "default"))
        tagDraft :: orphans.map(n =>
          EventDraft.updateEntity(Patch.of[NoteTag](n.id).set(_.tagId, Some(tag.id)))
        )

  test("mixed batch via tempids: migration creates Tag + rewires existing Notes atomically"):
    for
      logPath <- freshLog
      _ <- Runtime.create(opts(logPath, List(SeedFirstNote))).use(_.state)
      // Second boot: SeedFirstNote skips (already applied); BackfillNoteTag runs against the
      // replayed db, sees the orphan Note, creates a Tag via tempid, links the Note.
      finalDb <- Runtime
        .create(opts(logPath, List(SeedFirstNote, BackfillNoteTagViaTempid)))
        .use(_.state.map(rowsInMemory))
    yield
      // 1 Note (from boot 1) + 1 Tag (from boot 2)
      assertEquals(noteCount(finalDb), 1)
      val tags = finalDb.getOrElse(MarcelEntity.of[Tag].name, Map.empty)
      assertEquals(tags.size, 1, "BackfillNoteTagViaTempid should have created 1 Tag")
      val tagId: String = tags.keys.head.value
      // The Note's tagId must point at the freshly-minted Tag id (atomic linkage via tempid).
      val notes = finalDb.getOrElse(noteEntity, Map.empty).values.toList
      val noteTagId = notes.head.get("tagId").flatMap(_.asString)
      assertEquals(
        noteTagId,
        Some(tagId),
        s"Note.tagId should point at the Tag created in the same migration batch"
      )
      assertEquals(
        appliedNames(finalDb),
        Set("2026-05-01_seed_first_note", "2026-05-04_backfill_note_tag_via_tempid")
      )

  // Marker is the LAST event in the batch

  test("MigrationRecord marker is the LAST event in a migration's batch"):
    for
      logPath <- freshLog
      _ <- Runtime
        .create(opts(logPath, List(BackfillNoteTagViaTempid))) // creates the Tag inline (no Notes
        .use(_.state) // → emits ONLY the marker since no orphans exist)
      // Re-read the log file directly: the LAST line must be the EntityCreated for
      // MigrationRecord. We don't rely on any Runtime introspection — this tests the on-disk
      // shape that drives crash recovery.
      events <- EventStore.readAll(logPath)
    yield
      val last = events.lastOption.getOrElse(fail("expected at least one event in the log"))
      last match
        case Event.EntityCreated(_, entity, _, data, _) =>
          assertEquals(entity, MarcelEntity.of[MigrationRecord].name)
          assertEquals(
            data.get("name").flatMap(_.asString),
            Some("2026-05-04_backfill_note_tag_via_tempid")
          )
        case other => fail(s"last event should be the marker create, got: $other")

  // Structural validation failure inside a migration crashes boot

  /** Emits a FieldUpdated against a ref that does not exist in db — `Writer.validateBatch` raises
    * `MissingRef`. The runtime should crash boot loud, NOT swallow the error.
    */
  object EmitsBadFieldUpdate extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 5)
    val slug = "emits_bad_field_update"
    override def run(using
        db: TypedDb[Schema],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      List(
        EventDraft.FieldUpdated(
          entity = noteEntity,
          ref = Ref("does-not-exist"),
          data = Map("title" -> io.circe.Json.fromString("orphan"))
        )
      )

  test("migration that emits structurally-invalid events crashes boot loud"):
    for
      logPath <- freshLog
      attempted <- Runtime.create(opts(logPath, List(EmitsBadFieldUpdate))).use(_.state).attempt
      // Subsequent boot with no migrations: marker NOT written; the failed migration also did
      // NOT leak any partial state because validation rejects BEFORE writer.append.
      finalDb <- Runtime.create(opts(logPath, Nil)).use(_.state.map(rowsInMemory))
    yield
      attempted match
        case Left(thr) =>
          assert(
            thr.getMessage.contains("2026-05-05_emits_bad_field_update"),
            s"error should mention the failing migration; got: ${thr.getMessage}"
          )
          assert(
            thr.getMessage.contains("rejected by write validation"),
            s"error should explain validation rejected it; got: ${thr.getMessage}"
          )
        case Right(_) =>
          fail("structurally invalid migration should have crashed boot")
      assertEquals(appliedNames(finalDb), Set.empty[String])
      assertEquals(noteCount(finalDb), 0)

  private def writesAdmissionRows(day: Int, slugName: String)(
      drafts: => List[EventDraft]
  ): Migration[Schema] =
    new Migration[Schema]:
      val date = LocalDate.of(2026, 5, day)
      val slug = slugName
      override def run(using
          db: TypedDb[Schema],
          clock: Clock,
          random: marcel.effects.Random,
          cap: marcel.effects.ReadEffect
      ): List[EventDraft] = drafts

  private def membershipDraft: EventDraft =
    AppMembership
      .create(NewAppMembership(None, MembershipStatus.Active, Some(RefTo[User]("user-ana"))))
      .draft

  private def applicationDraft: EventDraft =
    AccessApplication
      .create(
        NewAccessApplication(
          Email.unsafe("ana@example.com"),
          Instant.ofEpochMilli(1L),
          ApplicationOutcome.Declined(
            Decision(DecidedBy.Person(Email.unsafe("bo@example.com")), Instant.ofEpochMilli(2L))
          ),
          Some(RefTo[User]("user-ana"))
        )
      )
      .draft

  private def assertRefusesBoot(migration: Migration[Schema]): IO[Unit] =
    for
      logPath <- freshLog
      attempted <- Runtime.create(opts(logPath, List(migration))).use(_.state).attempt
    yield attempted match
      case Left(thr) =>
        assert(
          thr.getMessage.contains(FrameworkErrors.SystemEntityNotWritable),
          s"${migration.name} should be refused as a system entity write; got: ${thr.getMessage}"
        )
      case Right(_) => fail(s"${migration.name} should have crashed boot")

  test("migrations cannot schedule admission writes or change builder bootstrap"):
    val bootstrapName = MarcelEntity.of[BuilderBootstrap].name
    for
      _ <- assertRefusesBoot(
        writesAdmissionRows(22, "schedules_membership")(
          List(EventDraft.DelayedEmissionAfter(List(membershipDraft), 1_000L))
        )
      )
      _ <- assertRefusesBoot(
        writesAdmissionRows(23, "schedules_application")(
          List(EventDraft.DelayedEmissionAfter(List(applicationDraft), 1_000L))
        )
      )
      _ <- assertRefusesBoot(
        writesAdmissionRows(24, "deletes_bootstrap")(
          List(EventDraft.EntityDeleted(bootstrapName, Ref("bootstrap-1")))
        )
      )
    yield ()

  // validateState reorder: uniqueness check runs AFTER migrations
  // Direct check via the Migrations helper: hand it a pre-state with a unique-key violation that
  // a migration cleans up; the boot should succeed (proving validateState was deferred).
  // Easier than seeding a real log file with two conflicting events.

  @uniqueKeys("label")
  case class UniqueLabelTag(
      id: RefTo[UniqueLabelTag],
      createdAt: Instant,
      updatedAt: Instant,
      label: String
  ) extends Entity[UniqueLabelTag] derives MarcelCodec, MarcelEntity

  case class UniqueLabelTagLabel(label: String) extends PatchShape[UniqueLabelTag]
      derives PatchSchema

  case class UniqueSchema(tags: UniqueLabelTag)

  /** Picks the lexicographically-second row sharing the dup label and renames it, breaking the
    * conflict. Pre-migration: 2 rows with label="dup". Post-migration: one is "dup", one is
    * "dup-renamed".
    */
  object DedupLabel extends Migration[UniqueSchema]:
    val date = LocalDate.of(2026, 5, 6)
    val slug = "dedup_label"
    override def run(using
        db: TypedDb[UniqueSchema],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      val dups = db.tags.all.filter(_.label == "dup").sortBy(_.id.value)
      dups match
        case _ :: second :: _ =>
          List(
            EventDraft.updateEntity(
              Patch.of[UniqueLabelTagLabel](second.id).set(_.label, "dup-renamed")
            )
          )
        case _ => Nil

  test(
    "validateState runs AFTER migrations: a backfill that resolves a uniqueness violation lets boot succeed"
  ):
    // Hand-build a pre-replay RawDb that has two UniqueLabelTag rows sharing label="dup". With
    // validateState BEFORE migrations (the old order), boot would crash here. With it AFTER,
    // DedupLabel renames one row, then validateState passes.
    val tagEnt = MarcelEntity.of[UniqueLabelTag]
    val migrationEnt = MarcelEntity.of[MigrationRecord]
    val defs: Map[EntityName, EntityDef[?]] =
      Map(tagEnt.name -> tagEnt, migrationEnt.name -> migrationEnt)
    val preDb: RawDb = Map(
      tagEnt.name -> Map(
        Ref("a") -> Map(
          "id" -> io.circe.Json.fromString("a"),
          "createdAt" -> io.circe.Json.fromLong(1L),
          "updatedAt" -> io.circe.Json.fromLong(1L),
          "label" -> io.circe.Json.fromString("dup")
        ),
        Ref("b") -> Map(
          "id" -> io.circe.Json.fromString("b"),
          "createdAt" -> io.circe.Json.fromLong(2L),
          "updatedAt" -> io.circe.Json.fromLong(2L),
          "label" -> io.circe.Json.fromString("dup")
        )
      )
    )
    // Sanity: the pre-state IS in violation (proves the test is meaningful).
    assert(
      Uniqueness.validateState(defs, preDb).isLeft,
      "pre-migration db must violate uniqueness for this regression to mean anything"
    )
    Migrations
      .runAllPure(preDb, defs, List(DedupLabel))
      .map { case (afterDb, _) =>
        Uniqueness.validateState(defs, afterDb) match
          case Right(()) => ()
          case Left(err) =>
            fail(s"post-migration uniqueness should pass, got: ${OperationError.message(err)}")
        // And the rename actually happened on the second row.
        val tags = afterDb.getOrElse(tagEnt.name, Map.empty)
        val labels = tags.values.flatMap(_.get("label").flatMap(_.asString)).toSet
        assertEquals(labels, Set("dup", "dup-renamed"))
      }
