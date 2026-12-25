package marcel.test

import java.sql.DriverManager
import java.time.Instant

import cats.effect.IO
import io.circe.{Codec, Json}
import io.circe.syntax.*
import marcel.boot.*
import marcel.core.*
import marcel.evolution.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.{EventStore, Snapshot, SnapshotStore}
import marcel.schema.*
import marcel.server.*
import marcel.write.*
import marcel.effects.{
  Clock,
  CommandPortRegistry,
  EffectDeliveryMode,
  EffectStatus,
  ManualParkReason,
  ParkCause,
  TrackedEffect,
  TrackedEffectCodec
}
import marcel.jobs.TrackedJob
import marcel.async.JobPrincipal
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.nio.file.Path
import scala.concurrent.duration.*

/** Covers Stage C: `Projection.projectFrom` (fold-from-base), `SnapshotStore` (write/load + the
  * version-pin validation predicate, ephemeral exclusion), and the `Runtime` boot path
  * (snapshot+tail equals full replay; restart loads the snapshot + replays only the tail).
  */
class SnapshotSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  private def release(patch: Int): FrameworkVersion = FrameworkVersion.Release(1, 0, patch)

  private def env(id: String): EventEnvelope =
    EventEnvelope(id = EventId(id), t = Instant.EPOCH, txn = TxnId(s"txn-$id"), causation = None)

  private def created(entity: String, ref: String, name: String): Event =
    Event.EntityCreated(
      env(ref),
      EntityName(entity),
      Ref(ref),
      Map("name" -> Json.fromString(name)),
      Version(1)
    )

  private def updated(entity: String, ref: String, name: String): Event =
    Event.FieldUpdated(
      env(ref + "-u"),
      EntityName(entity),
      Ref(ref),
      Map("name" -> Json.fromString(name)),
      Version(1),
      None
    )

  private val sampleEvents: List[Event] =
    List(
      created("widget", "1", "alpha"),
      created("widget", "2", "beta"),
      updated("widget", "1", "alpha2"),
      created("gadget", "3", "gamma")
    )

  private val noDefs: Map[EntityName, EntityDef[?]] = Map.empty
  private val noMig: MigrationRegistry = MigrationRegistry.empty

  test("projectFrom(Map.empty, evs) == projectAll(evs)") {
    val viaFrom = Projection.projectFrom(Map.empty, sampleEvents, noDefs, noMig)
    val viaAll = Projection.projectAll(sampleEvents, noDefs, noMig)
    assertEquals(viaFrom, viaAll)
  }

  test("projectFrom(projectAll(prefix), tail) == projectAll(prefix ++ tail)") {
    for split <- List(0, 1, 2, 3, 4) do
      val (prefix, tail) = sampleEvents.splitAt(split)
      val base = Projection.projectAll(prefix, noDefs, noMig)
      val incremental = Projection.projectFrom(base, tail, noDefs, noMig)
      val full = Projection.projectAll(prefix ++ tail, noDefs, noMig)
      assertEquals(incremental, full, s"mismatch at split=$split")
  }

  private def freshSnapshotPath: IO[Path] =
    IO(JFiles.createTempFile("snapshot-spec-", ".json"))

  private val widgetEntities: List[EntityDef[?]] =
    List(
      EntityDef[Json](EntityName("widget"), Map("name" -> FieldDef.Str(required = true))),
      EntityDef[Json](EntityName("gadget"), Map("name" -> FieldDef.Str(required = true)))
    )

  test("write -> load round trip preserves the snapshot header + db") {
    val db = Projection.projectAll(sampleEvents, noDefs, noMig)
    for
      p <- freshSnapshotPath
      _ <- SnapshotStore.write(
        p,
        db,
        EventId("3"),
        Some(release(1)),
        "schema-hash-1",
        List("migB", "migA"),
        widgetEntities
      )
      loaded <- SnapshotStore.load(p)
    yield loaded match
      case None => fail("snapshot should load")
      case Some(snap) =>
        assertEquals(snap.formatVersion, SnapshotStore.FormatVersion)
        assertEquals(snap.frameworkVersion, Some(release(1)))
        assertEquals(snap.schemaHash, "schema-hash-1")
        assertEquals(snap.declaredMigrations, List("migA", "migB"), "declared migrations sorted")
        assertEquals(snap.cursor, EventId("3"))
        assertEquals(snap.db, db)
  }

  test("load returns None for a missing file") {
    for
      dir <- IO(JFiles.createTempDirectory("snapshot-spec-missing-"))
      loaded <- SnapshotStore.load(dir.resolve("does-not-exist.json"))
    yield assertEquals(loaded, None)
  }

  test("load returns None for a corrupt file (never throws)") {
    for
      p <- freshSnapshotPath
      _ <- IO(JFiles.writeString(p, "{ this is not valid json ]["))
      loaded <- SnapshotStore.load(p)
    yield assertEquals(loaded, None)
  }

  private def baseSnapshot: Snapshot =
    Snapshot(
      formatVersion = SnapshotStore.FormatVersion,
      frameworkVersion = Some(release(1)),
      schemaHash = "schema-hash-1",
      declaredMigrations = List("migA", "migB"),
      cursor = EventId("3"),
      db = Map.empty
    )

  test("isValid: all stamps match -> true") {
    assert(
      SnapshotStore.isValid(baseSnapshot, Some(release(1)), "schema-hash-1", Set("migA", "migB"))
    )
  }

  test("isValid: formatVersion mismatch -> false") {
    val stale = baseSnapshot.copy(formatVersion = SnapshotStore.FormatVersion + 1)
    assert(!SnapshotStore.isValid(stale, Some(release(1)), "schema-hash-1", Set("migA", "migB")))
  }

  test("isValid: frameworkVersion mismatch -> false") {
    assert(
      !SnapshotStore.isValid(baseSnapshot, Some(release(2)), "schema-hash-1", Set("migA", "migB"))
    )
  }

  test("isValid: a dev build of the same release is a different version -> false") {
    val devBuild = FrameworkVersion.parse("1.0.1+dev.0123456789ab")
    assert(!SnapshotStore.isValid(baseSnapshot, devBuild, "schema-hash-1", Set("migA", "migB")))
  }

  test("isValid: a jar-less run does not match a stamped snapshot -> false") {
    assert(!SnapshotStore.isValid(baseSnapshot, None, "schema-hash-1", Set("migA", "migB")))
  }

  test("isValid: schemaHash mismatch -> false") {
    assert(
      !SnapshotStore.isValid(
        baseSnapshot,
        Some(release(1)),
        "schema-hash-DIFFERENT",
        Set("migA", "migB")
      )
    )
  }

  test("isValid: declaredMigrations mismatch -> false") {
    // The snapshot was stamped with the DECLARED set {migA, migB} at write time. It must be
    // rejected whenever the running build's declared set differs — whether a migration was added
    // (a new {migA, migB, migC}, the common case: code shipped a fresh migration) or removed
    // ({migA}). Declared-vs-declared, so this fires only when the code's migration list actually
    // changed; it would NOT fire on a declared-but-unrun migration that happens to carry no marker.
    assert(
      !SnapshotStore.isValid(
        baseSnapshot,
        Some(release(1)),
        "schema-hash-1",
        Set("migA", "migB", "migC")
      ),
      "a snapshot stamped {migA, migB} must be rejected when the running declared set is {migA, migB, migC}"
    )
    assert(
      !SnapshotStore.isValid(baseSnapshot, Some(release(1)), "schema-hash-1", Set("migA")),
      "a snapshot stamped {migA, migB} must be rejected when a migration was removed ({migA})"
    )
  }

  test("write excludes @ephemeral entities but keeps @unbounded") {
    val ephemeralEntities: List[EntityDef[?]] =
      List(
        EntityDef[Json](EntityName("widget"), Map("name" -> FieldDef.Str(required = true))),
        EntityDef[Json](
          EntityName("cursor"),
          Map("name" -> FieldDef.Str(required = true)),
          ephemeral = true
        ),
        EntityDef[Json](
          EntityName("feed"),
          Map("name" -> FieldDef.Str(required = true)),
          unbounded = true
        )
      )
    val db: RawDb = Map(
      EntityName("widget") -> Map(Ref("1") -> Map("name" -> Json.fromString("a"))),
      EntityName("cursor") -> Map(Ref("2") -> Map("name" -> Json.fromString("ghost"))),
      EntityName("feed") -> Map(Ref("3") -> Map("name" -> Json.fromString("durable")))
    )
    for
      p <- freshSnapshotPath
      _ <- SnapshotStore.write(p, db, EventId("3"), None, "h", Nil, ephemeralEntities)
      loaded <- SnapshotStore.load(p)
    yield loaded match
      case None => fail("snapshot should load")
      case Some(snap) =>
        assert(snap.db.contains(EntityName("widget")), "durable entity kept")
        assert(snap.db.contains(EntityName("feed")), "unbounded entity kept")
        assert(!snap.db.contains(EntityName("cursor")), "ephemeral entity excluded")
  }

  test("SchemaHash.of is order-insensitive over the entity list") {
    assertEquals(SchemaHash.of(widgetEntities), SchemaHash.of(widgetEntities.reverse))
  }

  test("SchemaHash.of differs when a field is added") {
    val a = List(EntityDef[Json](EntityName("x"), Map("a" -> FieldDef.Str(required = true))))
    val b = List(
      EntityDef[Json](
        EntityName("x"),
        Map(
          "a" -> FieldDef.Str(required = true),
          "b" -> FieldDef.Num(required = false, kind = NumberKind.Decimal)
        )
      )
    )
    assertNotEquals(SchemaHash.of(a), SchemaHash.of(b))
  }

  test("SchemaHash.of differs when a flag changes (ephemeral)") {
    val a = List(EntityDef[Json](EntityName("x"), Map("a" -> FieldDef.Str(required = true))))
    val b = List(
      EntityDef[Json](
        EntityName("x"),
        Map("a" -> FieldDef.Str(required = true)),
        ephemeral = true
      )
    )
    assertNotEquals(SchemaHash.of(a), SchemaHash.of(b))
  }

  final case class CreateThingArgs(name: String) derives Codec.AsObject

  private val thingEntity = EntityName("thing")

  private object CreateThingSpec extends CommandSpec[Any, Unit, CreateThingArgs, Unit]:
    override val name: CommandName = CommandName("create_thing")
    def access: AccessRule[Any, Unit, CreateThingArgs, Unit] =
      AccessRule.public[Any, CreateThingArgs]
    def validate(args: CreateThingArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CreateThingArgs, db: TypedDb[Any]) =
      List(EventDraft.EntityCreated(thingEntity, Map("name" -> Json.fromString(args.name))))

  object CreateThing extends CommandHandler[Any, Unit, Any, CreateThingArgs, Unit](CreateThingSpec):
    def handle(args: CreateThingArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(
        List(
          EventDraft.EntityCreated(thingEntity, Map("name" -> Json.fromString(args.name)))
        )
      )

  private val thingDef =
    EntityDef[Json](name = thingEntity, fields = Map("name" -> FieldDef.Str(required = true)))

  private def opts(p: Path): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      dbPath = p,
      entities = List(thingDef),
      ports = (),
      handlers = List(CreateThing),
      // Force a snapshot write after the first run so the second run boots from it.
      snapshotMinEvents = 2,
      frameworkVersion = Some(release(3))
    )

  // Each app db gets its OWN temp directory, so the sibling `snapshot.json` (SnapshotStore.pathFor)
  // is per-test and never collides with another test's snapshot in a shared temp dir.
  private def freshDbPath: IO[Path] =
    IO(JFiles.createTempDirectory("snapshot-spec-db-").resolve("app.db"))

  private def rows(db: RawDb, entity: EntityName): Map[Ref, Map[String, Json]] =
    db.getOrElse(entity, Map.empty)

  test("snapshotMinEvents=2: restart loads the snapshot, folds only the tail, equals full replay") {
    // A thing-create event appended directly to the store AFTER the snapshot cursor, simulating
    // events that arrived after the snapshot was captured. On restart these form the tail the boot
    // folds onto the snapshot db. The id sorts after a runtime-minted UUIDv7 only if it is itself a
    // high value; we just need it absent from the snapshot, which it is (written post-snapshot).
    def tailCreate(id: String, name: String): Event =
      Event.EntityCreated(
        EventEnvelope(
          id = EventId(id),
          t = Instant.ofEpochMilli(1L),
          txn = TxnId(s"txn-$id"),
          causation = None
        ),
        thingEntity,
        Ref(id),
        Map("name" -> Json.fromString(name)),
        Version(1)
      )

    for
      p <- freshDbPath
      // First run: append two durable commands, then close. The finalizer writes a snapshot at the
      // shutdown cursor (live count 4 events >= threshold 2).
      _ <- Runtime.create(opts(p)).use { rt =>
        rt.invoke(CreateThing, CreateThingArgs("alpha"), clientReqId = ClientReqId("c1")) *>
          rt.invoke(CreateThing, CreateThingArgs("beta"), clientReqId = ClientReqId("c2")).void
      }
      snapAfter <- SnapshotStore.load(SnapshotStore.pathFor(p))
      _ = assert(snapAfter.isDefined, "finalizer must have written a snapshot at threshold")
      // Two thing rows are folded into the snapshot db (ephemeral excluded, this entity is durable).
      _ = assertEquals(
        snapAfter.get.db.getOrElse(thingEntity, Map.empty).size,
        2,
        "snapshot db holds the two durable rows"
      )
      // Append one more durable event directly to the store, AFTER the snapshot cursor.
      _ <- EventStore.appendTo(p)(List(tailCreate("zzz-tail-1", "gamma")))
      // Second run: boots over the store + snapshot. It loads the snapshot, finds the snapshot
      // cursor in the log, and folds ONLY the tail (the one post-cursor event) onto the snapshot db.
      reopened <- Runtime.create(opts(p)).use(_.state)
      // Reference: a genuine FULL replay — delete the snapshot so boot can't use it.
      _ <- IO(JFiles.deleteIfExists(SnapshotStore.pathFor(p)))
      reference <- Runtime.create(opts(p)).use(_.state)
    yield
      assertEquals(rows(reopened, thingEntity).size, 3, "2 from snapshot + 1 from the folded tail")
      assertEquals(reopened, reference, "snapshot+tail boot equals full-replay boot")
  }

  test("boot replays a 111.0.1 park instead of loading its format-2 snapshot row") {
    val effectId = RefTo[TrackedEffect]("te-abc")
    val parkWrittenBy111 =
      """{"kind":"effect.needs-reconciliation","id":"park-1","t":250,"txn":"txn-3",""" +
        """"causation":null,"trackedEffectId":"te-abc","attemptNumber":1,""" +
        """"reason":"provider outcome unknown","detectedAt":250,"recovery":null}"""
    val log = List(
      Event.EffectRequested(
        EventEnvelope(EventId("req-1"), Instant.ofEpochMilli(100L), TxnId("txn-1"), None),
        effectId,
        "X",
        EffectDeliveryMode.AtMostOnce,
        None,
        Json.obj(),
        Nil,
        JobPrincipal.anonymous
      ),
      Event.EffectAttempted(
        EventEnvelope(EventId("att-1"), Instant.ofEpochMilli(200L), TxnId("txn-2"), None),
        effectId,
        1,
        RefTo[TrackedJob]("job-abc"),
        1,
        Instant.ofEpochMilli(200L)
      )
    )
    def withoutParkReason(row: Map[String, Json]): Map[String, Json] =
      row.updatedWith("status")(
        _.map(_.mapObject(_.mapValues(_.mapObject(_.remove("parkReason")))))
      )
    for
      p <- freshDbPath
      _ <- EventStore.appendTo(p)(log)
      _ <- IO.blocking(insertRawPayload(p, "park-1", parkWrittenBy111))
      _ <- Runtime.create(opts(p)).use(_.state)
      written <- SnapshotStore.load(SnapshotStore.pathFor(p))
      snapshot = written.getOrElse(fail("expected a snapshot"))
      trackedEffects = EntityName("trackedEffect")
      formatTwo = snapshot.copy(
        formatVersion = 2,
        db = snapshot.db.updatedWith(trackedEffects)(
          _.map(_.view.mapValues(withoutParkReason).toMap)
        )
      )
      _ <- IO(JFiles.writeString(SnapshotStore.pathFor(p), formatTwo.asJson.noSpaces))
      reopened <- Runtime.create(opts(p)).use(_.state)
      payloads <- EventStore.readAllPayloads(p)
    yield
      assertEquals(
        TrackedEffectCodec.decodeFromMap(reopened(trackedEffects)(effectId.toRef)).map(_.status),
        Right(
          EffectStatus.NeedsManualReconciliation(
            ManualParkReason.Unconsultable(ParkCause.Unrecorded),
            "provider outcome unknown",
            Instant.ofEpochMilli(250L)
          )
        )
      )
      assert(payloads.contains(parkWrittenBy111), payloads.mkString("\n"))
  }

  private def insertRawPayload(path: Path, id: String, payload: String): Unit =
    val connection = DriverManager.getConnection(s"jdbc:sqlite:$path")
    try
      val insert = connection.prepareStatement("INSERT INTO events (id, payload) VALUES (?, ?)")
      try
        insert.setString(1, id)
        insert.setString(2, payload)
        insert.executeUpdate(): Unit
      finally insert.close()
    finally connection.close()

  test("snapshot below threshold: nothing is written (no snapshot file)") {
    for
      p <- freshDbPath
      _ <- Runtime
        .create(opts(p).copy(snapshotMinEvents = Int.MaxValue))
        .use { rt =>
          rt.invoke(CreateThing, CreateThingArgs("alpha"), clientReqId = ClientReqId("c1")).void
        }
      snap <- SnapshotStore.load(SnapshotStore.pathFor(p))
    yield assertEquals(snap, None, "below threshold writes no snapshot")
  }
