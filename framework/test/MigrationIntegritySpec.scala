package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.syntax.*
import io.circe.{Encoder, Json}
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.policy.*
import marcel.runtime.*
import marcel.server.*
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import java.time.LocalDate
import scala.concurrent.duration.*

/** Covers `Runtime.assertNoMissingMigrations` and the related lex-order invariant: migrations are
  * immutable once shipped, so the boot path crashes loud if `MigrationRecord.all` references a name
  * that isn't on `AppMain.migrations` anymore. The check is the only line of defense — the compiler
  * can't see what migrations USED to exist.
  */
class MigrationIntegritySpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  // Minimal domain so we can ship a Migration that writes a marker. The
  // Migration emits no extra events — only the marker — so its run is the
  // schema-only path (`run = Nil`).

  case class Widget(
      id: RefTo[Widget],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[Widget] derives MarcelCodec, MarcelEntity

  case class Schema(widgets: Widget)

  object FirstMigration extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 1)
    val slug = "first"

  object SecondMigration extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 2)
    val slug = "second"

  object AddsColor extends Migration[Schema]:
    val date = LocalDate.of(2026, 5, 3)
    val slug = "adds_color"
    override val schemaEvolutions: List[SchemaEvolution] = List(
      SchemaEvolution(
        MarcelEntity.of[Widget].name,
        List(SchemaEvolutionStep.AddField("color", "red".asJson))
      )
    )

  private def freshLog: IO[Path] =
    IO(JFiles.createTempFile("integrity-spec-", ".db"))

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

  // Boot crashes when a previously-applied migration disappears from the code

  test("boot crashes with a clear message if a recorded migration is missing from the code"):
    for
      logPath <- freshLog
      _ <- Runtime.create(opts(logPath, List(FirstMigration))).use(_.state)
      attempted <- Runtime.create(opts(logPath, Nil)).use(_.state).attempt
    yield attempted match
      case Left(thr) =>
        val msg = thr.getMessage
        assert(
          msg.contains("2026-05-01_first"),
          s"error must name the missing migration; got: $msg"
        )
        assert(
          msg.contains("missing"),
          s"error should mention 'missing'; got: $msg"
        )
        assert(
          msg.contains("immutable"),
          s"error should explain the immutability rule; got: $msg"
        )
      case Right(_) =>
        fail("boot should have crashed because the recorded migration is no longer declared")

  private object EmptiedColor extends Migration[Schema]:
    val date = AddsColor.date
    val slug = AddsColor.slug

  // Its row has no color, which the migration gives only to older events.
  private val withoutColor =
    EventDraft.EntityCreated(MarcelEntity.of[Widget].name, Map("name" -> "one".asJson))

  private def colorsOnceReturnedAfter(between: Path => IO[Unit]): IO[Iterable[Option[Json]]] =
    for
      logPath <- freshLog
      _ <- release(logPath, List(AddsColor)).use(_.append(withoutColor))
      _ <- between(logPath)
      rows <- release(logPath, List(AddsColor)).use(_.state.map(rowsInMemory))
    yield rows(MarcelEntity.of[Widget].name).values.map(_.get("color"))

  private def release(path: Path, migrations: List[Migration[?]]) =
    val build = Right(TestBuild("one"))
    Runtime.create(opts(path, migrations).copy(buildFingerprint = _ => IO.pure(build)))

  test("tables that an earlier release left when it refused to boot are not gone on from"):
    colorsOnceReturnedAfter(path =>
      release(path, Nil).use_.attempt.map(refused => assert(refused.isLeft, refused))
    ).map(assertEquals(_, List(None)))

  test("tables of a release that emptied a migration are not gone on from once it is back"):
    colorsOnceReturnedAfter(release(_, List(EmptiedColor)).use_).map(assertEquals(_, List(None)))

  // Boot succeeds when every recorded marker is still in the declared list

  test("re-boot with the same migration list passes the integrity check"):
    for
      logPath <- freshLog
      _ <- Runtime.create(opts(logPath, List(FirstMigration))).use(_.state)
      // Re-declaring the same migration: marker still recognized, no crash.
      _ <- Runtime.create(opts(logPath, List(FirstMigration))).use(_.state)
    yield ()

  // Appending a new migration runs ONLY the new one

  test("appending a new migration on a fresh boot runs only the new one (older one is skipped)"):
    for
      logPath <- freshLog
      _ <- Runtime.create(opts(logPath, List(FirstMigration))).use(_.state)
      finalDb <- Runtime
        .create(opts(logPath, List(FirstMigration, SecondMigration)))
        .use(_.state.map(rowsInMemory))
    yield
      val applied = finalDb
        .get(MarcelEntity.of[MigrationRecord].name)
        .map(_.values.flatMap(_.get("name").flatMap(_.asString)).toSet)
        .getOrElse(Set.empty)
      assertEquals(
        applied,
        Set("2026-05-01_first", "2026-05-02_second"),
        "both migrations should be recorded; FirstMigration must not have re-run"
      )

  // Integrity check fires BEFORE pending-migration run — even a fresh log with
  // a fresh declared list still passes (no recorded markers yet).

  test("first boot on an empty log skips the integrity check trivially"):
    for
      logPath <- freshLog
      _ <- Runtime.create(opts(logPath, List(FirstMigration, SecondMigration))).use(_.state)
    yield ()

  test("migration marker reads decode the complete typed record"):
    val record = Map(
      "id" -> Json.fromString("migration-1"),
      "createdAt" -> Json.fromLong(10L),
      "updatedAt" -> Json.fromLong(10L),
      "name" -> Json.fromString("2026-05-01_first")
    )
    val db = Map(
      MarcelEntity.of[MigrationRecord].name -> Map(Ref("migration-1") -> record)
    )

    assertEquals(Runtime.appliedMigrationNames(db), Set("2026-05-01_first"))

  test("migration marker reads reject malformed stored records"):
    val malformed = Map("name" -> Json.fromString("2026-05-01_first"))
    val db = Map(
      MarcelEntity.of[MigrationRecord].name -> Map(Ref("migration-1") -> malformed)
    )

    intercept[IllegalStateException](Runtime.appliedMigrationNames(db))
