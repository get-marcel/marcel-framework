package marcel.test

import java.time.{Instant, LocalDate}
import java.util.concurrent.atomic.AtomicReference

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
import marcel.write.*
import marcel.effects.{Clock, CommandPortRegistry, IdempotentWriteEffect, Random, ReadEffect}
import marcel.i18n.TestMessages
import marcel.jobs.{JobCtx, JobError, SingleStepJobHandler}
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import scala.concurrent.duration.*

class DbBasisSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 10.seconds

  case class Thing(
      id: RefTo[Thing],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[Thing] derives MarcelCodec, MarcelEntity

  private given thingDef: EntityDef[Thing] = MarcelEntity.of[Thing]
  private val defs: Map[EntityName, EntityDef[?]] = Map(thingDef.name -> thingDef)

  private final class SeenBases:
    val handler = new AtomicReference[Option[DbBasis]](None)
    val writeRule = new AtomicReference[Option[DbBasis]](None)
    val invariant = new AtomicReference[Option[DbBasis]](None)
    val constraintBefore = new AtomicReference[Option[DbBasis]](None)
    val constraintAfter = new AtomicReference[Option[DbBasis]](None)
    val job = new AtomicReference[Option[DbBasis]](None)

  private def basisJson(basis: DbBasis): Json = basis match
    case DbBasis.At(cursor) => Json.fromString(cursor.value)
    case DbBasis.Detached => Json.Null

  final case class NoArgs() derives Codec.AsObject

  private object BasisQuerySpec extends QuerySpec[Any, Unit, NoArgs, Unit, Json]:
    override val name: QueryName = QueryName("basis")
    def access: AccessRule[Any, Unit, NoArgs, Unit] = AccessRule.public[Any, NoArgs]

  private object BasisQuery
      extends ServerQueryHandler[Any, Unit, Any, NoArgs, Unit, Json](BasisQuerySpec):
    def run(args: NoArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(basisJson(db.basis))

  final case class AddThingArgs(name: String) derives Codec.AsObject

  private object AddThingSpec extends CommandSpec[Any, Unit, AddThingArgs, Unit]:
    override val name: CommandName = CommandName("add_thing")
    def access: AccessRule[Any, Unit, AddThingArgs, Unit] = AccessRule.public[Any, AddThingArgs]
    def validate(args: AddThingArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: AddThingArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private final class AddThingHandler(seen: SeenBases)
      extends CommandHandler[Any, Unit, Any, AddThingArgs, Unit](AddThingSpec):
    def handle(args: AddThingArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      seen.handler.set(Some(db.basis))
      Right(List(thingCreated(args.name)))

  private def thingCreated(name: String): EventDraft =
    EventDraft.EntityCreated(thingDef.name, Map("name" -> Json.fromString(name)))

  private def recordingWriteRules(seen: SeenBases) =
    WriteRules.unsafe[Any, Unit](
      WriteRule.of[Any, Unit, Thing](
        AccessRule.when[Any, Unit, Thing] { (_, ctx) =>
          seen.writeRule.set(Some(ctx.db.basis))
          true
        }
      )
    )

  private def recordingInvariants(seen: SeenBases): InvariantSet =
    Invariants.unsafe(
      Invariant.row[Thing](TestMessages.text("never violated")) { (_, db) =>
        seen.invariant.set(Some(db.basis))
        true
      }
    )

  private def recordingConstraints(seen: SeenBases): WriteConstraintSet =
    WriteConstraintSet(
      WriteConstraint.on[Thing]("record-basis", "RECORD_BASIS") { context =>
        seen.constraintBefore.set(Some(context.before.basis))
        seen.constraintAfter.set(Some(context.after.basis))
        WriteConstraint.accept
      }
    )

  final case class BasisJob(label: String) derives Codec.AsObject

  private final class BasisJobHandler(seen: SeenBases)
      extends SingleStepJobHandler[Any, Unit, BasisJob]("BasisJob"):
    def handle(job: BasisJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      seen.job.set(Some(db.basis))
      Right(Nil)

  private final class RecordingMigration(
      override val slug: String,
      seen: AtomicReference[Option[DbBasis]]
  ) extends Migration[Any]:
    def date: LocalDate = LocalDate.of(2026, 11, 10)
    override def run(using
        db: TypedDb[Any],
        clock: Clock,
        random: Random,
        cap: ReadEffect
    ): List[EventDraft] =
      seen.set(Some(db.basis))
      List(thingCreated(slug))

  private def runtimeOptions(
      seen: SeenBases,
      path: Path
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      dbPath = path,
      entities = List(thingDef),
      ports = (),
      handlers = List(new AddThingHandler(seen)),
      queries = List(BasisQuery),
      writePolicy = recordingWriteRules(seen),
      invariants = recordingInvariants(seen),
      writeConstraints = recordingConstraints(seen),
      jobHandlers = List(new BasisJobHandler(seen))
    )

  private val freshPath: IO[Path] = IO(JFiles.createTempFile("db-basis-spec-", ".db"))

  private def withRuntime[A](seen: SeenBases)(use: Runtime[IO, Unit, Unit, Unit] => IO[A]): IO[A] =
    freshPath.flatMap(path => Runtime.create(runtimeOptions(seen, path)).use(use))

  private def addThing(runtime: Runtime[IO, Unit, Unit, Unit]): IO[Commit] =
    runtime.invokeByNameCommit(
      AddThingSpec.name,
      Json.obj("name" -> Json.fromString("first")),
      clientReqId = ClientReqId.fresh()
    )

  private def awaitLog(
      path: Path,
      isComplete: List[Event] => Boolean,
      remaining: Int = 100
  ): IO[List[Event]] =
    EventStore.readAll(path).flatMap { log =>
      if isComplete(log) then IO.pure(log)
      else if remaining <= 0 then IO.raiseError(new RuntimeException("the log never completed"))
      else IO.sleep(20.millis) *> awaitLog(path, isComplete, remaining - 1)
    }

  private def cursorBefore(log: List[Event], txn: TxnId): EventId =
    log.takeWhile(_.envelope.txn != txn).last.envelope.id

  test("a command, its write rules, invariants and constraints read its base cursor"):
    val seen = SeenBases()
    withRuntime(seen) { runtime =>
      for
        seed <- addThing(runtime)
        commit <- addThing(runtime)
      yield
        val base = Some(DbBasis.At(commit.baseCursor))
        assertEquals(commit.baseCursor, seed.cursor)
        assertEquals(seen.handler.get, base)
        assertEquals(seen.writeRule.get, base)
        assertEquals(seen.invariant.get, base)
        assertEquals(seen.constraintBefore.get, base)
        assertEquals(seen.constraintAfter.get, base)
    }

  test("the state after a commit sits at the commit's new cursor"):
    withRuntime(SeenBases()) { runtime =>
      for
        commit <- addThing(runtime)
        current <- runtime.currentDb
      yield
        assertNotEquals(commit.cursor, commit.baseCursor)
        assertEquals(current.basis, DbBasis.At(commit.cursor))
    }

  test("a server query reads the writer's state at its cursor"):
    withRuntime(SeenBases()) { runtime =>
      for
        commit <- addThing(runtime)
        answer <- runtime.invokeQueryByName(BasisQuerySpec.name, Json.obj())
      yield assertEquals(answer, Right(Json.fromString(commit.cursor.value)))
    }

  test("a job handler reads the state at the cursor its attempt commits on"):
    val seen = SeenBases()
    freshPath.flatMap(path =>
      Runtime.create(runtimeOptions(seen, path)).use { runtime =>
        for
          now <- IO.realTime.map(millis => Instant.ofEpochMilli(millis.toMillis))
          _ <- runtime.append(
            EventDraft.JobRequested(
              jobType = "BasisJob",
              payload = BasisJob("first").asJson,
              context = Nil,
              runAt = now,
              groupKey = "basis"
            )
          )
          log <- awaitLog(path, _.exists(_.isInstanceOf[Event.JobSucceeded]))
        yield
          val succeeded = log.collectFirst { case event: Event.JobSucceeded => event }.get
          assertEquals(seen.job.get, Some(DbBasis.At(cursorBefore(log, succeeded.envelope.txn))))
      }
    )

  test("each migration batch reads the cursor the previous batch left"):
    val seenFirst = new AtomicReference[Option[DbBasis]](None)
    val seenSecond = new AtomicReference[Option[DbBasis]](None)
    val migrations = List(
      RecordingMigration("a_first", seenFirst),
      RecordingMigration("b_second", seenSecond)
    )
    for
      path <- freshPath
      _ <- Runtime.create(runtimeOptions(SeenBases(), path)).use(addThing)
      replayCursor <- EventStore.readAll(path).map(_.last.envelope.id)
      _ <- Runtime
        .create(runtimeOptions(SeenBases(), path).copy(migrations = migrations))
        .use(_ => IO.unit)
      log <- EventStore.readAll(path)
    yield
      val secondBatch = log.collectFirst {
        case event: Event.EntityCreated if event.data.get("name").contains("b_second".asJson) =>
          event.envelope.txn
      }.get
      assertEquals(seenFirst.get, Some(DbBasis.At(replayCursor)))
      assertEquals(seenSecond.get, Some(DbBasis.At(cursorBefore(log, secondBatch))))

  test("boot validation reads the replayed state at the replay cursor"):
    val seen = SeenBases()
    for
      path <- freshPath
      _ <- Runtime.create(runtimeOptions(SeenBases(), path)).use(addThing)
      replayCursor <- EventStore.readAll(path).map(_.last.envelope.id)
      _ <- Runtime.create(runtimeOptions(seen, path)).use(_ => IO.unit)
    yield assertEquals(seen.invariant.get, Some(DbBasis.At(replayCursor)))

  type Schema = (things: Thing)

  private object BasisReadPolicy extends ReadPolicy[Schema]:
    type AuthContext = DbBasis
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): DbBasis = db.basis
    def rules: ReadRules[Schema, DbBasis] =
      ReadRules.exhaustive[Schema, DbBasis](
        ReadRuleEntry.of[Schema, DbBasis, Thing](ReadRule.public)
      )

  test("read rules see a commit's after-state at the commit's cursor"):
    val baseCursor = EventId("0198b0b0-0000-7000-8000-000000000001")
    val nextCursor = EventId("0198b0b0-0000-7000-8000-000000000002")
    val created = Event.EntityCreated(
      EventEnvelope(nextCursor, Instant.EPOCH, TxnId("txn-1"), causation = None),
      thingDef.name,
      Ref("thing-1"),
      Map("name" -> Json.fromString("first")),
      Version(1)
    )
    val (previousAuthContext, previous) =
      BasisReadPolicy.visibleState(None, CommittedState(Map.empty, baseCursor, None).db, defs)
    val after = Projection.applyEvent(Map.empty, created, defs)
    val commit = Commit(List(created), Map.empty, after, baseCursor, nextCursor)
    val (_, nextAuthContext, _) =
      BasisReadPolicy.patchForCommit(
        None,
        previousAuthContext,
        previous,
        commit,
        defs
      )
    assertEquals(nextAuthContext, DbBasis.At(nextCursor))
