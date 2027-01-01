package marcel.test

import java.nio.file.{Files, Path}
import java.sql.DriverManager
import java.time.Instant

import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.async.*
import marcel.boot.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.evolution.MigrationRecord
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.{EventStore, LoggedEvents, Shipper}
import marcel.server.*
import marcel.codec.Codecs.given
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite
import org.scalacheck.Gen
import org.scalacheck.rng.Seed

import scala.compiletime.constValueTuple
import scala.concurrent.duration.*
import scala.deriving.Mirror
import scala.util.Using
import marcel.i18n.TestMessages

class RecordHistoryReadSpec extends CatsEffectSuite:
  import EntityHistorySpec.*

  override val munitIOTimeout: Duration = 60.seconds

  private val frozen =
    Files
      .readString(Path.of("framework/test/resources/entity-history-85.0.2.ndjson"))
      .linesIterator
      .filter(_.nonEmpty)
      .toList
      .map(line => decode[Event](line).fold(error => fail(s"$error: $line"), identity))

  private val firstTask = RefTo[Task]("01a1c1fe-e00a-7b02-8b2a-18b026f5b4cb")
  private val userDef = MarcelEntity.of[User]

  private def freshPath: IO[Path] = IO(Files.createTempFile("record-history-read-", ".db"))

  private def stored(events: List[Event]): IO[Path] =
    freshPath.flatTap(path => EventStore.appendTo(path)(events))

  private def ids(events: List[Event]): List[String] = events.map(_.envelope.id.value)

  private def readsMatchSelection(store: EventStore, events: List[Event]): IO[Unit] =
    events.indices.toList.traverse_ { index =>
      val prefix = events.take(index + 1)
      val cursor = prefix.last.envelope.id
      val tasks = (firstTask :: taskRefs).traverse_ { task =>
        store.readRecordHistory(taskDef, task, cursor).map { read =>
          assertEquals(ids(read), ids(selected(prefix, taskDef, task)), s"task $task at $index")
          assertEquals(
            EntityHistory.of(taskDef, task, read, registry),
            EntityHistory.of(taskDef, task, prefix, registry)
          )
        }
      }
      val user = store.readRecordHistory(userDef, alice, cursor).map { read =>
        assertEquals(ids(read), ids(selected(prefix, userDef, alice)), s"user at $index")
        assertEquals(
          EntityHistory.of(userDef, alice, read, registry),
          EntityHistory.of(userDef, alice, prefix, registry)
        )
      }
      tasks *> user
    }

  test("a frozen task's read is its events and the commands and job that caused them"):
    stored(frozen)
      .flatMap(path =>
        EventStore.open(path).use(_.readRecordHistory(taskDef, firstTask, frozen.last.envelope.id))
      )
      .map(read =>
        assertEquals(ids(read), ids(List(6, 7, 8, 9, 10, 11, 13, 16, 17, 18, 22, 23).map(frozen)))
      )

  test("a user's read includes the scope grants and the migrations that made them"):
    stored(frozen)
      .flatMap(path =>
        EventStore.open(path).use(_.readRecordHistory(userDef, alice, frozen.last.envelope.id))
      )
      .map(read => assertEquals(ids(read), ids(List(0, 1, 2, 3).map(frozen))))

  test("at every cursor of the frozen log the read is exactly the selected rows"):
    stored(frozen).flatMap(path => EventStore.open(path).use(readsMatchSelection(_, frozen)))

  test("at every cursor of generated logs the read is exactly the selected rows"):
    (1L to 25L).toList.traverse_ { seed =>
      val events = logGen.pureApply(Gen.Parameters.default, Seed(seed)).events.toList
      stored(events).flatMap(path => EventStore.open(path).use(readsMatchSelection(_, events)))
    }

  test("the empty cursor reads nothing and an unknown cursor fails"):
    stored(frozen).flatMap(path =>
      EventStore.open(path).use { store =>
        for
          empty <- store.readRecordHistory(taskDef, firstTask, EventId.logStart)
          unknown <- store.readRecordHistory(taskDef, firstTask, EventId("missing")).attempt
        yield
          assertEquals(empty, Nil)
          assertEquals(
            unknown.left.map(_.getMessage),
            Left(s"history cursor missing is not in the event store at $path")
          )
      }
    )

  private def migrated(rowCount: Int): List[Event] =
    val marker = MarcelEntity.of[MigrationRecord].name
    (1 to rowCount + 1).toList.map { index =>
      val envelope =
        EventEnvelope(EventId(s"e$index"), Instant.EPOCH, TxnId("migration"), causation = None)
      val (entity, data) =
        if index > rowCount then (marker, Map("name" -> "Add rows".asJson))
        else (taskDef.name, Map("title" -> "a".asJson))
      Event.EntityCreated(envelope, entity, Ref(s"r$index"), data, Version(1))
    }

  private def damageBlocks(path: Path, filter: String): IO[Unit] = IO.blocking(
    Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path"))(connection =>
      Using.resource(connection.createStatement())(
        _.executeUpdate(s"UPDATE event_blocks SET body = x'FFFF' WHERE $filter"): Unit
      )
    )
  )

  test("the history of a record made by a large migration reads its block and the marker's"):
    val events = migrated(rowCount = 320)
    for
      path <- stored(events)
      _ <- damageBlocks(path, "last_seq NOT IN (32, 321)")
      read <- EventStore
        .open(path)
        .use(_.readRecordHistory(taskDef, RefTo("r1"), events.last.envelope.id))
    yield assertEquals(ids(read), List("e1", "e321"))

  test("an operator read of one record stops at its limit"):
    val record = Runtime.OperatorEventFilter.EntityInstance(taskDef.name.value, "r1")
    val created = migrated(rowCount = 1).head
    val events = created :: (1 to 3).toList.map { index =>
      val envelope = created.envelope.copy(id = EventId(s"update-$index"))
      Event.FieldUpdated(envelope, taskDef.name, Ref("r1"), Map.empty, Version(1))
    }
    for
      path <- freshPath
      read <- EventStore.open(path).use { store =>
        events
          .traverse_(event => store.append(List(event))) *> damageBlocks(path, "last_seq > 2") *>
          store.readAdminPage(events.last.envelope.id, Runtime.OperatorEventLogQuery(2, record))
      }
    yield assertEquals(read, List(1L -> events.head, 2L -> events(1)))

  test("every event variant is read exactly when the history selection selects it"):
    stored(everyVariant).flatMap(path =>
      EventStore.open(path).use { store =>
        val cursor = everyVariant.last.envelope.id
        (
          store.readRecordHistory(taskDef, variantTask, cursor),
          store.readRecordHistory(userDef, alice, cursor)
        ).mapN { (task, user) =>
          assertEquals(everyVariant.map(_.productPrefix).toSet, variantNames[Event])
          assertEquals(
            ids(task),
            List("command", "job-requested", "created", "updated", "deleted", "marker")
          )
          assertEquals(ids(task), ids(selected(everyVariant, taskDef, variantTask)))
          assertEquals(ids(user), List("command", "granted", "revoked"))
          assertEquals(ids(user), ids(selected(everyVariant, userDef, alice)))
        }
      }
    )

  test("the runtime's read sees a local commit whose canonical upload has not finished"):
    val member = EntityDef[Json](EntityName("member"), Map("name" -> FieldDef.Str(required = true)))
    val tail = Runtime.OperatorEventLogQuery(100, Runtime.OperatorEventFilter.Tail(None))
    for
      path <- freshPath
      shipStarted <- Deferred[IO, Unit]
      releaseShip <- Deferred[IO, Unit]
      shipper = new Shipper:
        def ship(logged: LoggedEvents) =
          shipStarted.complete(()).void *> releaseShip.get
      options = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(member),
        commandPorts = CommandPortRegistry(()),
        ports = (),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        startJobWorker = false,
        shipperOverride = Some(shipper)
      )
      observed <- Runtime.create(options).use { runtime =>
        for
          append <- runtime
            .appendBatch(List(EventDraft.EntityCreated(member.name, Map("name" -> "Ana".asJson))))
            .start
          _ <- shipStarted.get.timeout(5.seconds)
          local <- EventStore.readAll(path)
          created = local.collect { case created: Event.EntityCreated => created }.last
          durable <- runtime.durableEventPage(tail)
          read <- runtime.recordHistoryEvents(
            member,
            RefTo[Json](created.ref.value),
            created.envelope.id
          )
          _ <- releaseShip.complete(())
          _ <- append.joinWithNever
          shipped <- runtime.durableEventPage(tail)
        yield (created, durable, read, shipped)
      }
    yield
      val (created, durable, read, shipped) = observed
      assert(!durable.events.map(_.event).contains(created), durable)
      assertEquals(read, List(created))
      assert(shipped.events.map(_.event).contains(created), shipped)

  private inline def variantNames[T](using mirror: Mirror.SumOf[T]): Set[String] =
    constValueTuple[mirror.MirroredElemLabels].toList.map(_.toString).toSet

  private val variantTask = RefTo[Task]("variant-task")

  private val everyVariant: List[Event] =
    val at = Instant.ofEpochMilli(1_800_000_000_000L)
    def envelope(id: String, causation: Option[String] = None, txn: Option[String] = None) =
      EventEnvelope(
        EventId(id),
        at,
        TxnId(txn.getOrElse(s"txn-$id")),
        causation.map(CausationId(_))
      )
    val task = variantTask.toRef
    val job = RefTo[TrackedJob]("job")
    val effect = RefTo[TrackedEffect]("effect")
    val migration = MarcelEntity.of[MigrationRecord].name
    val scopes = Set(PermissionScope("reviewer"))
    val error = OperationError.Form("code", TestMessages.text("message"))
    List(
      Event.CommandInvoked(
        envelope("command"),
        CommandName("Edit"),
        Map.empty,
        None,
        ClientReqId("a")
      ),
      Event.CommandRejected(
        envelope("rejected", Some("command")),
        CommandName("Edit"),
        Map.empty,
        None,
        List(error),
        ClientReqId("b")
      ),
      Event.JobRequested(
        envelope("job-requested", Some("command")),
        job,
        "EditJob",
        Json.obj(),
        List(task),
        at,
        "",
        0,
        JobPrincipal.unprivilegedSystem
      ),
      Event
        .JobMaterialized(envelope("job-materialized", Some("job")), job, Json.obj(), 1, "", "", at),
      Event.JobSkipped(envelope("job-skipped", Some("job")), job, "", at),
      Event.JobAttempted(envelope("job-attempted", Some("job")), job, 1, None, at, None),
      Event.JobLeaseRenewed(envelope("job-lease-renewed", Some("job")), job, 1, "", at, at, at),
      Event.JobSucceeded(envelope("job-succeeded", Some("job")), job, 1, at),
      Event.JobFailed(envelope("job-failed", Some("job")), job, 1, "", at, None),
      Event.JobCancelled(envelope("job-cancelled", Some("job")), job, "", at),
      Event.EntityCreated(
        envelope("created", Some("command")),
        taskDef.name,
        task,
        Map.empty,
        Version(1)
      ),
      Event
        .FieldUpdated(envelope("updated", Some("job")), taskDef.name, task, Map.empty, Version(1)),
      Event.EntityCreated(
        envelope("other", Some("command")),
        taskDef.name,
        Ref("other"),
        Map.empty,
        Version(1)
      ),
      Event.EntityDeleted(
        envelope("deleted", txn = Some("migration")),
        taskDef.name,
        task,
        Version(1)
      ),
      Event.EntityCreated(
        envelope("marker", txn = Some("migration")),
        migration,
        Ref("m"),
        Map.empty,
        Version(1)
      ),
      Event.EntityCreated(envelope("other-marker"), migration, Ref("n"), Map.empty, Version(1)),
      Event.UserScopesGranted(envelope("granted"), alice, scopes),
      Event.UserScopesRevoked(envelope("revoked", Some("command")), alice, scopes),
      Event
        .AppEventProduced(envelope("app-event", Some("command")), "Edited", Json.obj(), List(task)),
      Event.EffectRequested(
        envelope("effect-requested", Some("command")),
        effect,
        "Notify",
        EffectDeliveryMode.AtMostOnce,
        None,
        Json.obj(),
        List(task),
        JobPrincipal.unprivilegedSystem
      ),
      Event.EffectMaterialized(envelope("effect-materialized"), effect, Json.obj(), 1, "", "", at),
      Event.EffectSkipped(envelope("effect-skipped"), effect, "", at),
      Event.EffectAttempted(envelope("effect-attempted"), effect, 1, job, 1, at),
      Event.EffectAttemptSucceeded(envelope("effect-succeeded"), effect, 1, at),
      Event.EffectLocalCompletionRejected(envelope("effect-rejected"), effect, 1, "", at),
      Event.EffectAttemptFailed(envelope("effect-failed"), effect, 1, "", at, None, false),
      Event.EffectDispatchFailed(envelope("effect-dispatch-failed"), effect, "", at),
      Event.EffectNeedsManualReconciliation(
        envelope("effect-reconciling"),
        effect,
        1,
        ManualParkReason.Unconsultable(ParkCause.NoAnswer),
        "",
        at
      ),
      Event.EffectReconciliationResolved(
        envelope("effect-resolved"),
        effect,
        EffectReconciliationResolution.Refire,
        "",
        alice,
        at
      ),
      Event.EffectAutoReconciliationStarted(
        envelope("effect-auto-reconciling"),
        effect,
        1,
        AutoReconciliationStart.UnknownOutcome(ParkCause.NoAnswer),
        "",
        at
      ),
      Event.EffectReconciled(
        envelope("effect-reconciled"),
        effect,
        1,
        ReconciliationFinding.ProviderSucceeded,
        at
      )
    )
