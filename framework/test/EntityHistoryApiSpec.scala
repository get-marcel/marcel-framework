package marcel.simulator

import java.nio.file.Files

import scala.concurrent.duration.DurationInt

import cats.data.NonEmptyList
import cats.effect.std.Dispatcher
import cats.effect.{Deferred, IO, Resource}
import io.circe.Json
import io.circe.syntax.*
import marcel.async.{AsyncWriteScope, JobPrincipal}
import marcel.boot.RuntimeOptions
import marcel.core.{EntityDef, EntityName, Event, EventDraft, EventId, FieldDef, RefTo}
import marcel.entity.MarcelEntity
import marcel.evolution.{Migration, MigrationRegistry}
import marcel.policy.ReadPolicy
import marcel.read.{
  ChangeOrigin,
  CommittedState,
  EntityChange,
  FieldChange,
  HistoryReadException,
  HistoryReadFailure,
  SliceOne,
  TypedDb
}
import marcel.runtime.store.{EventStore, EventStoreLog, Shipper}
import marcel.runtime.Runtime
import marcel.server.AppPublicUrl
import marcel.effects.CommandPortRegistry
import marcel.test.EntityHistorySpec.{AddPriority, Priority, Task, TaskStatus}

class EntityHistoryApiSpec extends SalonScenarioSuite:

  private val slotDef = MarcelEntity.of[Slot]
  private val professionalDef = MarcelEntity.of[Professional]

  private def bookedSlot = seedSalon(SalonApp.scenarioWithReadRules)
    .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))

  test("the first booking's before holds the known empty booker"):
    traceOf(
      bookedSlot.expect("the slot was created unbooked, then booked") { world =>
        val owner = world.value("owner")
        val client = world.value("cliente")
        val history = world.db.slots.readHistory(world.value("slot"))
        assertEquals(
          history.map(_.origin),
          List(
            ChangeOrigin.Command(OpenWeekCommand.name, Some(owner)),
            ChangeOrigin.Command(BookSlotCommand.name, Some(client))
          )
        )
        history.map(_.change) match
          case List(EntityChange.Created(opened), booking @ EntityChange.Updated(before, after)) =>
            assertEquals(opened.bookedById, None)
            assertEquals(before, opened)
            assertEquals(after, world.entityFor("slot"))
            assertEquals(booking.changed(_.bookedById), Some(FieldChange(None, Some(client))))
          case other => fail(s"expected a creation and a booking, got $other")
        assertEquals(
          world.db.slots.history(world.value("slot")),
          SliceOne.Found(NonEmptyList.fromListUnsafe(history))
        )
      }
    ).void

  test("a timer's update names the job principal that wrote it"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", LaunchPromoCommand("Semana", 3600), creates = "promo".as[Promo])
        .advance(2.hours)
        .fireDue()
        .expect("the promo expired through its timer") { world =>
          val history = world.db.promos.readHistory(world.value("promo"))
          assertEquals(
            history.map(_.origin),
            List(
              ChangeOrigin.Command(LaunchPromoCommand.name, Some(world.value("owner"))),
              ChangeOrigin.Async(
                JobPrincipal.System(AsyncWriteScope.ofEntities(MarcelEntity.of[Promo].name))
              )
            )
          )
          assertEquals(
            history.last.change.changed(_.isExpired),
            Some(FieldChange(false, true))
          )
        }
    ).void

  test("a deleted slot ends in its last state, which only a reader allowed on it still sees"):
    traceOf(
      bookedSlot
        .command("owner", RemoveSlotCommand(ref("slot")))
        .expect("the booked slot was removed") { world =>
          val client = world.value("cliente")
          val slot = world.value("slot")
          val history = world.db.slots.readHistory(slot)
          val changes = history.map(_.change)
          changes match
            case List(
                  EntityChange.Created(_),
                  EntityChange.Updated(_, booked),
                  EntityChange.Deleted(removed)
                ) =>
              assertEquals(removed, booked)
              assertEquals(removed.bookedById, Some(client))
            case other => fail(s"expected creation, booking and removal, got $other")
          assertEquals(
            SalonReadPolicy.visibleHistory(Some(client), world.db, slotDef, slot),
            SliceOne.Found(NonEmptyList.one(history.last))
          )
          assertEquals(
            SalonReadPolicy.visibleHistory(Some(world.value("owner")), world.db, slotDef, slot),
            SliceOne.Absent
          )
          assertEquals(
            SalonReadPolicy.visibleHistory(None, world.db, slotDef, slot),
            SliceOne.Absent
          )
        }
    ).void

  test("a reader allowed on every version sees the whole history, deletion included"):
    traceOf(
      seedSalon(SalonApp.scenarioWithReadRules)
        .command("owner", CreateProfessionalCommand("Bia"), creates = "bia".as[Professional])
        .command("owner", RemoveProfessionalCommand(ref("bia")))
        .expect("the public professional came and went") { world =>
          val bia = world.value("bia")
          val history = world.db.professionals.readHistory(bia)
          assertEquals(
            history.map(_.change.getClass.getSimpleName),
            List("Created", "Deleted")
          )
          assertEquals(
            SalonReadPolicy.visibleHistory(None, world.db, professionalDef, bia),
            SliceOne.Found(NonEmptyList.fromListUnsafe(history))
          )
        }
    ).void

  test("an @unbounded entity's partial view reads the same history as its full view"):
    traceOf(
      seededSalon
        .command(
          "owner",
          PostToFeedCommand(ref("ana"), "Walk-ins today"),
          creates = "post".as[FeedPost]
        )
        .expect("the post was created") { world =>
          val post = world.value("post")
          val history = world.db.feedPosts.readHistory(post)
          history.map(_.change) match
            case List(EntityChange.Created(after)) => assertEquals(after, world.entityFor("post"))
            case other => fail(s"expected one creation, got $other")
          assertEquals(history, world.db.feedPosts.asFull.readHistory(post))
          assertEquals(
            world.db.feedPosts.history(post),
            SliceOne.Found(NonEmptyList.fromListUnsafe(history))
          )
        }
    ).void

  test("a record never written has no history"):
    traceOf(
      seededSalon.expect("no such slot") { world =>
        val unknown = RefTo[Slot]("01a1c1fe-e00a-7b02-8b2a-000000000000")
        assertEquals(world.db.slots.history(unknown), SliceOne.Absent)
        assertEquals(world.db.slots.readHistory(unknown), Nil)
      }
    ).void

  test("a detached db, an ephemeral entity and a db with no log refuse history by name"):
    val slot = RefTo[Slot]("01a1c1fe-e00a-7b02-8b2a-000000000001")
    val detached = intercept[HistoryReadException](
      TypedDb.detached[SalonSchema](Map.empty).slots.readHistory(slot)
    )
    assertEquals(detached.failure, HistoryReadFailure.Detached)
    assert(detached.getMessage.contains("detached"), detached.getMessage)
    val positioned = CommittedState(Map.empty, EventId("cursor-1"), None).db.as[SalonSchema]
    val ephemeral = intercept[HistoryReadException](
      positioned.flashes.readHistory(RefTo[Flash]("01a1c1fe-e00a-7b02-8b2a-000000000002"))
    )
    assertEquals(ephemeral.failure, HistoryReadFailure.Ephemeral(MarcelEntity.of[Flash].name))
    val noLog = intercept[HistoryReadException](positioned.slots.history(slot))
    assertEquals(noLog.failure, HistoryReadFailure.NoLog)

  test("a log that cannot be read refuses history with the store's failure"):
    val unknownCursor = EventId("01a1c1fe-e00a-7b02-8b2a-00000000beef")
    val read = for
      path <- Resource.eval(IO(Files.createTempFile("entity-history-api-", ".db")))
      store <- EventStore.open(path)
      dispatcher <- Dispatcher.parallel[IO](await = true)
    yield CommittedState(
      Map.empty,
      unknownCursor,
      Some(EventStoreLog(store, MigrationRegistry.fromMigrations(Nil), dispatcher))
    ).db.as[SalonSchema]
    read.use { db =>
      IO.blocking(
        intercept[HistoryReadException](
          db.slots.readHistory(RefTo[Slot]("01a1c1fe-e00a-7b02-8b2a-000000000003"))
        )
      ).map { refused =>
        refused.failure match
          case HistoryReadFailure.Unreadable(cause) =>
            assert(cause.getMessage.contains(unknownCursor.value), cause.getMessage)
            assertEquals(refused.getCause, cause)
          case other => fail(s"expected Unreadable, got $other")
      }
    }

  test("a store failure with no message names its exception"):
    assertEquals(
      HistoryReadFailure.Unreadable(new NullPointerException()).toString,
      "the log could not be read: NullPointerException"
    )

  test("a migration's default appears in history the way replay applies it"):
    val taskDef = MarcelEntity.of[Task]
    val taskBeforePriority = EntityDef[Json](
      taskDef.name,
      Map(
        "title" -> FieldDef.Str(required = true),
        "status" -> FieldDef.Str(required = true)
      )
    )
    def options(path: java.nio.file.Path, entity: EntityDef[?], migrations: List[Migration[?]]) =
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(entity),
        commandPorts = CommandPortRegistry(()),
        ports = (),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        startJobWorker = false,
        migrations = migrations
      )
    for
      path <- IO(Files.createTempFile("entity-history-api-", ".db"))
      created <- Runtime
        .create(options(path, taskBeforePriority, Nil))
        .use(
          _.appendBatch(
            List(
              EventDraft.EntityCreated(
                taskDef.name,
                Map("title" -> "Write".asJson, "status" -> TaskStatus.Open.asJson)
              )
            )
          )
        )
      task = RefTo[Task](
        created.collect { case event: Event.EntityCreated => event.ref }.head.value
      )
      read <- Runtime.create(options(path, taskDef, List(AddPriority))).use { runtime =>
        runtime.currentDb.map(db => (db.view[Task].readHistory(task), db.view[Task].find(task)))
      }
    yield
      val (history, current) = read
      history.map(_.change) match
        case List(EntityChange.Created(after)) =>
          assertEquals(after.priority, Priority.Medium)
          assertEquals(after.assigneeId, None)
          assertEquals(Some(after), current)
        case other => fail(s"expected one creation, got $other")

  private val member =
    EntityDef[Json](EntityName("member"), Map("name" -> FieldDef.Str(required = true)))

  private def memberOptions(path: java.nio.file.Path, shipper: Option[Shipper] = None) =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      dbPath = path,
      entities = List(member),
      commandPorts = CommandPortRegistry(()),
      ports = (),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      startJobWorker = false,
      shipperOverride = shipper
    )

  test(
    "the history of a commit reaches readers only after the canonical upload, and the writer before it"
  ):
    val tail = Runtime.OperatorEventLogQuery(100, Runtime.OperatorEventFilter.Tail(None))
    for
      path <- IO(Files.createTempFile("entity-history-api-", ".db"))
      shipStarted <- Deferred[IO, Unit]
      releaseShip <- Deferred[IO, Unit]
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]) =
          shipStarted.complete(()).void *> releaseShip.get
      observed <- Runtime.create(memberOptions(path, Some(shipper))).use { runtime =>
        for
          append <- runtime
            .appendBatch(List(EventDraft.EntityCreated(member.name, Map("name" -> "Ana".asJson))))
            .start
          _ <- shipStarted.get.timeout(5.seconds)
          local <- EventStore.readAll(path)
          creation = local.collect { case event: Event.EntityCreated => event }.last
          historyIn = (db: TypedDb[Any]) =>
            db.view(using member).readHistory(RefTo[Json](creation.ref.value)).map(_.event)
          pending <- runtime.currentDb.map(historyIn)
          written <- runtime.writerDb.map(historyIn)
          durable <- runtime.durableEventPage(tail)
          _ <- releaseShip.complete(())
          _ <- append.joinWithNever
          confirmed <- runtime.currentDb.map(historyIn)
        yield (creation, durable, List(pending, written, confirmed))
      }
    yield
      val (creation, durable, histories) = observed
      assert(!durable.events.map(_.event).contains(creation), durable)
      assertEquals(
        histories,
        List(Nil, List(creation.envelope.id), List(creation.envelope.id))
      )

  test("a db reads only the history committed at its own position"):
    for
      path <- IO(Files.createTempFile("entity-history-api-", ".db"))
      observed <- Runtime.create(memberOptions(path)).use { runtime =>
        for
          created <- runtime.appendBatch(
            List(EventDraft.EntityCreated(member.name, Map("name" -> "Ana".asJson)))
          )
          creation = created.collect { case event: Event.EntityCreated => event }.head
          ana = RefTo[Json](creation.ref.value)
          before <- runtime.currentDb
          renamed <- runtime.appendBatch(
            List(
              EventDraft.FieldUpdated(member.name, creation.ref, Map("name" -> "Bia".asJson), None)
            )
          )
          after <- runtime.currentDb
        yield (
          before.view(using member).readHistory(ana).map(_.event),
          after.view(using member).readHistory(ana).map(_.event),
          creation.envelope.id,
          renamed.last.envelope.id
        )
      }
    yield
      val (atCreation, atRename, creationEvent, renameEvent) = observed
      assertEquals(atCreation, List(creationEvent))
      assertEquals(atRename, List(creationEvent, renameEvent))

  test("a published state reads history at its own position, at boot and after a commit"):
    for
      path <- IO(Files.createTempFile("entity-history-api-", ".db"))
      created <- Runtime
        .create(memberOptions(path))
        .use(
          _.appendBatch(List(EventDraft.EntityCreated(member.name, Map("name" -> "Ana".asJson))))
        )
      creation = created.collect { case event: Event.EntityCreated => event }.head
      ana = RefTo[Json](creation.ref.value)
      observed <- Runtime.create(memberOptions(path)).use { runtime =>
        for
          booted <- runtime.publishedState
          renamed <- runtime.appendBatch(
            List(
              EventDraft.FieldUpdated(member.name, creation.ref, Map("name" -> "Bia".asJson), None)
            )
          )
          published <- (IO.sleep(10.millis) *> runtime.publishedState)
            .iterateUntil(_.cursor == renamed.last.envelope.id)
            .timeout(5.seconds)
        yield (
          booted.db.view(using member).readHistory(ana).map(_.event),
          published.db.view(using member).readHistory(ana).map(_.event),
          renamed.last.envelope.id
        )
      }
    yield
      val (atBoot, atRename, renameEvent) = observed
      assertEquals(atBoot, List(creation.envelope.id))
      assertEquals(atRename, List(creation.envelope.id, renameEvent))
