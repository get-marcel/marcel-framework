package marcel.test

import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import com.github.f4b6a3.uuid.UuidCreator
import io.circe.{Codec, Encoder, Json}
import marcel.boot.*
import marcel.core.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.effects.{Clock, CommandPortRegistry}

import java.nio.file.Files as JFiles
import java.time.Instant
import munit.CatsEffectSuite
import scala.concurrent.duration.*
import marcel.i18n.TestMessages

class CommandDedupSpec extends CatsEffectSuite:

  final case class CreateThingArgs(name: String) derives Codec.AsObject

  private object CreateThingSpec extends CommandSpec[Any, Unit, CreateThingArgs, Unit]:
    override val name: CommandName = CommandName("create_thing")
    def access: AccessRule[Any, Unit, CreateThingArgs, Unit] =
      AccessRule.public[Any, CreateThingArgs]
    def validate(args: CreateThingArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CreateThingArgs, db: TypedDb[Any]) =
      List(EventDraft.EntityCreated(EntityName("thing"), Map("name" -> Json.fromString(args.name))))

  object CreateThing extends CommandHandler[Any, Unit, Any, CreateThingArgs, Unit](CreateThingSpec):
    def handle(args: CreateThingArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      if args.name.isEmpty then
        Left(
          OperationError
            .Field("name", "EMPTY_NAME", TestMessages.text("name cannot be empty"))
        )
      else
        Right(
          List(
            EventDraft.EntityCreated(
              EntityName("thing"),
              Map("name" -> Json.fromString(args.name))
            )
          )
        )

  private val thingDef = EntityDef[Json](
    name = EntityName("thing"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  private def freshOpts: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("cmd-dedup-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(thingDef),
        ports = (),
        handlers = List(CreateThing)
      )
    }

  test("same clientReqId + same args returns the cached events; only one entity") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          ev1 <- runtime.invoke(
            CreateThing,
            CreateThingArgs("alpha"),
            clientReqId = ClientReqId("client-A")
          )
          ev2 <- runtime.invoke(
            CreateThing,
            CreateThingArgs("alpha"),
            clientReqId = ClientReqId("client-A")
          )
          db <- runtime.state
          things = db.getOrElse(EntityName("thing"), Map.empty)
        yield
          assertEquals(ev1, ev2)
          assertEquals(things.size, 1)
      }
    yield ()
  }

  test(
    "same clientReqId + different args rejected with CLIENT_REQ_ID_CONFLICT; conflict NOT logged"
  ) {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- runtime.invoke(
            CreateThing,
            CreateThingArgs("first"),
            clientReqId = ClientReqId("client-B")
          )
          attempt <- runtime
            .invoke(
              CreateThing,
              CreateThingArgs("second"),
              clientReqId = ClientReqId("client-B")
            )
            .attempt
          eventsOnDisk <- EventStore.readAll(opts.dbPath)
        yield
          attempt match
            case Left(err: CommandRejectedError) =>
              assertEquals(err.errors.map(OperationError.code), List("CLIENT_REQ_ID_CONFLICT"))
            case other =>
              fail(s"expected CommandRejectedError, got $other")
          assertEquals(
            eventsOnDisk.size,
            2,
            "first invoke wrote 2 events; conflict must NOT add anything"
          )
      }
    yield ()
  }

  test("rejection replay: same id retried after rejection re-raises the same code; log unchanged") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          first <- runtime
            .invoke(CreateThing, CreateThingArgs(""), clientReqId = ClientReqId("client-C"))
            .attempt
          second <- runtime
            .invoke(CreateThing, CreateThingArgs(""), clientReqId = ClientReqId("client-C"))
            .attempt
          eventsOnDisk <- EventStore.readAll(opts.dbPath)
        yield
          (first, second) match
            case (Left(e1: CommandRejectedError), Left(e2: CommandRejectedError)) =>
              assertEquals(e1.errors.map(OperationError.code), List("EMPTY_NAME"))
              assertEquals(e2.errors.map(OperationError.code), List("EMPTY_NAME"))
            case other =>
              fail(s"expected two rejections, got $other")
          assertEquals(
            eventsOnDisk.size,
            1,
            "second invoke should be served from cache, no new rejection event"
          )
      }
    yield ()
  }

  test("dedup index reconstructs from the log on a fresh runtime; retry returns cached") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        runtime
          .invoke(CreateThing, CreateThingArgs("delta"), clientReqId = ClientReqId("client-D"))
          .void
      }
      eventsAfterFirst <- EventStore.readAll(opts.dbPath)
      _ <- Runtime.create(opts).use { runtime =>
        for
          ev <- runtime.invoke(
            CreateThing,
            CreateThingArgs("delta"),
            clientReqId = ClientReqId("client-D")
          )
          db <- runtime.state
          things = db.getOrElse(EntityName("thing"), Map.empty)
        yield
          assertEquals(ev.size, 2, "cached events: CommandInvoked + EntityCreated")
          assertEquals(things.size, 1, "no new entity created on retry")
      }
      eventsAfterSecond <- EventStore.readAll(opts.dbPath)
    yield assertEquals(
      eventsAfterFirst.size,
      eventsAfterSecond.size,
      "second invoke must NOT write to the log (served from cache)"
    )
  }

  private def thingCount(runtime: Runtime[IO, Unit, Unit, Unit]): IO[Int] =
    runtime.state.map(_.getOrElse(EntityName("thing"), Map.empty).size)

  test("a command evicted from memory keeps its retry contract, before and after a restart") {
    def create(runtime: Runtime[IO, Unit, Unit, Unit], name: String, id: String) =
      runtime.invoke(CreateThing, CreateThingArgs(name), clientReqId = ClientReqId(id))
    def codes(attempt: Either[Throwable, List[Event]]): List[String] = attempt match
      case Left(err: CommandRejectedError) => err.errors.map(OperationError.code)
      case other => fail(s"expected CommandRejectedError, got $other")
    def assertOldCommandsReplay(
        runtime: Runtime[IO, Unit, Unit, Unit],
        original: List[Event]
    ): IO[Unit] =
      for
        retried <- create(runtime, "old", "client-old")
        conflicting <- create(runtime, "changed", "client-old").attempt
        rejected <- create(runtime, "", "client-old-rejected").attempt
        things <- thingCount(runtime)
      yield
        assertEquals(retried, original)
        assertEquals(codes(conflicting), List("CLIENT_REQ_ID_CONFLICT"))
        assertEquals(codes(rejected), List("EMPTY_NAME"))
        assertEquals(things, 3)
    for
      opts <- freshOpts.map(_.copy(recentCommandCapacity = 1))
      original <- Runtime.create(opts).use { runtime =>
        for
          original <- create(runtime, "old", "client-old")
          _ <- create(runtime, "", "client-old-rejected").attempt
          _ <- create(runtime, "newer", "client-newer")
          _ <- create(runtime, "newest", "client-newest")
          _ <- assertOldCommandsReplay(runtime, original)
        yield original
      }
      logged <- EventStore.readAll(opts.dbPath)
      _ <- Runtime.create(opts).use(assertOldCommandsReplay(_, original))
      loggedAfterRestart <- EventStore.readAll(opts.dbPath)
    yield
      assertEquals(logged.size, 7, "three commands with one thing each, and one rejection")
      assertEquals(loggedAfterRestart, logged)
  }

  // The tables have an entry for an entity without rows, and the log has none.
  private def withoutEmpty(rows: RawDb): RawDb = rows.filter(_._2.nonEmpty)

  test("a whole commit read back from the log equals the one first returned") {
    for
      opts <- freshOpts.map(_.copy(recentCommandCapacity = 0))
      _ <- Runtime.create(opts).use { runtime =>
        def create(name: String, id: String) = runtime.invokeByNameCommit(
          CreateThing.name,
          Json.obj("name" -> Json.fromString(name)),
          clientReqId = ClientReqId(id)
        )
        for
          _ <- create("before", "client-before")
          original <- create("target", "client-target")
          _ <- create("after", "client-after")
          retried <- create("target", "client-target")
        yield
          assertEquals(retried.events, original.events)
          assertEquals(retried.before, withoutEmpty(original.before))
          assertEquals(retried.after, withoutEmpty(original.after))
          assertEquals(retried.baseCursor, original.baseCursor)
          assertEquals(retried.cursor, original.cursor)
      }
    yield ()
  }

  test("a resend waits for a command already in the log but not yet handed to the ship queue") {
    val invocation = (runtime: Runtime[IO, Unit, Unit, Unit]) =>
      runtime.invoke(
        CreateThing,
        CreateThingArgs("in-flight"),
        clientReqId = ClientReqId("client-IN-FLIGHT")
      )
    for
      opts <- freshOpts
      logged <- Deferred[IO, Unit]
      handoff <- Deferred[IO, Unit]
      _ <- Runtime
        .create(opts.copy(beforeShipQueueHandoff = logged.complete(()) *> handoff.get))
        .use { runtime =>
          invocation(runtime).background.use { first =>
            for
              _ <- logged.get
              resend <- invocation(runtime).start
              early <- resend.join.map(Some(_)).timeoutTo(500.millis, IO.none)
              _ <- handoff.complete(())
              firstEvents <- first.flatMap(_.embedNever)
              resentEvents <- resend.joinWithNever
              persisted <- EventStore.readAll(opts.dbPath)
            yield
              assert(early.isEmpty, "the resend answered before the command was handed off")
              assertEquals(List(firstEvents, resentEvents), List(persisted, persisted))
          }
        }
    yield ()
  }

  test("a command whose ids are ahead of the log's cursor still runs once") {
    // A writer whose clock ran ahead accepted the command.
    def idAhead(offsetMillis: Long) =
      UuidCreator
        .getTimeOrderedEpoch(Instant.now().plusSeconds(20).plusMillis(offsetMillis))
        .toString
    val clientReqId = ClientReqId("client-AHEAD")
    val fields = Map("name" -> Json.fromString("ahead"))
    val txn = TxnId(idAhead(0))
    def envelope(offsetMillis: Long) =
      EventEnvelope(EventId(idAhead(offsetMillis)), Instant.EPOCH, txn, None)
    val accepted = List[Event](
      Event.CommandInvoked(envelope(1), CreateThingSpec.name, fields, None, clientReqId),
      Event.EntityCreated(envelope(2), EntityName("thing"), Ref(idAhead(3)), fields, Version(1))
    )
    for
      opts <- freshOpts
      _ <- EventStore.appendTo(opts.dbPath)(accepted)
      _ <- Runtime.create(opts).use { runtime =>
        def send(name: String, id: ClientReqId) =
          runtime.invoke(CreateThing, CreateThingArgs(name), clientReqId = id)
        for
          _ <- send("other", ClientReqId("client-OTHER"))
          replayed <- send("ahead", clientReqId)
          db <- runtime.state
        yield
          assertEquals(replayed, accepted)
          assertEquals(db.getOrElse(EntityName("thing"), Map.empty).size, 2)
      }
    yield ()
  }

  test("CONCURRENT: with no command held in memory, one clientReqId still creates one entity") {
    for
      opts <- freshOpts.map(_.copy(recentCommandCapacity = 0))
      _ <- Runtime.create(opts).use { runtime =>
        for
          results <- (1 to 50).toList.parTraverse(_ =>
            runtime.invoke(
              CreateThing,
              CreateThingArgs("raced"),
              clientReqId = ClientReqId("client-raced")
            )
          )
          things <- thingCount(runtime)
        yield
          assertEquals(results.distinct.size, 1)
          assertEquals(things, 1)
      }
    yield ()
  }

  test("different clientReqIds with same args are processed independently") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          ev1 <- runtime.invoke(
            CreateThing,
            CreateThingArgs("twin"),
            clientReqId = ClientReqId("client-E1")
          )
          ev2 <- runtime.invoke(
            CreateThing,
            CreateThingArgs("twin"),
            clientReqId = ClientReqId("client-E2")
          )
          db <- runtime.state
        yield
          assertNotEquals(ev1.head.envelope.id, ev2.head.envelope.id)
          assertEquals(db.getOrElse(EntityName("thing"), Map.empty).size, 2)
      }
    yield ()
  }

  // These exercise the writer lock + the index update under contention. They're
  // the runtime's load-bearing serialization point — if the lock leaks, two
  // fibers with the same clientReqId could both pass the cache miss check and
  // both write a CommandInvoked.

  test("CONCURRENT: 50 parallel fibers with the SAME clientReqId -> exactly 1 entity created") {
    val Fibers = 50
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          results <- (1 to Fibers).toList.parTraverse { _ =>
            runtime.invoke(
              CreateThing,
              CreateThingArgs("hammered"),
              clientReqId = ClientReqId("client-HAMMER")
            )
          }
          db <- runtime.state
          things = db.getOrElse(EntityName("thing"), Map.empty)
          // All 50 calls must return the SAME event list (the cached one).
          distinct = results.distinct
          // The log must have exactly 2 events: 1 CommandInvoked + 1 EntityCreated.
          eventsOnDisk <- EventStore.readAll(opts.dbPath)
        yield
          assertEquals(things.size, 1, "exactly 1 entity despite 50 racing invokes")
          assertEquals(distinct.size, 1, "all 50 invokes must return identical events")
          assertEquals(
            eventsOnDisk.size,
            2,
            "log must hold exactly 1 CommandInvoked + 1 EntityCreated"
          )
      }
    yield ()
  }

  test("CONCURRENT: 50 parallel fibers with DISTINCT clientReqIds -> 50 entities, no false dedup") {
    val Fibers = 50
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- (1 to Fibers).toList.parTraverse { i =>
            runtime.invoke(
              CreateThing,
              CreateThingArgs(s"thing-$i"),
              clientReqId = ClientReqId(s"client-$i")
            )
          }
          db <- runtime.state
          things = db.getOrElse(EntityName("thing"), Map.empty)
        yield assertEquals(things.size, Fibers, s"expected $Fibers entities, got ${things.size}")
      }
    yield ()
  }

  test("CONCURRENT: same id mixed with conflicts (different args) — first wins, others rejected") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        // Fire one matching call alongside conflicting ones, all with the same id.
        // Whichever lands first writes; the rest either replay (matching) or are
        // rejected (mismatching). The log must end up with exactly 2 events.
        val matching = runtime.invoke(
          CreateThing,
          CreateThingArgs("first"),
          clientReqId = ClientReqId("client-MIX")
        )
        val conflicting = (1 to 10).toList.map { i =>
          runtime
            .invoke(
              CreateThing,
              CreateThingArgs(s"other-$i"),
              clientReqId = ClientReqId("client-MIX")
            )
            .attempt
        }
        for
          firstResult <- matching.attempt
          conflictResults <- conflicting.parSequence
          eventsOnDisk <- EventStore.readAll(opts.dbPath)
          allResults = firstResult :: conflictResults
          successes = allResults.collect { case Right(events) => events }
          rejections = allResults.collect { case Left(err: CommandRejectedError) => err }
        yield
          // Exactly one outcome physically wrote to the log -> 2 events.
          assertEquals(eventsOnDisk.size, 2, "exactly one txn must have written")
          // All non-rejection outcomes must be the SAME events (the one that won + replays).
          assert(successes.distinct.size <= 1, "all matching invokes must return the cached events")
          // Every rejection must be a CONFLICT, never EMPTY_NAME or anything else.
          assert(
            rejections.forall(_.errors.map(OperationError.code) == List("CLIENT_REQ_ID_CONFLICT")),
            s"unexpected rejection codes: ${rejections.map(_.errors.map(OperationError.code))}"
          )
      }
    yield ()
  }
