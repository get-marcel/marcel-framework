package marcel.test

import cats.effect.IO
import io.circe.{Encoder, Json}
import io.circe.parser.{decode, parse}
import io.circe.syntax.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.evolution.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.codec.Codecs.given
import marcel.appaccess.AppMembership
import marcel.jobs.{CronExecution, TemporalRuleExecution}
import marcel.effects.{Clock, CommandPortRegistry, ReadEffect, Random}
import munit.CatsEffectSuite

import java.nio.file.{Files, Path}
import java.time.{Instant, LocalDate}

class EpochMillisLogFixtureSpec extends CatsEffectSuite:

  case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      dueAt: Instant
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity

  // Keep the 68.1.0 exports byte-for-byte unchanged.
  private val logFixture = Path.of("framework/test/resources/epoch-millis-timestamps-68.1.0.ndjson")
  private val stateFixture =
    Path.of("framework/test/resources/epoch-millis-timestamps-68.1.0-state.json")
  private val asyncLogFixture =
    Path.of("framework/test/resources/epoch-millis-async-lifecycle-68.1.0.ndjson")
  private val asyncStateFixture =
    Path.of("framework/test/resources/epoch-millis-async-lifecycle-68.1.0-state.json")

  private val taskId = RefTo[Task]("01a1a8db-dda5-7ca7-b1b5-997fafb66a2e")
  private val userId = RefTo[User]("01a1a8db-dda5-7dae-b1b6-61d4c0cbc584")
  private val membershipId = RefTo[AppMembership]("01a1a8db-debf-7eb4-b49d-ce334f75b448")

  private def recordedMigration(slugName: String): Migration[Any] =
    new Migration[Any]:
      val date = LocalDate.of(2026, 11, 4)
      val slug = slugName
      override def run(using
          db: TypedDb[Any],
          clock: Clock,
          random: Random,
          cap: ReadEffect
      ): List[EventDraft] = Nil

  private def options(path: Path): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      dbPath = path,
      entities = List(MarcelEntity.of[Task]),
      commandPorts = CommandPortRegistry(()),
      ports = (),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      migrations = List(recordedMigration("a-create-task"), recordedMigration("b-rename-task")),
      startJobWorker = false
    )

  private def withoutNulls(state: RawDb): RawDb =
    state.view.mapValues(_.view.mapValues(_.filterNot((_, value) => value.isNull)).toMap).toMap

  /** `state` in the terms of 68.1.0: a field without a value was absent, and a job or an effect had
    * no `_createdAt` and `_updatedAt`.
    */
  private def as68(state: RawDb): RawDb =
    val tracked = Set("trackedJob", "trackedEffect").map(EntityName(_))
    withoutNulls(state).map { (entity, rows) =>
      if !tracked(entity) then entity -> rows
      else entity -> rows.view.mapValues(_ -- EntityRecord.frameworkFieldNames).toMap
    }

  private def sortedJson(state: RawDb): Json =
    Json.obj(state.toList.sortBy(_._1.value).map { (entity, rows) =>
      entity.value -> Json.obj(rows.toList.sortBy(_._1.value).map { (ref, row) =>
        ref.value -> Json.obj(row.toList.sortBy(_._1)*)
      }*)
    }*)

  private def linesOf(fixture: Path): IO[List[String]] =
    IO.blocking(Files.readString(fixture).linesIterator.filter(_.nonEmpty).toList)

  private val frozenLines: IO[List[String]] = linesOf(logFixture)

  private def eventsOf(lines: List[String]): List[Event] =
    lines.map(line => decode[Event](line).fold(error => fail(s"$error: $line"), identity))

  private def stateOf(fixture: Path): IO[RawDb] =
    IO.blocking(
      decode[Map[String, Map[String, EntityInstance]]](Files.readString(fixture))
        .fold(error => fail(error.toString), identity)
        .map((entity, rows) => EntityName(entity) -> rows.map((ref, row) => Ref(ref) -> row))
    )

  private def replayed(
      frozen: List[Event],
      runtimeOptions: Path => RuntimeOptions[Unit, Unit, Unit]
  ): IO[(RawDb, List[Event])] =
    for
      path <- IO.blocking(Files.createTempFile("epoch-millis-68-", ".db"))
      _ <- IO.blocking(Files.delete(path))
      _ <- EventStore.appendTo(path)(frozen)
      state <- Runtime
        .create(runtimeOptions(path))
        .use(_.state.map(db => rowsInMemory(withoutEmpty(db))))
      events <- EventStore.readAll(path)
    yield (state, events)

  test("every 68.1.0 event decodes and re-encodes byte for byte"):
    frozenLines.map { lines =>
      assertEquals(lines.size, 7)
      lines.foreach { line =>
        val event = decode[Event](line).fold(error => fail(s"$error: $line"), identity)
        assertEquals(event.asJson.noSpaces, line)
      }
    }

  test("the 68.1.0 log replays into Instant entities with the same milliseconds"):
    for
      frozen <- frozenLines.map(eventsOf)
      expectedState <- stateOf(stateFixture)
      (state, events) <- replayed(frozen, options)
    yield
      assertEquals(events, frozen)
      assertEquals(sortedJson(as68(state)), sortedJson(withoutNulls(expectedState)))
      val db = TypedDb.detached[Any](state)
      val task = db.view[Task].find(taskId).getOrElse(fail("missing task"))
      assertEquals(task.createdAt, Instant.ofEpochMilli(1793834343814L))
      assertEquals(task.updatedAt, Instant.ofEpochMilli(1793834343929L))
      assertEquals(task.dueAt, Instant.ofEpochMilli(1800005400123L))
      val user = Users.find(userId)(using db).getOrElse(fail("missing user"))
      assertEquals(user.createdAt, Instant.ofEpochMilli(1793834343814L))
      assertEquals(user.updatedAt, Instant.ofEpochMilli(1793834343814L))
      val membership = db.view[AppMembership].find(membershipId).getOrElse(fail("no membership"))
      assertEquals(membership.createdAt, Instant.ofEpochMilli(1793834344126L))
      val taskRow = state(EntityName("task"))(Ref(taskId.value))
      assertEquals(
        task.asJson,
        Json.obj(
          "id" -> taskRow("id"),
          "createdAt" -> taskRow("createdAt"),
          "updatedAt" -> taskRow("updatedAt"),
          "title" -> taskRow("title"),
          "dueAt" -> taskRow("dueAt")
        )
      )

  case class SendReceipt(to: String) extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[SendReceipt] =
    EffectRequested.captured[SendReceipt](EffectDeliveryMode.ProviderIdempotent)

  private def asyncOptions(path: Path): RuntimeOptions[Unit, Unit, Unit] =
    options(path).copy(entities = Nil, migrations = Nil)

  private def tracked(state: RawDb, entity: String, id: String): Map[String, Json] =
    state(EntityName(entity))(Ref(id))

  private val reportJob = "01a1a900-1000-7000-8000-000000000001"
  private val temporalJob = "01a1a900-1000-7000-8000-000000000004"
  private val cronJob = "01a1a900-1000-7000-8000-000000000005"
  private val retriedEffect = "01a1a900-2000-7000-8000-000000000001"

  test("every 68.1.0 lifecycle event re-encodes byte for byte, bar park and recovery fields"):
    val droppedRecoveryFields = Set("recoveredFrom", "recovery")
    linesOf(asyncLogFixture).map { lines =>
      assertEquals(lines.size, 36)
      val parkCloses = eventsOf(lines).zip(lines).flatMap { (event, line) =>
        val written = parse(line).fold(error => fail(error.toString), identity)
        val (reencoded, parkClose) = event match
          case park: Event.EffectNeedsManualReconciliation =>
            (
              event.asJson.mapObject(_.remove("parkReason").remove("carrierClose")),
              Some(park.carrierClose)
            )
          case _ => (event.asJson, None)
        val expected = written.mapObject(_.filterKeys(!droppedRecoveryFields(_)))
        assertEquals(reencoded.noSpaces, expected.noSpaces)
        parkClose
      }
      assertEquals(
        parkCloses,
        List(
          Some(
            CarrierClose.LegacyDecidedBy(
              CarrierAttempt(RefTo[TrackedJob]("01a1a900-1000-7000-8000-000000000007"), 2)
            )
          )
        )
      )
    }

  test("the 68.1.0 job and effect log projects the same tracked rows, read as Instants"):
    for
      frozen <- linesOf(asyncLogFixture).map(eventsOf)
      expectedState <- stateOf(asyncStateFixture)
      (state, events) <- replayed(frozen, asyncOptions)
    yield
      assertEquals(events, frozen)
      assertEquals(sortedJson(as68(state)), sortedJson(withoutNulls(expectedState)))
      val old = as68(state)
      old(EntityName("trackedJob")).foreach { (ref, row) =>
        val job = TrackedJobCodec.decodeFromMap(row).fold(error => fail(error.toString), identity)
        assertEquals(TrackedJobCodec.encodeAsMap(job).filterNot(_._2.isNull), row, clue(ref))
      }
      old(EntityName("trackedEffect")).foreach { (ref, row) =>
        val effect =
          TrackedEffectCodec.decodeFromMap(row).fold(error => fail(error.toString), identity)
        assertEquals(TrackedEffectCodec.encodeAsMap(effect).filterNot(_._2.isNull), row, clue(ref))
      }
      val job = TrackedJobCodec
        .decodeFromMap(tracked(state, "trackedJob", reportJob))
        .fold(error => fail(error.toString), identity)
      assertEquals(job.runAt, Instant.ofEpochMilli(1793834460000L))
      assertEquals(job.materializedAt, Some(Instant.ofEpochMilli(1793834401000L)))
      assertEquals(job.status, JobStatus.Succeeded(Instant.ofEpochMilli(1793834476000L)))
      assertEquals(
        job.attempts.map(attempt => (attempt.startedAt, attempt.leaseUntil)),
        List(
          (Instant.ofEpochMilli(1793834401000L), Some(Instant.ofEpochMilli(1793834441000L))),
          (Instant.ofEpochMilli(1793834473000L), Some(Instant.ofEpochMilli(1793834503000L)))
        )
      )
      val effect = TrackedEffectCodec
        .decodeFromMap(tracked(state, "trackedEffect", retriedEffect))
        .fold(error => fail(error.toString), identity)
      assertEquals(effect.status, EffectStatus.Sent(Instant.ofEpochMilli(1793834497000L)))
      assertEquals(effect.materializedAt, Some(Instant.ofEpochMilli(1793834484000L)))

  test("68.1.0 timer and cron payloads decode their instants and re-encode unchanged"):
    for
      frozen <- linesOf(asyncLogFixture).map(eventsOf)
      payloads = frozen.collect { case requested: Event.JobRequested =>
        requested.trackedJobId.value -> requested.payload
      }.toMap
    yield
      val timer = payloads(temporalJob)
        .as[TemporalRuleExecution]
        .fold(error => fail(error.toString), identity)
      assertEquals(timer.scheduledFor, Instant.ofEpochMilli(1793834900000L))
      assertEquals(timer.asJson, payloads(temporalJob))
      val cron = payloads(cronJob).as[CronExecution].fold(error => fail(error.toString), identity)
      assertEquals(
        cron.drafts.collect {
          case requested: EventDraft.JobRequested => requested.runAt
          case delayed: EventDraft.DelayedEmission => delayed.runAt
          case scheduled: EventDraft.CronScheduled => scheduled.firstRunAt
        },
        List(1793834400000L + 900_000L, 1793834400000L + 901_000L, 1793834400000L + 902_000L)
          .map(Instant.ofEpochMilli)
      )
      assertEquals(cron.asJson, payloads(cronJob))

  test("68.1.0 failed effects replay and read back with no known error"):
    for
      frozen <- linesOf(asyncLogFixture).map(eventsOf)
      (state, _) <- replayed(frozen, asyncOptions)
    yield
      val receipts = TypedDb.detached[Any](state).trackedEffects[SendReceipt]
      assertEquals(
        receipts.failed.map(record => (record.status, record.knownError)),
        List(EffectStatus.Failed("actor deleted", Instant.ofEpochMilli(1793834505000L)) -> None)
      )
      assertEquals(
        receipts.all.flatMap(_.attempts).flatMap(_.outcome).collect {
          case failed: AttemptOutcome.FailedAttempt => failed
        },
        List(AttemptOutcome.FailedAttempt("timeout", None, Instant.ofEpochMilli(1793834486000L)))
      )
