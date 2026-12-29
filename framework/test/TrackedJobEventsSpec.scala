package marcel.test

import java.time.Instant

import io.circe.parser.decode
import io.circe.syntax.*
import io.circe.Json
import marcel.async.*
import marcel.core.*
import marcel.effects.{EffectDeliveryMode, TrackedEffect}
import marcel.entity.*
import marcel.jobs.*
import marcel.write.*
import marcel.codec.Codecs.given
import munit.FunSuite

class TrackedJobEventsSpec extends FunSuite:

  private val env: EventEnvelope =
    EventEnvelope(
      EventId("ev-1"),
      t = Instant.ofEpochMilli(100L),
      txn = TxnId("txn-1"),
      causation = None
    )

  private val jobId: RefTo[TrackedJob] = RefTo[TrackedJob]("job-abc")

  private val defs: Map[EntityName, EntityDef[?]] =
    Map(EntityName("trackedJob") -> summon[MarcelEntity[TrackedJob]].entityDef)

  private def decodeJob(state: RawDb, id: RefTo[TrackedJob]): TrackedJob =
    val raw = state(EntityName("trackedJob"))(id.toRef)
    TrackedJobCodec.decodeFromMap(raw) match
      case Right(job) => job
      case Left(err) => fail(s"failed to decode TrackedJob: $err")

  test("JobRequested round-trips through circe with stable kind"):
    val payload = Json.obj("reportId" -> Json.fromString("r-1"))
    val original: Event = Event.JobRequested(
      env,
      trackedJobId = jobId,
      jobType = "GenerateReportRequested",
      payload = payload,
      context = List(Ref("u-1")),
      runAt = Instant.ofEpochMilli(1000L),
      groupKey = "u-1",
      priority = 5,
      principal = JobPrincipal.Actor(Some(RefTo[User]("u-1")))
    )
    val wire = original.asJson
    assertEquals(wire.hcursor.get[String]("kind"), Right("job.requested"))
    assertEquals(decode[Event](wire.noSpaces), Right(original))

  test("a 111.0.1 JobRequested line decodes, replays and re-encodes with its own key"):
    val frozen =
      """{"kind":"job.requested","id":"ev-1","t":100,"txn":"txn-1","causation":null,""" +
        """"trackedJobId":"job-abc","jobType":"report","payload":{},"context":[],""" +
        """"runAt":1000,"groupKey":"","priority":0,"dataMode":{"CapturedAtRequest":{}},""" +
        """"principal":{"System":{"scope":{"entities":[],"appEvents":[],"effects":[],""" +
        """"jobs":[]}}}}"""
    val event = decode[Event](frozen).fold(error => fail(error.toString), identity)
    assertEquals(event.asJson.noSpaces, frozen)
    val job = decodeJob(Projection.applyEvent(Map.empty, event, defs), jobId)
    assertEquals(job.originalJobId, None)
    assertEquals(job.idempotencyKey, "job-abc")

  test("an admin retry's JobRequested round-trips and keeps the original job's key"):
    val retry: Event = Event.JobRequested(
      env,
      trackedJobId = RefTo[TrackedJob]("job-retry"),
      jobType = "report",
      payload = Json.obj(),
      context = Nil,
      runAt = Instant.ofEpochMilli(1000L),
      groupKey = "",
      priority = 0,
      principal = JobPrincipal.unprivilegedSystem,
      originalJobId = Some(jobId)
    )
    val wire = retry.asJson
    assertEquals(wire.hcursor.get[String]("originalJobId"), Right("job-abc"))
    assertEquals(decode[Event](wire.noSpaces), Right(retry))
    val job =
      decodeJob(Projection.applyEvent(Map.empty, retry, defs), RefTo[TrackedJob]("job-retry"))
    assertEquals(job.idempotencyKey, "job-abc")

  test("a job or effect row has its timestamps under the names that `db.all` sorts by"):
    val effectId = RefTo[TrackedEffect]("effect-1")
    val later = env.copy(id = EventId("ev-2"), t = Instant.ofEpochMilli(200L))
    val requested = List(
      Event.JobRequested(
        env,
        jobId,
        jobType = "report",
        payload = Json.obj(),
        context = Nil,
        runAt = env.t,
        groupKey = "",
        priority = 0,
        principal = JobPrincipal.unprivilegedSystem
      ),
      Event.EffectRequested(
        env,
        effectId,
        effectType = "Send",
        deliveryMode = EffectDeliveryMode.AtMostOnce,
        providerIdempotencyKey = None,
        payload = Json.obj(),
        context = Nil,
        principal = JobPrincipal.unprivilegedSystem
      )
    )
    val changed = List(
      Event.JobCancelled(later, jobId, "stopped", later.t),
      Event.EffectSkipped(later, effectId, "stopped", later.t)
    )
    def timestamps(events: List[Event]) =
      Projection
        .projectAll(events, defs)
        .values
        .flatMap(_.values)
        .map(row => List("createdAt", "_createdAt", "updatedAt", "_updatedAt").flatMap(row.get))
        .toList
    assertEquals(timestamps(requested), List.fill(2)(List.fill(4)(100.asJson)))
    assertEquals(
      timestamps(requested ++ changed),
      List.fill(2)(List(100, 100, 200, 200).map(_.asJson))
    )

  private def requestedJob(originalJobId: Option[RefTo[TrackedJob]]): TrackedJob =
    val request = Event.JobRequested(
      env,
      trackedJobId = jobId,
      jobType = "report",
      payload = Json.obj("reportId" -> Json.fromString("r-1")),
      context = List(Ref("u-1")),
      runAt = Instant.ofEpochMilli(1000L),
      groupKey = "u-1",
      priority = 5,
      principal = JobPrincipal.unprivilegedSystem,
      originalJobId = originalJobId
    )
    decodeJob(Projection.applyEvent(Map.empty, request, defs), jobId)

  test("a retry request copies the job, runs at writer time and points at the chain root"):
    val root = RefTo[TrackedJob]("job-root")
    val retriedJobId = RefTo[TrackedJob]("job-retry")
    val writerEnvelope =
      EventEnvelope(EventId("ev-9"), Instant.ofEpochMilli(5000L), TxnId("txn-9"), None)
    assertEquals(
      requestedJob(Some(root)).retryRequest(retriedJobId, writerEnvelope),
      Event.JobRequested(
        EventEnvelope(
          EventId("job-retry"),
          Instant.ofEpochMilli(5000L),
          TxnId("txn-9"),
          Some(CausationId("job-abc"))
        ),
        trackedJobId = retriedJobId,
        jobType = "report",
        payload = Json.obj("reportId" -> Json.fromString("r-1")),
        context = List(Ref("u-1")),
        runAt = Instant.ofEpochMilli(5000L),
        groupKey = "u-1",
        priority = 5,
        principal = JobPrincipal.unprivilegedSystem,
        originalJobId = Some(root)
      )
    )

  test(
    "a retry carries a full materialization, none when unmaterialized, and refuses a partial one"
  ):
    val retriedJobId = RefTo[TrackedJob]("job-retry")
    val unmaterialized = requestedJob(None)
    val materialized = unmaterialized.copy(
      preparedPayload = Some(Json.obj("total" -> Json.fromInt(3))),
      preparedVersion = Some(2),
      preparedSchemaFingerprint = Some("schema-fp"),
      preparedPayloadFingerprint = Some("payload-fp"),
      materializedAt = Some(Instant.ofEpochMilli(2000L))
    )
    assertEquals(unmaterialized.materializationFor(retriedJobId), None)
    assertEquals(
      materialized.materializationFor(retriedJobId),
      Option[EventDraft](
        EventDraft.JobMaterialized(
          retriedJobId,
          Json.obj("total" -> Json.fromInt(3)),
          2,
          "schema-fp",
          "payload-fp",
          Instant.ofEpochMilli(2000L)
        )
      )
    )
    intercept[IllegalStateException](
      materialized.copy(materializedAt = None).materializationFor(retriedJobId)
    ): Unit

  test("legacy JobRequested without principal fails decode instead of gaining system authority"):
    val legacyEvent: Event =
      Event.JobRequested(
        env,
        jobId,
        "Legacy",
        Json.obj(),
        Nil,
        Instant.ofEpochMilli(100L),
        "",
        0,
        JobPrincipal.unprivilegedSystem
      )
    val wire = legacyEvent.asJson
      .mapObject(_.remove("principal"))
    val result = decode[Event](wire.noSpaces)
    assert(result.isLeft, s"missing principal must fail closed, got $result")

  test("legacy TrackedJob snapshot row without principal fields fails decode"):
    val full = TrackedJobCodec.encodeAsMap(
      TrackedJob(
        jobId,
        Instant.ofEpochMilli(1L),
        Instant.ofEpochMilli(1L),
        "Legacy",
        Json.obj(),
        Nil,
        Instant.ofEpochMilli(1L),
        "",
        0,
        JobStatus.Queued,
        Nil,
        JobPrincipalKind.Actor,
        Some("user-1"),
        AsyncWriteScope.none
      )
    )
    val legacy = full -- Set("principalKind", "principalActorId", "principalSystemScope")
    val result = TrackedJobCodec.decodeFromMap(legacy)
    assert(result.isLeft, s"missing snapshot principal must fail closed, got $result")

  test("job lifecycle projects to TrackedJob"):
    val requested: Event = Event.JobRequested(
      env.copy(t = Instant.ofEpochMilli(100L)),
      jobId,
      "GenerateReportRequested",
      Json.obj("reportId" -> Json.fromString("r-1")),
      List(Ref("u-1")),
      runAt = Instant.ofEpochMilli(1000L),
      groupKey = "u-1",
      priority = 5,
      principal = JobPrincipal.anonymous
    )
    val attempted: Event = Event.JobAttempted(
      env.copy(id = EventId("ev-2"), t = Instant.ofEpochMilli(1000L)),
      jobId,
      attemptNumber = 1,
      workerId = Some("worker-a"),
      startedAt = Instant.ofEpochMilli(1000L),
      leaseUntil = Some(Instant.ofEpochMilli(1600L))
    )
    val failed: Event = Event.JobFailed(
      env.copy(id = EventId("ev-3"), t = Instant.ofEpochMilli(1100L)),
      jobId,
      attemptNumber = 1,
      error = "timeout",
      finishedAt = Instant.ofEpochMilli(1100L),
      retryAt = Some(Instant.ofEpochMilli(2100L))
    )
    val renewed: Event = Event.JobLeaseRenewed(
      env.copy(id = EventId("ev-renewed"), t = Instant.ofEpochMilli(1050L)),
      jobId,
      attemptNumber = 1,
      workerId = "worker-a",
      previousLeaseUntil = Instant.ofEpochMilli(1600L),
      renewedAt = Instant.ofEpochMilli(1050L),
      leaseUntil = Instant.ofEpochMilli(1800L)
    )

    val state = List(requested, attempted, renewed, failed).foldLeft(Map.empty: RawDb) {
      (s, event) =>
        Projection.applyEvent(s, event, defs)
    }
    val job = decodeJob(state, jobId)
    assertEquals(job.jobType, "GenerateReportRequested")
    assertEquals(job.runAt, Instant.ofEpochMilli(1000L))

    assertEquals(job.groupKey, "u-1")
    assertEquals(job.priority, 5)
    assertEquals(job.status, JobStatus.Retrying(Instant.ofEpochMilli(2100L)))
    assertEquals(job.attempts.size, 1)
    assertEquals(job.attempts.head.workerId, Some("worker-a"))
    assertEquals(job.attempts.head.leaseUntil, Some(Instant.ofEpochMilli(1800L)))

    assertEquals(
      job.attempts.head.outcome,
      Some(JobAttemptOutcome.FailedAttempt(error = "timeout", at = Instant.ofEpochMilli(1100L)))
    )

  test("JobLeaseRenewed round-trips with its exact prior fence"):
    val original: Event = Event.JobLeaseRenewed(
      env,
      jobId,
      attemptNumber = 2,
      workerId = "worker-a",
      previousLeaseUntil = Instant.ofEpochMilli(1600L),
      renewedAt = Instant.ofEpochMilli(1200L),
      leaseUntil = Instant.ofEpochMilli(2200L)
    )
    val wire = original.asJson
    assertEquals(wire.hcursor.get[String]("kind"), Right("job.lease.renewed"))
    assertEquals(decode[Event](wire.noSpaces), Right(original))

  test("JobSucceeded closes open attempt and marks job terminal"):
    val requested: Event =
      Event.JobRequested(
        env.copy(t = Instant.ofEpochMilli(100L)),
        jobId,
        "X",
        Json.obj(),
        Nil,
        Instant.ofEpochMilli(100L),
        "",
        0,
        JobPrincipal.anonymous
      )
    val attempted: Event =
      Event.JobAttempted(
        env.copy(id = EventId("ev-2"), t = Instant.ofEpochMilli(100L)),
        jobId,
        1,
        None,
        Instant.ofEpochMilli(100L),
        None
      )
    val succeeded: Event =
      Event.JobSucceeded(
        env.copy(id = EventId("ev-3"), t = Instant.ofEpochMilli(120L)),
        jobId,
        1,
        Instant.ofEpochMilli(120L)
      )

    val state = List(requested, attempted, succeeded).foldLeft(Map.empty: RawDb) { (s, event) =>
      Projection.applyEvent(s, event, defs)
    }
    val job = decodeJob(state, jobId)
    assertEquals(job.status, JobStatus.Succeeded(at = Instant.ofEpochMilli(120L)))
    assertEquals(
      job.attempts.head.outcome,
      Some(JobAttemptOutcome.Succeeded(at = Instant.ofEpochMilli(120L)))
    )

  test("JobMaterialized persists the authoritative prepared payload and provenance"):
    val payload = Json.obj("recipient" -> Json.fromString("first@example.com"))
    val fingerprint = AsyncPayloadFingerprint(payload)
    val requested: Event = Event.JobRequested(
      env.copy(t = Instant.ofEpochMilli(100L)),
      jobId,
      "MailJob",
      Json.obj("userId" -> Json.fromString("u-1")),
      Nil,
      Instant.ofEpochMilli(100L),
      "",
      0,
      JobPrincipal.anonymous,
      PersistedAsyncDataMode.MaterializeOnceAtExecution(2, "schema-v2")
    )
    val materialized: Event = Event.JobMaterialized(
      env.copy(id = EventId("ev-2"), t = Instant.ofEpochMilli(110L)),
      jobId,
      payload,
      preparedVersion = 2,
      schemaFingerprint = "schema-v2",
      payloadFingerprint = fingerprint,
      materializedAt = Instant.ofEpochMilli(110L)
    )

    val state = List(requested, materialized).foldLeft(Map.empty: RawDb) { (s, event) =>
      Projection.applyEvent(s, event, defs)
    }
    val job = decodeJob(state, jobId)
    assertEquals(job.preparedPayload, Some(payload))
    assertEquals(job.preparedVersion, Some(2))
    assertEquals(job.preparedSchemaFingerprint, Some("schema-v2"))
    assertEquals(job.preparedPayloadFingerprint, Some(fingerprint))
    assertEquals(job.materializedAt, Some(Instant.ofEpochMilli(110L)))

  test("JobSkipped is terminal and closes an open attempt without pretending success"):
    val requested: Event = Event.JobRequested(
      env.copy(t = Instant.ofEpochMilli(100L)),
      jobId,
      "CleanupJob",
      Json.obj(),
      Nil,
      Instant.ofEpochMilli(100L),
      "",
      0,
      JobPrincipal.anonymous
    )
    val attempted: Event =
      Event.JobAttempted(
        env.copy(id = EventId("ev-2"), t = Instant.ofEpochMilli(100L)),
        jobId,
        1,
        None,
        Instant.ofEpochMilli(100L),
        None
      )
    val skipped: Event =
      Event.JobSkipped(
        env.copy(id = EventId("ev-3"), t = Instant.ofEpochMilli(120L)),
        jobId,
        "obsolete",
        Instant.ofEpochMilli(120L)
      )

    val state = List(requested, attempted, skipped).foldLeft(Map.empty: RawDb) { (s, event) =>
      Projection.applyEvent(s, event, defs)
    }
    val job = decodeJob(state, jobId)
    assertEquals(job.status, JobStatus.Skipped("obsolete", Instant.ofEpochMilli(120L)))
    assertEquals(
      job.attempts.head.outcome,
      Some(JobAttemptOutcome.Skipped("obsolete", Instant.ofEpochMilli(120L)))
    )

  test("JobCancelled marks job terminal without closing attempts"):
    val requested: Event =
      Event.JobRequested(
        env.copy(t = Instant.ofEpochMilli(100L)),
        jobId,
        "X",
        Json.obj(),
        Nil,
        Instant.ofEpochMilli(500L),
        "",
        0,
        JobPrincipal.anonymous
      )
    val cancelled: Event =
      Event.JobCancelled(
        env.copy(id = EventId("ev-2"), t = Instant.ofEpochMilli(200L)),
        jobId,
        "operator",
        Instant.ofEpochMilli(200L)
      )

    val state = List(requested, cancelled).foldLeft(Map.empty: RawDb) { (s, event) =>
      Projection.applyEvent(s, event, defs)
    }
    val job = decodeJob(state, jobId)
    assertEquals(
      job.status,
      JobStatus.Cancelled(reason = "operator", at = Instant.ofEpochMilli(200L))
    )
    assertEquals(job.attempts, Nil)
