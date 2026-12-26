package marcel.test

import java.nio.file.{Files, Path}
import java.time.Instant

import io.circe.parser.{decode, parse}
import io.circe.syntax.*
import io.circe.Json
import marcel.async.*
import marcel.auth.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.jobs.*
import marcel.read.*
import marcel.write.*
import marcel.codec.Codecs.given
import munit.FunSuite

/** Round-trip + wire-format pins for the tracked-effect lifecycle events, plus projection and
  * writer-invariant coverage for their `TrackedEffect` state transitions.
  *
  * The codec contract here is what pins the on-disk JSONL log shape — break it and every existing
  * app's log fails to replay.
  */
class TrackedEffectEventsSpec extends FunSuite:

  private val env: EventEnvelope =
    EventEnvelope(
      EventId("ev-1"),
      t = Instant.ofEpochMilli(100L),
      txn = TxnId("txn-1"),
      causation = None
    )

  private val teId: RefTo[TrackedEffect] = RefTo[TrackedEffect]("te-abc")
  private val jobId: RefTo[TrackedJob] = RefTo[TrackedJob]("job-abc")

  private def requested(
      envelope: EventEnvelope,
      effectType: String = "X",
      payload: Json = Json.obj(),
      context: List[Ref] = Nil,
      mode: EffectDeliveryMode = EffectDeliveryMode.ProviderIdempotent,
      principal: JobPrincipal = JobPrincipal.anonymous
  ): Event.EffectRequested =
    Event.EffectRequested(
      envelope,
      teId,
      effectType,
      mode,
      if mode == EffectDeliveryMode.ProviderIdempotent then Some(teId.value) else None,
      payload,
      context,
      principal
    )

  private def attempted(
      envelope: EventEnvelope,
      attemptNumber: Int,
      startedAt: Long,
      executionAttemptNumber: Int = 1
  ): Event.EffectAttempted =
    Event.EffectAttempted(
      envelope,
      teId,
      attemptNumber,
      jobId,
      executionAttemptNumber,
      Instant.ofEpochMilli(startedAt)
    )

  private def carrierRequested(
      at: Long = 100L,
      carrier: RefTo[TrackedJob] = jobId
  ): Event.JobRequested =
    Event.JobRequested(
      env.copy(id = EventId(s"${carrier.value}-requested"), t = Instant.ofEpochMilli(at)),
      carrier,
      BuiltInJobTypes.EffectExecution,
      Json.obj("trackedEffectId" -> teId.asJson),
      Nil,
      runAt = Instant.ofEpochMilli(at),
      groupKey = "",
      priority = 0,
      principal = JobPrincipal.anonymous
    )

  private def carrierAttempted(
      attemptNumber: Int = 1,
      at: Long = 200L,
      carrier: RefTo[TrackedJob] = jobId
  ): Event.JobAttempted =
    Event.JobAttempted(
      env.copy(
        id = EventId(s"${carrier.value}-attempted-$attemptNumber"),
        t = Instant.ofEpochMilli(at)
      ),
      carrier,
      attemptNumber,
      workerId = Some("worker-1"),
      startedAt = Instant.ofEpochMilli(at),
      leaseUntil = Some(Instant.ofEpochMilli(at + 1000L))
    )

  private def producedBy(
      attemptNumber: Int = 1,
      carrier: RefTo[TrackedJob] = jobId
  ): Option[CarrierClose] =
    Some(CarrierClose.ProducedBy(CarrierAttempt(carrier, attemptNumber)))

  // Codec round-trip — lifecycle cases

  test("Event.EffectRequested round-trips through circe"):
    val payload = Json.obj(
      "user" -> Json.fromString("u-1"),
      "lang" -> Json.fromString("pt-BR")
    )
    val original: Event = requested(
      env,
      "OnboardingEmailRequested",
      payload,
      List(Ref("u-1")),
      principal = JobPrincipal.Actor(Some(RefTo[User]("u-1")))
    )
    val wire = original.asJson.noSpaces
    assertEquals(decode[Event](wire), Right(original))

  test("legacy EffectRequested without principal fails decode"):
    val event = Event.EffectRequested(
      env,
      teId,
      "X",
      EffectDeliveryMode.ProviderIdempotent,
      Some(teId.value),
      Json.obj(),
      Nil,
      JobPrincipal.anonymous
    )
    val legacy = event.asJson.mapObject(_.remove("principal"))
    assert(decode[Event](legacy.noSpaces).isLeft)

  test("EffectRequested requires deliveryMode on the wire"):
    val event: Event = requested(env)
    val withoutMode = event.asJson.mapObject(_.remove("deliveryMode")).noSpaces
    assert(decode[Event](withoutMode).isLeft)

  test("Event.EffectAttempted round-trips through circe"):
    val original: Event =
      attempted(env, attemptNumber = 1, startedAt = 200L)
    val wire = original.asJson.noSpaces
    assertEquals(decode[Event](wire), Right(original))

  test("Event.EffectAttemptSucceeded round-trips through circe"):
    val original: Event =
      Event.EffectAttemptSucceeded(
        env,
        trackedEffectId = teId,
        attemptNumber = 1,
        finishedAt = Instant.ofEpochMilli(250L),
        carrierClose = Some(CarrierClose.ProducedBy(CarrierAttempt(jobId, 2)))
      )
    val wire = original.asJson.noSpaces
    assertEquals(decode[Event](wire), Right(original))

  test("a park repair supersession round-trips and is written only when it holds"):
    val resolvedBy = FrameworkPrincipal.SupervisorAdmin
    val succeeded: Event.EffectAttemptSucceeded = Event.EffectAttemptSucceeded(
      env,
      teId,
      attemptNumber = 1,
      finishedAt = Instant.ofEpochMilli(250L),
      carrierClose = producedBy(),
      isParkRepairSuperseded = true
    )
    val resolved: Event.EffectReconciliationResolved = Event.EffectReconciliationResolved(
      env,
      teId,
      EffectReconciliationResolution.ConfirmedSucceeded,
      "checked",
      resolvedBy,
      Instant.ofEpochMilli(250L),
      isParkRepairSuperseded = true
    )
    val drafts: List[EventDraft] = List(
      EventDraft.EffectAttemptSucceeded(
        teId,
        1,
        Instant.ofEpochMilli(250L),
        producedBy(),
        isParkRepairSuperseded = true
      ),
      EventDraft.EffectReconciliationResolved(
        teId,
        EffectReconciliationResolution.ConfirmedSucceeded,
        "checked",
        resolvedBy,
        Instant.ofEpochMilli(250L),
        isParkRepairSuperseded = true
      )
    )
    List[Event](succeeded, resolved).foreach { original =>
      assertEquals(original.asJson.hcursor.get[Boolean]("isParkRepairSuperseded"), Right(true))
      assertEquals(decode[Event](original.asJson.noSpaces), Right(original))
    }
    drafts.foreach(original =>
      assertEquals(decode[EventDraft](original.asJson.noSpaces), Right(original))
    )
    List[Event](
      succeeded.copy(isParkRepairSuperseded = false),
      resolved.copy(isParkRepairSuperseded = false)
    ).foreach { original =>
      assertEquals(original.asJson.hcursor.downField("isParkRepairSuperseded").focus, None)
      assertEquals(decode[Event](original.asJson.noSpaces), Right(original))
    }

  test("an EffectAttemptSucceeded without carrierClose decodes as None"):
    val original: Event =
      Event.EffectAttemptSucceeded(
        env,
        teId,
        attemptNumber = 1,
        finishedAt = Instant.ofEpochMilli(250L)
      )
    val legacy = original.asJson.mapObject(_.remove("carrierClose"))
    assertEquals(decode[Event](legacy.noSpaces), Right(original))

  test("Event.EffectLocalCompletionRejected round-trips through circe"):
    val original: Event = Event.EffectLocalCompletionRejected(
      env,
      trackedEffectId = teId,
      attemptNumber = 1,
      reason = "APP_EVENT_UNHANDLED: no handler",
      rejectedAt = Instant.ofEpochMilli(260L)
    )
    assertEquals(decode[Event](original.asJson.noSpaces), Right(original))

  test("EventDraft.EffectLocalCompletionRejected round-trips through circe"):
    val original: EventDraft = EventDraft.EffectLocalCompletionRejected(
      teId,
      attemptNumber = 1,
      reason = "WRITE_RULE_MISSING: no rule",
      rejectedAt = Instant.ofEpochMilli(260L)
    )
    assertEquals(decode[EventDraft](original.asJson.noSpaces), Right(original))

  test("Event.EffectAttemptFailed retryable round-trips through circe"):
    val original: Event = Event.EffectAttemptFailed(
      env,
      trackedEffectId = teId,
      attemptNumber = 1,
      error = "SMTP timeout",
      finishedAt = Instant.ofEpochMilli(300L),
      retryAt = Some(Instant.ofEpochMilli(360L)),
      outcomeUnknown = false
    )
    val wire = original.asJson.noSpaces
    assertEquals(decode[Event](wire), Right(original))

  test("Event.EffectAttemptFailed permanent (retryAt=None) round-trips"):
    val original: Event = Event.EffectAttemptFailed(
      env,
      trackedEffectId = teId,
      attemptNumber = 5,
      error = "user does not exist",
      finishedAt = Instant.ofEpochMilli(300L),
      retryAt = None,
      outcomeUnknown = false
    )
    val wire = original.asJson.noSpaces
    assertEquals(decode[Event](wire), Right(original))

  test("Event.EffectDispatchFailed round-trips through circe"):
    val original: Event = Event.EffectDispatchFailed(
      env,
      trackedEffectId = teId,
      reason = "causal actor is inactive",
      failedAt = Instant.ofEpochMilli(250L)
    )
    assertEquals(decode[Event](original.asJson.noSpaces), Right(original))

  private val declined: TestRefusal = TestRefusal.Refused("card declined")
  private val declinedJson: Json = declined.asJson

  test("failure events round-trip their known error"):
    val attempt: Event = Event.EffectAttemptFailed(
      env,
      teId,
      1,
      "Refused(card declined)",
      Instant.ofEpochMilli(300L),
      retryAt = None,
      outcomeUnknown = false,
      knownError = Some(declinedJson)
    )
    val dispatch: Event = Event.EffectDispatchFailed(
      env,
      teId,
      "Refused(card declined)",
      Instant.ofEpochMilli(250L),
      knownError = Some(declinedJson)
    )
    List(attempt, dispatch).foreach { original =>
      assertEquals(original.asJson.hcursor.downField("knownError").focus, Some(declinedJson))
      assertEquals(decode[Event](original.asJson.noSpaces), Right(original))
    }
    val draft: EventDraft = EventDraft.EffectDispatchFailed(
      teId,
      "Refused(card declined)",
      Instant.ofEpochMilli(250L),
      knownError = Some(declinedJson)
    )
    assertEquals(decode[EventDraft](draft.asJson.noSpaces), Right(draft))

  test("failure events without a known error leave the field out"):
    val attempt: Event = Event.EffectAttemptFailed(
      env,
      teId,
      1,
      "timeout",
      Instant.ofEpochMilli(300L),
      retryAt = None,
      outcomeUnknown = false
    )
    val dispatch: Event =
      Event.EffectDispatchFailed(env, teId, "actor deleted", Instant.ofEpochMilli(250L))
    List(attempt, dispatch).foreach(event =>
      assert(!event.asJson.asObject.exists(_.contains("knownError")), event.asJson.noSpaces)
    )

  test("tracked rows leave an absent known error out and keep a present one"):
    val at = Instant.ofEpochMilli(300L)
    val failed: EffectStatus = EffectStatus.Failed("timeout", at)
    val declined: EffectStatus = EffectStatus.Failed("declined", at, Some(declinedJson))
    val attempt: AttemptOutcome = AttemptOutcome.FailedAttempt("timeout", None, at)
    val refused: AttemptOutcome =
      AttemptOutcome.FailedAttempt("declined", None, at, Some(declinedJson))
    assertEquals(
      failed.asJson,
      Json.obj("Failed" -> Json.obj("reason" -> "timeout".asJson, "at" -> 300L.asJson))
    )
    assertEquals(
      attempt.asJson,
      Json.obj(
        "FailedAttempt" -> Json.obj(
          "error" -> "timeout".asJson,
          "stack" -> Json.Null,
          "at" -> 300L.asJson
        )
      )
    )
    List(failed, declined).foreach(status =>
      assertEquals(status.asJson.as[EffectStatus], Right(status))
    )
    List(attempt, refused).foreach(outcome =>
      assertEquals(outcome.asJson.as[AttemptOutcome], Right(outcome))
    )
    assertEquals(
      declined.asJson.hcursor.downField("Failed").downField("knownError").focus,
      Some(declinedJson)
    )

  test("EffectAttemptFailed requires outcomeUnknown on the wire"):
    val original: Event = Event.EffectAttemptFailed(
      env,
      teId,
      1,
      "timeout",
      Instant.ofEpochMilli(300L),
      None,
      outcomeUnknown = true
    )
    val withoutField = original.asJson.mapObject(_.remove("outcomeUnknown")).noSpaces
    assert(decode[Event](withoutField).isLeft)

  test("AtMostOnce request persists no provider idempotency key"):
    val state = Projection.applyEvent(
      Map.empty,
      requested(env, mode = EffectDeliveryMode.AtMostOnce),
      defs
    )
    val te = decodeTe(state, teId)
    assertEquals(te.deliveryMode, EffectDeliveryMode.AtMostOnce)
    assertEquals(te.providerIdempotencyKey, None)

  // Wire-format spot-checks (so a future encoder refactor doesn't silently flip key names)

  test("EffectRequested encodes with kind=effect.requested"):
    val payload = Json.obj("user" -> Json.fromString("u-1"))
    val ev: Event = requested(env, payload = payload, context = List(Ref("u-1")))
    val obj = ev.asJson.asObject.get
    assertEquals(obj("kind").flatMap(_.asString), Some("effect.requested"))
    assertEquals(obj("effectType").flatMap(_.asString), Some("X"))
    assertEquals(obj("trackedEffectId").flatMap(_.asString), Some("te-abc"))
    assertEquals(obj("payload"), Some(payload))

  test("EffectAttempted encodes with kind=effect.attempted"):
    val ev: Event = attempted(env, 3, 200L, executionAttemptNumber = 2)
    val obj = ev.asJson.asObject.get
    assertEquals(obj("kind").flatMap(_.asString), Some("effect.attempted"))
    assertEquals(obj("attemptNumber").flatMap(_.asNumber.flatMap(_.toInt)), Some(3))

  test("EffectAttemptFailed encodes retryAt=null when permanent"):
    val ev: Event =
      Event.EffectAttemptFailed(
        env,
        teId,
        5,
        "boom",
        finishedAt = Instant.ofEpochMilli(300L),
        retryAt = None,
        outcomeUnknown = false
      )
    val obj = ev.asJson.asObject.get
    assertEquals(obj("retryAt"), Some(Json.Null))

  // Projection: lifecycle events folded into TrackedEffect state

  private val defs: Map[EntityName, EntityDef[?]] =
    Map(
      EntityName("trackedEffect") -> summon[MarcelEntity[TrackedEffect]].entityDef,
      MarcelEntity.of[TrackedJob].name -> summon[MarcelEntity[TrackedJob]].entityDef
    )

  private def decodeTe(state: RawDb, id: RefTo[TrackedEffect]): TrackedEffect =
    val raw = state(EntityName("trackedEffect"))(id.toRef)
    TrackedEffectCodec.decodeFromMap(raw) match
      case Right(te) => te
      case Left(err) => fail(s"failed to decode TrackedEffect: $err")

  test("EffectRequested projects a fresh TrackedEffect with status=Queued, empty attempts"):
    val req: Event = requested(
      env.copy(t = Instant.ofEpochMilli(100L)),
      "OnboardingEmailRequested",
      Json.obj("user" -> Json.fromString("u-1")),
      List(Ref("u-1")),
      principal = JobPrincipal.Actor(Some(RefTo[User]("u-1")))
    )
    val state = Projection.applyEvent(Map.empty, req, defs)
    val te = decodeTe(state, teId)
    assertEquals(te.id, teId)
    assertEquals(te.effectType, "OnboardingEmailRequested")
    assertEquals(te.status, EffectStatus.Queued)
    assertEquals(te.deliveryMode, EffectDeliveryMode.ProviderIdempotent)
    assertEquals(te.providerIdempotencyKey, Some(teId.value))
    assertEquals(te.execution, ExecutionLink.Idle)
    assertEquals(te.attempts, Nil)
    assertEquals(te.localCompletionFailure, None)
    assertEquals(te.context, List(Ref("u-1")))
    assertEquals(te.principal, JobPrincipal.Actor(Some(RefTo[User]("u-1"))))
    assertEquals(te.createdAt, Instant.ofEpochMilli(100L))

    assertEquals(te.updatedAt, Instant.ofEpochMilli(100L))

  test("TrackedEffect rows written before localCompletionFailure decode it as None"):
    val state =
      Projection.applyEvent(Map.empty, requested(env.copy(t = Instant.ofEpochMilli(100L))), defs)
    val legacyRow = state(EntityName("trackedEffect"))(teId.toRef) - "localCompletionFailure"
    assertEquals(
      TrackedEffectCodec.decodeFromMap(legacyRow).map(_.localCompletionFailure),
      Right(None)
    )

  test("TrackedEffect rows written before reconciledThroughAttempt decode it as None"):
    val state =
      Projection.applyEvent(Map.empty, requested(env.copy(t = Instant.ofEpochMilli(100L))), defs)
    val legacyRow = state(EntityName("trackedEffect"))(teId.toRef) - "reconciledThroughAttempt"
    assertEquals(
      TrackedEffectCodec.decodeFromMap(legacyRow).map(_.reconciledThroughAttempt),
      Right(None)
    )

  test("EffectAttempted appends an open attempt and bumps status to Attempting"):
    val req: Event = requested(env.copy(t = Instant.ofEpochMilli(100L)))
    val att: Event = attempted(
      env.copy(id = EventId("ev-2"), t = Instant.ofEpochMilli(200L)),
      attemptNumber = 1,
      startedAt = 200L
    )
    val state =
      List(req, att).foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val te = decodeTe(state, teId)
    assertEquals(te.status, EffectStatus.Attempting)
    assertEquals(te.attempts.size, 1)
    assertEquals(te.attempts.head.attemptNumber, 1)
    assertEquals(te.attempts.head.startedAt, Instant.ofEpochMilli(200L))

    assertEquals(te.attempts.head.outcome, None)
    assertEquals(te.execution, ExecutionLink.Attempting(CarrierAttempt(jobId, 1)))
    assertEquals(te.attempts.head.carrierAttempt, CarrierAttempt(jobId, 1))
    assertEquals(te.updatedAt, Instant.ofEpochMilli(200L))

  test("EffectAttemptSucceeded closes the open attempt and transitions to status=Sent"):
    val req: Event = requested(env.copy(t = Instant.ofEpochMilli(100L)))
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val ok: Event =
      Event.EffectAttemptSucceeded(
        env.copy(t = Instant.ofEpochMilli(250L)),
        teId,
        attemptNumber = 1,
        finishedAt = Instant.ofEpochMilli(250L)
      )
    val state =
      List(req, att, ok).foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val te = decodeTe(state, teId)
    assertEquals(te.status, EffectStatus.Sent(at = Instant.ofEpochMilli(250L)))
    assertEquals(te.attempts.size, 1)
    assertEquals(
      te.attempts.head.outcome,
      Some(AttemptOutcome.Succeeded(at = Instant.ofEpochMilli(250L)))
    )
    assertEquals(te.execution, ExecutionLink.Idle)

  test("EffectLocalCompletionRejected preserves Sent and projects a typed repair signal"):
    val req: Event = requested(env.copy(t = Instant.ofEpochMilli(100L)))
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val ok: Event = Event.EffectAttemptSucceeded(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      1,
      Instant.ofEpochMilli(250L),
      producedBy()
    )
    val rejected: Event = Event.EffectLocalCompletionRejected(
      env.copy(t = Instant.ofEpochMilli(260L)),
      teId,
      1,
      "APP_EVENT_UNHANDLED: no handler",
      Instant.ofEpochMilli(260L)
    )
    val events = List(req, carrierRequested(), carrierAttempted(), att, ok, rejected)
    assertEquals(
      Writer.validateBatch(defs, TypedDb.detached(Map.empty), events, allowSystemEntities = true),
      Right(())
    )
    val state = events.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val te = decodeTe(state, teId)
    assertEquals(te.status, EffectStatus.Sent(Instant.ofEpochMilli(250L)))
    assertEquals(
      te.attempts.head.outcome,
      Some(AttemptOutcome.Succeeded(Instant.ofEpochMilli(250L)))
    )
    assertEquals(
      te.localCompletionFailure,
      Some(
        EffectLocalCompletionFailure("APP_EVENT_UNHANDLED: no handler", Instant.ofEpochMilli(260L))
      )
    )

  test("EffectLocalCompletionRejected also records terminal compensation repair without refire"):
    val req: Event = requested(env.copy(t = Instant.ofEpochMilli(100L)))
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val failed: Event = Event.EffectAttemptFailed(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      1,
      "provider rejected",
      Instant.ofEpochMilli(250L),
      retryAt = None,
      outcomeUnknown = false,
      carrierClose = producedBy()
    )
    val rejected: Event = Event.EffectLocalCompletionRejected(
      env.copy(t = Instant.ofEpochMilli(260L)),
      teId,
      1,
      "terminal compensation requires repair",
      Instant.ofEpochMilli(260L)
    )
    val events = List(req, carrierRequested(), carrierAttempted(), att, failed, rejected)
    assertEquals(
      Writer.validateBatch(defs, TypedDb.detached(Map.empty), events, allowSystemEntities = true),
      Right(())
    )
    val state = events.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val te = decodeTe(state, teId)
    assert(te.status.isInstanceOf[EffectStatus.Failed])
    assertEquals(
      te.localCompletionFailure,
      Some(
        EffectLocalCompletionFailure(
          "terminal compensation requires repair",
          Instant.ofEpochMilli(260L)
        )
      )
    )

  test("writer rejects local-completion failure before a settled provider outcome"):
    val req: Event = requested(env.copy(t = Instant.ofEpochMilli(100L)))
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val rejected: Event = Event.EffectLocalCompletionRejected(
      env.copy(t = Instant.ofEpochMilli(210L)),
      teId,
      1,
      "invalid local draft",
      Instant.ofEpochMilli(210L)
    )
    Writer.validateBatch(
      defs,
      TypedDb.detached(Map.empty),
      List(req, carrierRequested(), carrierAttempted(), att, rejected),
      allowSystemEntities = true
    ) match
      case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
        assert(reason.contains("provider outcome must be terminal first"), reason)
      case other => fail(s"expected invalid local-completion transition, got $other")

  test("writer rejects local-completion failure for a different attempt"):
    val req: Event = requested(env.copy(t = Instant.ofEpochMilli(100L)))
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val ok: Event = Event.EffectAttemptSucceeded(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      1,
      Instant.ofEpochMilli(250L),
      producedBy()
    )
    val rejected: Event = Event.EffectLocalCompletionRejected(
      env.copy(t = Instant.ofEpochMilli(260L)),
      teId,
      2,
      "invalid local draft",
      Instant.ofEpochMilli(260L)
    )
    val settled = List(req, carrierRequested(), carrierAttempted(), att, ok)
    Writer.validateBatch(
      defs,
      TypedDb.detached(Map.empty),
      settled :+ rejected,
      allowSystemEntities = true
    ) match
      case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
        assert(reason.contains("attempt 2 must already have a settled provider outcome"), reason)
      case other => fail(s"expected mismatched-attempt rejection, got $other")

  private val refiredCarrier = RefTo[TrackedJob]("job-refired")

  private def refiredHistory(
      mode: EffectDeliveryMode,
      afterPark: List[Event],
      afterSuccess: List[Event]
  ): List[Event] =
    List(
      requested(env.copy(id = EventId("requested"), t = Instant.ofEpochMilli(100L)), mode = mode),
      carrierRequested(),
      carrierAttempted(),
      attempted(env.copy(id = EventId("attempted-1"), t = Instant.ofEpochMilli(200L)), 1, 200L),
      Event.EffectNeedsManualReconciliation(
        env.copy(id = EventId("needs-1"), t = Instant.ofEpochMilli(250L)),
        teId,
        1,
        ManualParkReason.Unconsultable(ParkCause.NoAnswer),
        "provider outcome unknown",
        Instant.ofEpochMilli(250L),
        producedBy()
      )
    ) ++ afterPark ++ List(
      Event.EffectReconciliationResolved(
        env.copy(id = EventId("refire"), t = Instant.ofEpochMilli(300L)),
        teId,
        EffectReconciliationResolution.Refire,
        "provider lookup proved the first attempt was not sent",
        FrameworkPrincipal.SupervisorAdmin,
        Instant.ofEpochMilli(300L)
      ),
      carrierRequested(300L, refiredCarrier),
      carrierAttempted(1, 400L, refiredCarrier),
      Event.EffectAttempted(
        env.copy(id = EventId("attempted-2"), t = Instant.ofEpochMilli(400L)),
        teId,
        2,
        refiredCarrier,
        1,
        Instant.ofEpochMilli(400L)
      ),
      Event.EffectAttemptSucceeded(
        env.copy(id = EventId("succeeded-2"), t = Instant.ofEpochMilli(450L)),
        teId,
        2,
        Instant.ofEpochMilli(450L),
        producedBy(carrier = refiredCarrier)
      )
    ) ++ afterSuccess

  test("writer rejects delayed local-completion failure for a historical attempt"):
    val events = refiredHistory(EffectDeliveryMode.AtMostOnce, Nil, Nil)
    assertEquals(
      Writer.validateBatch(defs, TypedDb.detached(Map.empty), events, allowSystemEntities = true),
      Right(())
    )
    val state = events.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val delayed = Event.EffectLocalCompletionRejected(
      env.copy(id = EventId("delayed-rejection"), t = Instant.ofEpochMilli(460L)),
      teId,
      1,
      "stale first-attempt completion",
      Instant.ofEpochMilli(460L)
    )
    Writer.validateBatch(
      defs,
      TypedDb.detached(state),
      List(delayed),
      allowSystemEntities = true
    ) match
      case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
        assert(reason.contains("attempt 1 must already have a settled provider outcome"), reason)
      case other => fail(s"expected historical-attempt rejection, got $other")

  test("EffectAttemptFailed with retryAt -> status=Retrying, attempt closed with error"):
    val req: Event = requested(env.copy(t = Instant.ofEpochMilli(100L)))
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val failed: Event = Event.EffectAttemptFailed(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      attemptNumber = 1,
      error = "SMTP 503",
      finishedAt = Instant.ofEpochMilli(250L),
      retryAt = Some(Instant.ofEpochMilli(310L)),
      outcomeUnknown = false
    )
    val state =
      List(req, att, failed).foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val te = decodeTe(state, teId)
    assertEquals(te.status, EffectStatus.Retrying(retryAt = Instant.ofEpochMilli(310L)))
    assertEquals(te.attempts.size, 1)
    te.attempts.head.outcome match
      case Some(AttemptOutcome.FailedAttempt(error, None, at, _)) =>
        assertEquals(error, "SMTP 503")
        assertEquals(at, Instant.ofEpochMilli(250L))

      case other => fail(s"expected FailedAttempt, got $other")

  test("EffectAttemptFailed with retryAt=None -> terminal status=Failed"):
    val req: Event = requested(env.copy(t = Instant.ofEpochMilli(100L)))
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val failed: Event = Event.EffectAttemptFailed(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      attemptNumber = 1,
      error = "no such user",
      finishedAt = Instant.ofEpochMilli(250L),
      retryAt = None,
      outcomeUnknown = false
    )
    val state =
      List(req, att, failed).foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val te = decodeTe(state, teId)
    te.status match
      case EffectStatus.Failed(reason, at, _) =>
        assertEquals(reason, "no such user")
        assertEquals(at, Instant.ofEpochMilli(250L))

      case other => fail(s"expected Failed, got $other")

  test("EffectDispatchFailed transitions directly to Failed without attempt history"):
    val req: Event = requested(env.copy(t = Instant.ofEpochMilli(100L)))
    val failed: Event = Event.EffectDispatchFailed(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      reason = "causal actor is inactive",
      failedAt = Instant.ofEpochMilli(250L)
    )
    val queued = Projection.applyEvent(Map.empty, req, defs)
    assertEquals(
      Writer
        .validateBatch(defs, TypedDb.detached(queued), List(failed), allowSystemEntities = true),
      Right(())
    )
    val state = Projection.applyEvent(queued, failed, defs)
    val te = decodeTe(state, teId)
    assertEquals(
      te.status,
      EffectStatus.Failed("causal actor is inactive", Instant.ofEpochMilli(250L))
    )
    assertEquals(te.attempts, Nil)

  test("writer rejects EffectDispatchFailed while a provider attempt is open"):
    val req: Event = requested(env.copy(t = Instant.ofEpochMilli(100L)))
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val open = List(req, att)
      .foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val openEffect = decodeTe(open, teId)
    val trackedEffectName = MarcelEntity.of[TrackedEffect].name
    val inconsistent = open.updated(
      trackedEffectName,
      open(trackedEffectName).updated(
        teId.toRef,
        TrackedEffectCodec.encodeAsMap(
          openEffect.copy(
            status = EffectStatus.Queued,
            execution = ExecutionLink.Idle
          )
        )
      )
    )
    val invalid: Event = Event.EffectDispatchFailed(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      reason = "causal actor is inactive",
      failedAt = Instant.ofEpochMilli(250L)
    )
    Writer.validateBatch(
      defs,
      TypedDb.detached(inconsistent),
      List(invalid),
      allowSystemEntities = true
    ) match
      case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
        assert(reason.contains("provider attempt remains open"), reason)
      case other => fail(s"expected open-attempt rejection, got $other")

  test("writer rejects EffectDispatchFailed that leaves its carrier active"):
    val queued = List(requested(env.copy(t = Instant.ofEpochMilli(100L))), carrierRequested())
      .foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val dispatchFailed: Event = Event.EffectDispatchFailed(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      reason = "causal actor is inactive",
      failedAt = Instant.ofEpochMilli(250L)
    )
    val carrierCancelled: Event = Event.JobCancelled(
      env.copy(t = Instant.ofEpochMilli(250L)),
      jobId,
      "closed by effect settlement",
      Instant.ofEpochMilli(250L)
    )
    def validate(events: List[Event]) =
      Writer.validateBatch(defs, TypedDb.detached(queued), events, allowSystemEntities = true)
    validate(List(dispatchFailed)) match
      case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
        assert(reason.contains("references terminal TrackedEffect"), reason)
      case other => fail(s"expected an active carrier of a failed effect rejected, got $other")
    assertEquals(validate(List(dispatchFailed, carrierCancelled)), Right(()))

  test("writer rejects outcome-unknown failure without retry outside reconciliation lifecycle"):
    val req: Event = requested(env.copy(t = Instant.ofEpochMilli(100L)))
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val open = List(req, att)
      .foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val invalid: Event = Event.EffectAttemptFailed(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      attemptNumber = 1,
      error = "provider outcome unknown",
      finishedAt = Instant.ofEpochMilli(250L),
      retryAt = None,
      outcomeUnknown = true
    )
    Writer.validateBatch(
      defs,
      TypedDb.detached(open),
      List(invalid),
      allowSystemEntities = true
    ) match
      case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
        assert(reason.contains("must use EffectNeedsManualReconciliation"), reason)
      case other => fail(s"expected invalid unknown-outcome terminal transition, got $other")

  private def unknownOutcomeWithoutRetry(attemptNumber: Int): Event =
    Event.EffectAttemptFailed(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      attemptNumber = attemptNumber,
      error = "provider outcome unknown",
      finishedAt = Instant.ofEpochMilli(250L),
      retryAt = None,
      outcomeUnknown = true,
      carrierClose = producedBy()
    )

  private def openAttemptState(effectType: String, mode: EffectDeliveryMode): RawDb =
    List(
      requested(env.copy(t = Instant.ofEpochMilli(100L)), effectType = effectType, mode = mode),
      carrierRequested(),
      carrierAttempted(),
      attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    ).foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))

  test(
    "writer accepts an unknown outcome without retry for a provider-idempotent framework effect"
  ):
    val open = openAttemptState("MarcelNoticeRequested", EffectDeliveryMode.ProviderIdempotent)
    val failed = unknownOutcomeWithoutRetry(1)
    assertEquals(
      Writer
        .validateBatch(defs, TypedDb.detached(open), List(failed), allowSystemEntities = true)
        .isRight,
      true
    )
    val settled = decodeTe(Projection.applyEvent(open, failed, defs), teId)
    assert(settled.status.isInstanceOf[EffectStatus.Failed], settled.status.toString)
    assertEquals(
      settled.attempts.lastOption.flatMap(_.outcome),
      Some(AttemptOutcome.OutcomeUnknown("provider outcome unknown", Instant.ofEpochMilli(250L)))
    )

  test("writer still rejects an unknown outcome without retry for an AtMostOnce framework effect"):
    val open = openAttemptState("MarcelNoticeRequested", EffectDeliveryMode.AtMostOnce)
    Writer.validateBatch(
      defs,
      TypedDb.detached(open),
      List(unknownOutcomeWithoutRetry(1)),
      allowSystemEntities = true
    ) match
      case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
        assert(reason.contains("AtMostOnce"), reason)
      case other => fail(s"expected AtMostOnce rejection, got $other")

  test("writer still rejects an unknown outcome without retry for an app effect type"):
    val open = openAttemptState("MarceloNoticeRequested", EffectDeliveryMode.ProviderIdempotent)
    Writer.validateBatch(
      defs,
      TypedDb.detached(open),
      List(unknownOutcomeWithoutRetry(1)),
      allowSystemEntities = true
    ) match
      case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
        assert(reason.contains("must use EffectNeedsManualReconciliation"), reason)
      case other => fail(s"expected app-effect rejection, got $other")

  test("only a provider-idempotent framework effect can fail terminally on an unknown outcome"):
    List(
      ("MarcelNoticeRequested", EffectDeliveryMode.ProviderIdempotent, true),
      ("MarcelNoticeRequested", EffectDeliveryMode.AtMostOnce, false),
      ("NoticeRequested", EffectDeliveryMode.ProviderIdempotent, false),
      ("MarceloNotified", EffectDeliveryMode.ProviderIdempotent, false)
    ).foreach: (effectType, mode, expected) =>
      val effect = decodeTe(openAttemptState(effectType, mode), teId)
      assertEquals(effect.canFailTerminallyWhenOutcomeUnknown, expected, s"$effectType $mode")

  test("writer rejects retrying an outcome-unknown AtMostOnce attempt"):
    val req: Event =
      requested(env.copy(t = Instant.ofEpochMilli(100L)), mode = EffectDeliveryMode.AtMostOnce)
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val open = List(req, att)
      .foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val invalid: Event = Event.EffectAttemptFailed(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      attemptNumber = 1,
      error = "provider outcome unknown",
      finishedAt = Instant.ofEpochMilli(250L),
      retryAt = Some(Instant.ofEpochMilli(300L)),
      outcomeUnknown = true
    )
    Writer.validateBatch(
      defs,
      TypedDb.detached(open),
      List(invalid),
      allowSystemEntities = true
    ) match
      case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
        assert(reason.contains("AtMostOnce"), reason)
        assert(reason.contains("EffectNeedsManualReconciliation"), reason)
      case other => fail(s"expected invalid AtMostOnce unknown-outcome retry, got $other")

  test("writer accepts a known error only on an attempt that neither retries nor is unknown"):
    val open = openAttemptState("MarcelNoticeRequested", EffectDeliveryMode.ProviderIdempotent)
    def failedWith(retryAt: Option[Instant], outcomeUnknown: Boolean): Event =
      Event.EffectAttemptFailed(
        env.copy(t = Instant.ofEpochMilli(250L)),
        teId,
        attemptNumber = 1,
        error = "Refused(card declined)",
        finishedAt = Instant.ofEpochMilli(250L),
        retryAt = retryAt,
        outcomeUnknown = outcomeUnknown,
        knownError = Some(declinedJson),
        carrierClose = if retryAt.isEmpty then producedBy() else None
      )
    def validate(event: Event) =
      Writer.validateBatch(defs, TypedDb.detached(open), List(event), allowSystemEntities = true)
    assert(validate(failedWith(retryAt = None, outcomeUnknown = false)).isRight)
    List(
      failedWith(retryAt = Some(Instant.ofEpochMilli(300L)), outcomeUnknown = false),
      failedWith(retryAt = None, outcomeUnknown = true)
    ).foreach(contradictory =>
      assertEquals(
        validate(contradictory).left.toOption,
        Some(
          WriterError.InvalidEffectLifecycle(
            teId.toRef,
            "an attempt that ended with a known error cannot retry or have an unknown outcome"
          )
        )
      )
    )

  test("multiple attempts: retry chain accumulates history, terminal Sent on last"):
    val req: Event = requested(env.copy(t = Instant.ofEpochMilli(100L)))
    val a1: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val f1: Event =
      Event.EffectAttemptFailed(
        env.copy(t = Instant.ofEpochMilli(210L)),
        teId,
        1,
        "fail-1",
        Instant.ofEpochMilli(210L),
        Some(Instant.ofEpochMilli(220L)),
        outcomeUnknown = false
      )
    val a2: Event =
      attempted(env.copy(t = Instant.ofEpochMilli(220L)), 2, 220L, executionAttemptNumber = 2)
    val ok: Event = Event.EffectAttemptSucceeded(
      env.copy(t = Instant.ofEpochMilli(230L)),
      teId,
      2,
      Instant.ofEpochMilli(230L)
    )
    val events = List(req, a1, f1, a2, ok)
    val state = events.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val te = decodeTe(state, teId)
    assertEquals(te.status, EffectStatus.Sent(at = Instant.ofEpochMilli(230L)))
    assertEquals(te.attempts.size, 2)
    te.attempts.head.outcome match
      case Some(AttemptOutcome.FailedAttempt("fail-1", _, _, _)) => ()
      case other => fail(s"expected first attempt failed, got $other")
    te.attempts(1).outcome match
      case Some(AttemptOutcome.Succeeded(_)) => ()
      case other => fail(s"expected second attempt succeeded, got $other")

  test("EffectNeedsManualReconciliation closes the open attempt as OutcomeUnknown"):
    val req: Event =
      requested(env.copy(t = Instant.ofEpochMilli(100L)), mode = EffectDeliveryMode.AtMostOnce)
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val needs: Event = Event.EffectNeedsManualReconciliation(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      attemptNumber = 1,
      parkReason = ManualParkReason.Unconsultable(ParkCause.NoAnswer),
      reason = "provider outcome unknown",
      detectedAt = Instant.ofEpochMilli(250L)
    )
    val state = List(req, att, needs)
      .foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val te = decodeTe(state, teId)
    assertEquals(
      te.status,
      EffectStatus.NeedsManualReconciliation(
        ManualParkReason.Unconsultable(ParkCause.NoAnswer),
        "provider outcome unknown",
        Instant.ofEpochMilli(250L)
      )
    )
    assertEquals(
      te.attempts.head.outcome,
      Some(AttemptOutcome.OutcomeUnknown("provider outcome unknown", Instant.ofEpochMilli(250L)))
    )
    assertEquals(te.execution, ExecutionLink.Idle)

  test("Event.EffectNeedsManualReconciliation round-trips every park reason through circe"):
    val unconsultable = ManualParkReason.Unconsultable(ParkCause.KeyConflict)
    val gaveUp = ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.PolicyEnded)
    List(unconsultable, gaveUp).foreach { parkReason =>
      val original: Event = Event.EffectNeedsManualReconciliation(
        env,
        teId,
        1,
        parkReason,
        "unknown",
        Instant.ofEpochMilli(250L)
      )
      assertEquals(decode[Event](original.asJson.noSpaces), Right(original))
    }
    assertEquals(
      unconsultable.asJson.noSpaces,
      """{"Unconsultable":{"cause":{"KeyConflict":{}}}}"""
    )
    assertEquals(
      gaveUp.asJson.noSpaces,
      """{"AutomaticGaveUp":{"cause":{"NoAnswer":{}},"why":{"PolicyEnded":{}}}}"""
    )

  test("a stored park with a null or unknown parkReason fails to decode"):
    val legacyPark =
      """{"kind":"effect.needs-reconciliation","id":"park-1","t":250,"txn":"txn-1",""" +
        """"causation":null,"trackedEffectId":"te-abc","attemptNumber":1,""" +
        """"reason":"unknown","detectedAt":250,"recovery":null"""
    List("null", """{"Guessed":{"cause":{"NoAnswer":{}}}}""").foreach { parkReason =>
      val stored = s"""$legacyPark,"parkReason":$parkReason}"""
      assert(decode[Event](stored).isLeft, stored)
    }
    assertEquals(
      decode[Event](s"$legacyPark}").map {
        case park: Event.EffectNeedsManualReconciliation => park.parkReason
        case other => fail(s"expected a park, got $other")
      },
      Right(ManualParkReason.Unconsultable(ParkCause.Unrecorded))
    )

  test("a park draft without parkReason is rejected"):
    val draft: EventDraft = EventDraft.EffectNeedsManualReconciliation(
      teId,
      1,
      ManualParkReason.Unconsultable(ParkCause.NoAnswer),
      "unknown",
      Instant.ofEpochMilli(250L)
    )
    val encoded = draft.asJson
    assertEquals(decode[EventDraft](encoded.noSpaces), Right(draft))
    assert(
      decode[EventDraft](encoded.mapObject(_.remove("parkReason")).noSpaces).isLeft,
      encoded.noSpaces
    )

  private val parksWrittenBy111: List[(String, Event)] =
    Files
      .readString(Path.of("framework/test/resources/effect-needs-reconciliation-111.0.1.ndjson"))
      .linesIterator
      .filter(_.nonEmpty)
      .toList
      .map(line => line -> decode[Event](line).fold(error => fail(s"$error: $line"), identity))

  private val unrecorded = ManualParkReason.Unconsultable(ParkCause.Unrecorded)
  private val crashed = ManualParkReason.Unconsultable(ParkCause.CrashedMidAttempt)

  test("a park written by 111.0.1 replays as crashed when it kept recovery, else unrecorded"):
    val parks = parksWrittenBy111.map(_._2)
    assertEquals(
      parks.collect { case park: Event.EffectNeedsManualReconciliation =>
        (park.eventEnvelope.id.value, park.parkReason)
      },
      List(
        ("park-no-answer", unrecorded),
        ("park-crashed", crashed),
        ("park-key-conflict", unrecorded)
      )
    )
    val req: Event =
      requested(env.copy(t = Instant.ofEpochMilli(100L)), mode = EffectDeliveryMode.AtMostOnce)
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    assertEquals(
      parks.map(park =>
        decodeTe(
          List(req, att, park).foldLeft(Map.empty: RawDb)((s, e) =>
            Projection.applyEvent(s, e, defs)
          ),
          teId
        ).status
      ),
      List(
        unrecorded -> ("at-most-once provider outcome unknown; automatic retry is forbidden: " +
          "response timeout after send"),
        crashed -> ("process restarted after the at-most-once attempt was durably opened; the " +
          "provider outcome is unknown and automatic re-fire is forbidden"),
        unrecorded -> ("provider idempotency payload conflict; automatic retry is forbidden: " +
          "key reused with another body")
      ).map((parkReason, reason) =>
        EffectStatus.NeedsManualReconciliation(parkReason, reason, Instant.ofEpochMilli(250L))
      )
    )

  test("a park written by 111.0.1 re-encodes with its park reason and deciding carrier attempt"):
    parksWrittenBy111.zip(List(unrecorded, crashed, unrecorded)).foreach {
      case ((line, park), cause) =>
        val reencoded = park.asJson
        val written = parse(line).toOption.get
        val recovery = written.hcursor.downField("recovery")
        val decidedBy = for
          carrier <- recovery.get[RefTo[TrackedJob]]("executionJobId").toOption
          attemptNumber <- recovery.get[Int]("recoveryAttemptNumber").toOption
        yield CarrierClose.LegacyDecidedBy(CarrierAttempt(carrier, attemptNumber))
        assertEquals(reencoded.hcursor.downField("parkReason").focus, Some(cause.asJson))
        assertEquals(
          reencoded.hcursor.get[Option[CarrierClose]]("carrierClose"),
          Right(decidedBy)
        )
        assertEquals(
          reencoded.mapObject(_.remove("parkReason").remove("carrierClose")),
          written.mapObject(_.remove("recovery"))
        )
        assertEquals(decode[Event](reencoded.noSpaces), Right(park))
    }

  test("EffectReconciliationResolved refire preserves history and returns to Queued"):
    val req: Event =
      requested(env.copy(t = Instant.ofEpochMilli(100L)), mode = EffectDeliveryMode.AtMostOnce)
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val needs: Event = Event.EffectNeedsManualReconciliation(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      1,
      ManualParkReason.Unconsultable(ParkCause.NoAnswer),
      "unknown",
      Instant.ofEpochMilli(250L)
    )
    val resolved: Event = Event.EffectReconciliationResolved(
      env.copy(t = Instant.ofEpochMilli(300L)),
      teId,
      EffectReconciliationResolution.Refire,
      "provider lookup found no charge",
      RefTo[User]("admin-1"),
      Instant.ofEpochMilli(300L)
    )
    val wire = resolved.asJson.noSpaces
    assertEquals(decode[Event](wire), Right(resolved))
    val state = List(req, att, needs, resolved)
      .foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val te = decodeTe(state, teId)
    assertEquals(te.status, EffectStatus.Queued)
    assertEquals(te.attempts.size, 1)
    assertEquals(te.reconciledThroughAttempt, Some(1))

  private def exhaustedAfter(
      firstOutcomeUnknown: Boolean,
      lastKnownError: Option[Json] = None
  ): List[Event] =
    List(
      requested(env.copy(t = Instant.ofEpochMilli(100L))),
      carrierRequested(),
      carrierAttempted(),
      attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L),
      Event.EffectAttemptFailed(
        env.copy(t = Instant.ofEpochMilli(250L)),
        teId,
        attemptNumber = 1,
        error = "timeout",
        finishedAt = Instant.ofEpochMilli(250L),
        retryAt = Some(Instant.ofEpochMilli(260L)),
        outcomeUnknown = firstOutcomeUnknown
      ),
      carrierAttempted(2, 300L),
      attempted(env.copy(t = Instant.ofEpochMilli(300L)), 2, 300L, executionAttemptNumber = 2),
      Event.EffectAttemptFailed(
        env.copy(t = Instant.ofEpochMilli(350L)),
        teId,
        attemptNumber = 2,
        error = "refused",
        finishedAt = Instant.ofEpochMilli(350L),
        retryAt = None,
        outcomeUnknown = false,
        knownError = lastKnownError,
        carrierClose = producedBy(2)
      ),
      Event.EffectNeedsManualReconciliation(
        env.copy(t = Instant.ofEpochMilli(350L)),
        teId,
        attemptNumber = 2,
        parkReason = ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer),
        reason = "an earlier attempt's outcome is unknown",
        detectedAt = Instant.ofEpochMilli(350L)
      ),
      Event.EffectLocalCompletionRejected(
        env.copy(t = Instant.ofEpochMilli(360L)),
        teId,
        2,
        "reconciliation hook threw",
        Instant.ofEpochMilli(360L)
      )
    )

  test("a failed last attempt parks the effect after an earlier unknown outcome"):
    val events = exhaustedAfter(firstOutcomeUnknown = true)
    assertEquals(
      Writer.validateBatch(defs, TypedDb.detached(Map.empty), events, allowSystemEntities = true),
      Right(())
    )
    val te = decodeTe(
      events.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs)),
      teId
    )
    assertEquals(
      te.status,
      EffectStatus.NeedsManualReconciliation(
        ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer),
        "an earlier attempt's outcome is unknown",
        Instant.ofEpochMilli(350L)
      )
    )
    assertEquals(
      te.attempts.map(_.outcome),
      List(
        Some(AttemptOutcome.OutcomeUnknown("timeout", Instant.ofEpochMilli(250L))),
        Some(AttemptOutcome.FailedAttempt("refused", None, Instant.ofEpochMilli(350L)))
      )
    )

  test("a last attempt that ended with a known error parks after an earlier unknown outcome"):
    val events = exhaustedAfter(firstOutcomeUnknown = true, lastKnownError = Some(declinedJson))
    assertEquals(
      Writer.validateBatch(defs, TypedDb.detached(Map.empty), events, allowSystemEntities = true),
      Right(())
    )
    val te = decodeTe(
      events.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs)),
      teId
    )
    assertEquals(
      te.status,
      EffectStatus.NeedsManualReconciliation(
        ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer),
        "an earlier attempt's outcome is unknown",
        Instant.ofEpochMilli(350L)
      )
    )
    assertEquals(
      te.attempts.map(_.outcome),
      List(
        Some(AttemptOutcome.OutcomeUnknown("timeout", Instant.ofEpochMilli(250L))),
        Some(
          AttemptOutcome.FailedAttempt(
            "refused",
            None,
            Instant.ofEpochMilli(350L),
            Some(declinedJson)
          )
        )
      )
    )

  test("writer refuses to park a failed effect when no earlier outcome is unknown"):
    List(None, Some(declinedJson)).foreach: lastKnownError =>
      Writer.validateBatch(
        defs,
        TypedDb.detached(Map.empty),
        exhaustedAfter(firstOutcomeUnknown = false, lastKnownError),
        allowSystemEntities = true
      ) match
        case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
          assertEquals(
            reason,
            "a failed effect parks only when an earlier attempt's outcome is unknown"
          )
        case other => fail(s"expected a refused park with $lastKnownError, got $other")

  test("recovered provider success cannot cross an operator refire decision"):
    val recoverer = RefTo[TrackedJob]("job-recoverer")
    val history = validatedSteps(
      lostCarrierHistory(EffectDeliveryMode.AtMostOnce),
      List(
        List(carrierRequested(245L, recoverer)),
        List(
          carrierAttempted(1, 246L, recoverer),
          Event.EffectNeedsManualReconciliation(
            env.copy(id = EventId("needs"), t = Instant.ofEpochMilli(250L)),
            teId,
            1,
            ManualParkReason.Unconsultable(ParkCause.CrashedMidAttempt),
            "recovery could not prove provider outcome",
            Instant.ofEpochMilli(250L),
            carrierClose = producedBy(1, recoverer)
          )
        ),
        List(
          Event.EffectReconciliationResolved(
            env.copy(id = EventId("refire"), t = Instant.ofEpochMilli(300L)),
            teId,
            EffectReconciliationResolution.Refire,
            "operator proved the first attempt was not sent",
            FrameworkPrincipal.SupervisorAdmin,
            Instant.ofEpochMilli(300L)
          )
        )
      )
    )
    val state = history.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val staleSuccess = Event.EffectAttemptSucceeded(
      env.copy(id = EventId("stale-success"), t = Instant.ofEpochMilli(350L)),
      teId,
      1,
      Instant.ofEpochMilli(350L),
      Some(CarrierClose.ProducedAfterCarrierEnd(CarrierAttempt(jobId, 1)))
    )
    assertEquals(validateAfter(history.dropRight(1), List(staleSuccess)), Right(()))
    Writer.validateBatch(
      defs,
      TypedDb.detached(state),
      List(staleSuccess),
      allowSystemEntities = true
    ) match
      case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
        assert(reason.contains("cannot close attempt 1 from Queued"), reason)
      case other => fail(s"expected stale recovered provider success rejection, got $other")

  test("writer rejects an owned success closed apart from its carrier in either order"):
    val jobEntity = MarcelEntity.of[TrackedJob].name
    val withJobs = defs + (jobEntity -> summon[MarcelEntity[TrackedJob]].entityDef)
    val open = List(
      requested(env.copy(id = EventId("requested"), t = Instant.ofEpochMilli(100L))),
      Event.JobRequested(
        env.copy(id = EventId("job-requested"), t = Instant.ofEpochMilli(100L)),
        jobId,
        BuiltInJobTypes.EffectExecution,
        Json.obj("trackedEffectId" -> teId.asJson),
        Nil,
        runAt = Instant.ofEpochMilli(100L),
        groupKey = s"effect:${teId.value}",
        priority = 0,
        principal = JobPrincipal.anonymous
      ),
      Event.JobAttempted(
        env.copy(id = EventId("job-attempted"), t = Instant.ofEpochMilli(200L)),
        jobId,
        attemptNumber = 1,
        workerId = Some("worker-1"),
        startedAt = Instant.ofEpochMilli(200L),
        leaseUntil = Some(Instant.ofEpochMilli(300L))
      ),
      attempted(env.copy(id = EventId("attempted"), t = Instant.ofEpochMilli(200L)), 1, 200L)
    ).foldLeft(Map.empty: RawDb)((state, event) => Projection.applyEvent(state, event, withJobs))
    val effectClosed: Event.EffectAttemptSucceeded = Event.EffectAttemptSucceeded(
      env.copy(id = EventId("succeeded"), t = Instant.ofEpochMilli(250L)),
      teId,
      1,
      Instant.ofEpochMilli(250L)
    )
    val jobClosed = Event.JobSucceeded(
      env.copy(id = EventId("job-succeeded"), t = Instant.ofEpochMilli(250L)),
      jobId,
      1,
      Instant.ofEpochMilli(250L)
    )
    val held = CarrierAttempt(jobId, 1)
    assertEquals(
      List(List(effectClosed, jobClosed), List(jobClosed, effectClosed)).map(pair =>
        Writer.validateBatch(withJobs, TypedDb.detached(open), pair, allowSystemEntities = true)
      ),
      List(
        Left(
          WriterError.InvalidEffectLifecycle(
            teId.toRef,
            "a provider success must name the carrier attempt that produced it"
          )
        ),
        Left(
          WriterError.InvalidEffectLifecycle(
            teId.toRef,
            "a provider success must name the carrier attempt that produced it"
          )
        )
      )
    )
    assertEquals(
      Writer.validateBatch(
        withJobs,
        TypedDb.detached(open),
        List(effectClosed.copy(carrierClose = Some(CarrierClose.ProducedBy(held)))),
        allowSystemEntities = true
      ),
      Right(())
    )

  test("a recovered success credits its producing carrier attempt and supersedes the other"):
    val history: List[Event] = List(
      requested(env.copy(id = EventId("requested"), t = Instant.ofEpochMilli(100L))),
      Event.JobRequested(
        env.copy(id = EventId("job-requested"), t = Instant.ofEpochMilli(100L)),
        jobId,
        BuiltInJobTypes.EffectExecution,
        Json.obj("trackedEffectId" -> teId.asJson),
        Nil,
        runAt = Instant.ofEpochMilli(100L),
        groupKey = s"effect:${teId.value}",
        priority = 0,
        principal = JobPrincipal.anonymous
      ),
      Event.JobAttempted(
        env.copy(id = EventId("job-attempted-1"), t = Instant.ofEpochMilli(200L)),
        jobId,
        attemptNumber = 1,
        workerId = Some("worker-1"),
        startedAt = Instant.ofEpochMilli(200L),
        leaseUntil = Some(Instant.ofEpochMilli(250L))
      ),
      attempted(
        env.copy(id = EventId("effect-attempted-1"), t = Instant.ofEpochMilli(200L)),
        attemptNumber = 1,
        startedAt = 200L
      ),
      Event.EffectAttemptFailed(
        env.copy(id = EventId("effect-unknown-1"), t = Instant.ofEpochMilli(300L)),
        teId,
        attemptNumber = 1,
        error = "lease expired with provider outcome unknown",
        finishedAt = Instant.ofEpochMilli(300L),
        retryAt = Some(Instant.ofEpochMilli(300L)),
        outcomeUnknown = true
      ),
      Event.JobAttempted(
        env.copy(id = EventId("job-attempted-2"), t = Instant.ofEpochMilli(300L)),
        jobId,
        attemptNumber = 2,
        workerId = Some("worker-2"),
        startedAt = Instant.ofEpochMilli(300L),
        leaseUntil = Some(Instant.ofEpochMilli(400L))
      ),
      attempted(
        env.copy(id = EventId("effect-attempted-2"), t = Instant.ofEpochMilli(300L)),
        attemptNumber = 2,
        startedAt = 300L,
        executionAttemptNumber = 2
      )
    )
    assertEquals(
      Writer.validateBatch(defs, TypedDb.detached(Map.empty), history, allowSystemEntities = true),
      Right(())
    )
    val open = history.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val success: Event.EffectAttemptSucceeded = Event.EffectAttemptSucceeded(
      env.copy(id = EventId("recovered-success"), t = Instant.ofEpochMilli(350L)),
      teId,
      attemptNumber = 2,
      finishedAt = Instant.ofEpochMilli(350L)
    )
    val producer = CarrierAttempt(jobId, 1)
    val closing = success.copy(carrierClose = Some(CarrierClose.ProducedBy(producer)))
    val carrierCancelled = Event.JobCancelled(
      env.copy(id = EventId("carrier-closed"), t = Instant.ofEpochMilli(350L)),
      jobId,
      "closed by effect settlement",
      Instant.ofEpochMilli(350L)
    )
    assertEquals(Carrier.activeOf(open, decodeTe(open, teId)), Some(jobId))
    assertEquals(
      decodeTe(open, teId).attempts.map(_.carrierAttempt),
      List(producer, CarrierAttempt(jobId, 2))
    )
    assertEquals(
      Writer.validateBatch(defs, TypedDb.detached(open), List(closing), allowSystemEntities = true),
      Right(())
    )
    Writer.validateBatch(
      defs,
      TypedDb.detached(open),
      List(success, carrierCancelled),
      allowSystemEntities = true
    ) match
      case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
        assert(reason.contains("must name the carrier attempt that produced it"), reason)
      case other => fail(s"expected a separate carrier closing to be rejected, got $other")
    val closed = Projection.applyEvent(open, closing, defs)
    assert(decodeTe(closed, teId).status.isInstanceOf[EffectStatus.Sent])
    assertEquals(
      Carrier.jobRow(closed, jobId).get.status,
      JobStatus.Succeeded(Instant.ofEpochMilli(350L))
    )
    assertEquals(
      Carrier.jobRow(closed, jobId).get.attempts.map(_.outcome),
      List(
        Some(JobAttemptOutcome.Succeeded(Instant.ofEpochMilli(350L))),
        Some(JobAttemptOutcome.Superseded(Instant.ofEpochMilli(350L)))
      )
    )
    assertEquals(
      Carrier.batchErrors(open, closed, Projection.changedRows(closing)),
      Nil
    )
    val jobEntity = MarcelEntity.of[TrackedJob].name
    val reopened = Event.FieldUpdated(
      env.copy(id = EventId("carrier-reopened"), t = Instant.ofEpochMilli(360L)),
      jobEntity,
      jobId.toRef,
      Map("status" -> open(jobEntity)(jobId.toRef)("status")),
      Version(1)
    )
    Writer.validateBatch(
      defs + (jobEntity -> summon[MarcelEntity[TrackedJob]].entityDef),
      TypedDb.detached(closed),
      List(reopened),
      allowSystemEntities = true
    ) match
      case Left(WriterError.InvalidEffectLifecycle(_, reason)) =>
        assert(reason.contains("references terminal TrackedEffect"), reason)
      case other => fail(s"expected a reopened carrier of a closed effect rejected, got $other")
    val leftActive = Projection.applyEvent(open, success, defs)
    assertEquals(
      Carrier.batchErrors(open, leftActive, Projection.changedRows(success)),
      List(
        WriterError.InvalidEffectLifecycle(
          teId.toRef,
          s"nonterminal effect job '${jobId.value}' references terminal TrackedEffect " +
            s"'${teId.value}' (${decodeTe(leftActive, teId).status}); running it could repeat " +
            "an already-settled external effect"
        )
      )
    )

    List(CarrierAttempt(jobId, 3), CarrierAttempt(RefTo[TrackedJob]("job-other"), 2)).foreach {
      forged =>
        val forgedClose = success.copy(carrierClose = Some(CarrierClose.ProducedBy(forged)))
        Writer.validateBatch(
          defs,
          TypedDb.detached(open),
          List(forgedClose),
          allowSystemEntities = true
        ) match
          case Left(WriterError.InvalidEffectLifecycle(_, _)) => ()
          case other => fail(s"expected a forged producer $forged rejected, got $other")
    }

  private val closingsWrittenBy115: List[(String, Event)] =
    Files
      .readString(Path.of("framework/test/resources/effect-carrier-closings-115.0.0.ndjson"))
      .linesIterator
      .filter(_.nonEmpty)
      .toList
      .map(line => line -> decode[Event](line).fold(error => fail(s"$error: $line"), identity))

  test("a 115.0.0 log that closed each carrier with its own job event replays as it did"):
    val events = closingsWrittenBy115.map(_._2)
    events.foreach(event => assertEquals(decode[Event](event.asJson.noSpaces), Right(event)))
    assertEquals(events.flatMap(Carrier.closedBy), Nil)
    val jobEntity = MarcelEntity.of[TrackedJob].name
    val replayed = events.foldLeft(Map.empty: RawDb)((state, event) =>
      Projection.applyEvent(
        state,
        event,
        defs + (jobEntity -> summon[MarcelEntity[TrackedJob]].entityDef)
      )
    )
    def at(millis: Long) = Instant.ofEpochMilli(millis)
    def effect(name: String) = decodeTe(replayed, RefTo[TrackedEffect](s"te-$name"))
    def job(name: String) = Carrier.jobRow(replayed, RefTo[TrackedJob](s"job-$name")).get
    assertEquals(effect("sent").status, EffectStatus.Sent(at(250L)))
    assertEquals(effect("failed").status, EffectStatus.Failed("declined", at(260L)))
    assertEquals(
      effect("parked").status,
      EffectStatus.NeedsManualReconciliation(
        ManualParkReason.Unconsultable(ParkCause.NoAnswer),
        "outcome unknown",
        at(270L)
      )
    )
    assertEquals(
      List("sent", "failed", "parked").map(effect(_).execution),
      List.fill(3)(ExecutionLink.Idle)
    )
    assertEquals(
      List("sent", "failed", "parked").map(name => job(name).status),
      List(
        JobStatus.Succeeded(at(250L)),
        JobStatus.Cancelled("closed by effect settlement", at(260L)),
        JobStatus.Failed("outcome unknown", at(270L))
      )
    )
    assertEquals(
      List("sent", "failed", "parked").map(name => job(name).attempts.map(_.outcome)),
      List(
        List(Some(JobAttemptOutcome.Succeeded(at(250L)))),
        List(None),
        List(Some(JobAttemptOutcome.FailedAttempt("outcome unknown", at(270L))))
      )
    )

  test("only the carrier attempt that opened the provider attempt holds it"):
    val opened = openAttemptState("X", EffectDeliveryMode.AtMostOnce)
    val attempting = decodeTe(opened, teId)
    val sent = decodeTe(
      Projection.applyEvent(
        opened,
        Event.EffectAttemptSucceeded(env, teId, 1, Instant.ofEpochMilli(250L)),
        defs
      ),
      teId
    )
    assertEquals(
      List(
        attempting.isProviderAttemptHeldBy(CarrierAttempt(jobId, 1)),
        attempting.isProviderAttemptHeldBy(CarrierAttempt(jobId, 2)),
        attempting.isProviderAttemptHeldBy(CarrierAttempt(RefTo[TrackedJob]("job-other"), 1)),
        sent.isProviderAttemptHeldBy(CarrierAttempt(jobId, 1))
      ),
      List(true, false, false, false)
    )

  test("a closing that names a closed attempt of the carrier as its producer is rejected"):
    val open = openAttemptState("X", EffectDeliveryMode.ProviderIdempotent)
    val jobEntity = MarcelEntity.of[TrackedJob].name
    val carrier = Carrier.jobRow(open, jobId).get
    val closedAttempt = open.updated(
      jobEntity,
      open(jobEntity).updated(
        jobId.toRef,
        TrackedJobCodec.encodeAsMap(
          carrier.copy(attempts =
            carrier.attempts.map(
              _.copy(outcome = Some(JobAttemptOutcome.Superseded(Instant.ofEpochMilli(220L))))
            )
          )
        )
      )
    )
    val success =
      Event.EffectAttemptSucceeded(env, teId, 1, Instant.ofEpochMilli(250L), producedBy())
    assertEquals(
      Writer.validateBatch(defs, TypedDb.detached(open), List(success), allowSystemEntities = true),
      Right(())
    )
    assertEquals(
      Writer.validateBatch(
        defs,
        TypedDb.detached(closedAttempt),
        List(success),
        allowSystemEntities = true
      ),
      Left(
        WriterError.InvalidEffectLifecycle(
          teId.toRef,
          s"${CarrierAttempt(jobId, 1)} is not an open attempt of this effect's active carrier, " +
            "and its Success is not a late success on an attempt a recovery declared unknown"
        )
      )
    )

  test("a carrier request is rejected while the effect has an open attempt or an active carrier"):
    val second = carrierRequested(300L, RefTo[TrackedJob]("job-second"))
    val queued = List(requested(env.copy(t = Instant.ofEpochMilli(100L))), carrierRequested())
      .foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val lostAttempt = List(
      requested(env.copy(t = Instant.ofEpochMilli(100L))),
      attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    ).foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    List(queued, openAttemptState("X", EffectDeliveryMode.ProviderIdempotent), lostAttempt)
      .foreach(state =>
        Writer.validateBatch(
          defs,
          TypedDb.detached(state),
          List(second),
          allowSystemEntities = true
        ) match
          case Left(WriterError.InvalidEffectLifecycle(ref, _)) => assertEquals(ref, teId.toRef)
          case other => fail(s"expected the second carrier request rejected, got $other")
      )
    val unlinked = Projection.applyEvent(Map.empty, requested(env), defs)
    assertEquals(
      Writer
        .validateBatch(defs, TypedDb.detached(unlinked), List(second), allowSystemEntities = true),
      Right(())
    )
    assertEquals(
      decodeTe(Projection.applyEvent(unlinked, second, defs), teId).execution,
      ExecutionLink.Queued(second.trackedJobId)
    )

  test("a carrier request on a closed effect leaves the effect unchanged"):
    val sent = List(
      requested(env.copy(t = Instant.ofEpochMilli(100L))),
      carrierRequested(),
      carrierAttempted(),
      attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L),
      Event.EffectAttemptSucceeded(env, teId, 1, Instant.ofEpochMilli(250L), producedBy())
    ).foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val duplicate = carrierRequested(300L, RefTo[TrackedJob]("job-duplicate"))
    val replayed = Projection.applyEvent(sent, duplicate, defs)
    assertEquals(decodeTe(replayed, teId), decodeTe(sent, teId))
    assertEquals(decodeTe(replayed, teId).execution, ExecutionLink.Idle)

  test("a raw field update cannot edit an effect's execution link"):
    val open = openAttemptState("X", EffectDeliveryMode.ProviderIdempotent)
    val relinked = Event.FieldUpdated(
      env.copy(id = EventId("relinked"), t = Instant.ofEpochMilli(300L)),
      EntityName("trackedEffect"),
      teId.toRef,
      Map(
        "execution" -> TrackedEffectCodec.encodeAsMap(
          decodeTe(open, teId).copy(execution = ExecutionLink.Idle)
        )("execution")
      ),
      Version(1)
    )
    assertEquals(
      Writer
        .validateBatch(defs, TypedDb.detached(open), List(relinked), allowSystemEntities = true),
      Left(
        WriterError.InvalidEffectLifecycle(
          teId.toRef,
          "only effect and job lifecycle events change an effect's execution link"
        )
      )
    )

  private val linksWrittenBy1151: List[Event] =
    Files
      .readString(Path.of("framework/test/resources/effect-execution-link-115.1.0.ndjson"))
      .linesIterator
      .filter(_.nonEmpty)
      .toList
      .map(line => decode[Event](line).fold(error => fail(s"$error: $line"), identity))

  test("a 115.1.0 log replays its carrier links, recovered producers and duplicate requests"):
    linksWrittenBy1151.foreach(event =>
      assertEquals(decode[Event](event.asJson.noSpaces), Right(event))
    )
    val replayed = linksWrittenBy1151.foldLeft(Map.empty: RawDb)((state, event) =>
      Projection.applyEvent(state, event, defs)
    )
    def effect(name: String) = decodeTe(replayed, RefTo[TrackedEffect](s"te-$name"))
    def job(name: String) = Carrier.jobRow(replayed, RefTo[TrackedJob](s"job-$name")).get
    def at(millis: Long) = Instant.ofEpochMilli(millis)
    def lostAttempt(name: String) = CarrierAttempt(RefTo[TrackedJob](s"job-$name-1"), 1)
    assertEquals(effect("lost-pi").execution, ExecutionLink.Attempting(lostAttempt("lost-pi")))
    assertEquals(
      effect("lost-amo").execution,
      ExecutionLink.Recovering(lostAttempt("lost-amo"), RefTo[TrackedJob]("job-lost-amo-2"))
    )
    List("lost-pi", "lost-amo").foreach { name =>
      assertEquals(effect(name).executionErrors, Nil)
      assertEquals(job(s"$name-1").status, JobStatus.Cancelled("operator cancelled", at(250L)))
      assertEquals(job(s"$name-2").status, JobStatus.Queued)
    }
    assertEquals(effect("dup").status, EffectStatus.Sent(at(250L)))
    assertEquals(effect("dup").execution, ExecutionLink.Idle)
    assertEquals(job("dup-1").status, JobStatus.Succeeded(at(250L)))
    assertEquals(
      job("dup-2").status,
      JobStatus.Cancelled("tracked effect already terminal", at(310L))
    )
    val recovered = linksWrittenBy1151.collect {
      case succeeded: Event.EffectAttemptSucceeded
          if succeeded.trackedEffectId.value == "te-recovered" =>
        succeeded.carrierClose
    }
    assertEquals(
      recovered,
      List(Some(CarrierClose.ProducedBy(CarrierAttempt(RefTo[TrackedJob]("job-recovered"), 1))))
    )
    assertEquals(
      job("recovered").attempts.map(_.outcome),
      List(
        Some(JobAttemptOutcome.Succeeded(at(350L))),
        Some(JobAttemptOutcome.Superseded(at(350L)))
      )
    )
    assertEquals(
      effect("recovered").attempts.map(_.carrierAttempt),
      List(
        CarrierAttempt(RefTo[TrackedJob]("job-recovered"), 1),
        CarrierAttempt(RefTo[TrackedJob]("job-recovered"), 2)
      )
    )

  private val openEffectsWrittenBy115: List[(String, Event)] =
    Files
      .readString(Path.of("framework/test/resources/effect-carrier-pointer-115.0.0.ndjson"))
      .linesIterator
      .filter(_.nonEmpty)
      .toList
      .map(line => line -> decode[Event](line).fold(error => fail(s"$error: $line"), identity))

  test("a 115.0.0 log replays each open effect naming its carrier across a retry"):
    openEffectsWrittenBy115.foreach((_, event) =>
      assertEquals(decode[Event](event.asJson.noSpaces), Right(event))
    )
    val jobEntity = MarcelEntity.of[TrackedJob].name
    val withJobs = defs + (jobEntity -> summon[MarcelEntity[TrackedJob]].entityDef)
    val replayed = openEffectsWrittenBy115
      .map(_._2)
      .foldLeft(Map.empty: RawDb)((state, event) => Projection.applyEvent(state, event, withJobs))
    def effect(name: String) = decodeTe(replayed, RefTo[TrackedEffect](s"te-$name"))
    assertEquals(
      List("queued", "retrying").map(name => (effect(name).status, effect(name).execution)),
      List(
        (EffectStatus.Queued, ExecutionLink.Queued(RefTo[TrackedJob]("job-queued"))),
        (
          EffectStatus.Retrying(Instant.ofEpochMilli(400L)),
          ExecutionLink.Queued(RefTo[TrackedJob]("job-retrying"))
        )
      )
    )
    assertEquals(
      ExpectedEffect.of(replayed, effect("retrying")),
      ExpectedEffect(
        RefTo[TrackedEffect]("te-retrying"),
        EffectStatus.Retrying(Instant.ofEpochMilli(400L)),
        ExecutionLink.Queued(RefTo[TrackedJob]("job-retrying")),
        isCarrierActive = true
      )
    )
    val skippedAt = Instant.ofEpochMilli(500L)
    List("queued", "retrying").foreach { name =>
      val open = effect(name)
      val closedByMigration = Event.FieldUpdated(
        env.copy(id = EventId(s"$name-skipped"), t = skippedAt),
        EntityName("trackedEffect"),
        open.id.toRef,
        Map(
          "status" -> TrackedEffectCodec.encodeAsMap(
            open.copy(status = EffectStatus.Skipped("migrated", skippedAt))
          )("status")
        ),
        Version(1)
      )
      assertEquals(
        Writer.validateBatch(
          withJobs,
          TypedDb.detached(replayed),
          List(closedByMigration),
          allowSystemEntities = true
        ),
        Left(
          WriterError.InvalidEffectLifecycle(
            open.id.toRef,
            s"${EffectStatus.Skipped("migrated", skippedAt)} must not keep carrier link " +
              s"${ExecutionLink.Queued(RefTo[TrackedJob](s"job-$name"))}"
          )
        )
      )
    }

  test(
    "Refire archives the active local failure so a later framework-only settlement can record its own"
  ):
    val events = refiredHistory(
      EffectDeliveryMode.ProviderIdempotent,
      List(
        Event.EffectLocalCompletionRejected(
          env.copy(id = EventId("local-rejected-1"), t = Instant.ofEpochMilli(260L)),
          teId,
          1,
          "first compensation read conflicted",
          Instant.ofEpochMilli(260L)
        )
      ),
      List(
        Event.EffectLocalCompletionRejected(
          env.copy(id = EventId("local-rejected-2"), t = Instant.ofEpochMilli(460L)),
          teId,
          2,
          "second completion read conflicted",
          Instant.ofEpochMilli(460L)
        )
      )
    )

    assertEquals(
      Writer.validateBatch(defs, TypedDb.detached(Map.empty), events, allowSystemEntities = true),
      Right(())
    )
    val refiredState =
      events.take(7).foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    assertEquals(decodeTe(refiredState, teId).localCompletionFailure, None)
    val state = events.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val te = decodeTe(state, teId)
    assertEquals(te.status, EffectStatus.Sent(Instant.ofEpochMilli(450L)))
    assertEquals(te.attempts.size, 2)
    assertEquals(
      te.localCompletionFailure,
      Some(
        EffectLocalCompletionFailure(
          "second completion read conflicted",
          Instant.ofEpochMilli(460L)
        )
      )
    )
    assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 2)

  test("reconciliation resolution requires a real User or the framework supervisor principal"):
    val req: Event =
      requested(env.copy(t = Instant.ofEpochMilli(100L)), mode = EffectDeliveryMode.AtMostOnce)
    val att: Event = attempted(env.copy(t = Instant.ofEpochMilli(200L)), 1, 200L)
    val needs: Event = Event.EffectNeedsManualReconciliation(
      env.copy(t = Instant.ofEpochMilli(250L)),
      teId,
      1,
      ManualParkReason.Unconsultable(ParkCause.NoAnswer),
      "unknown",
      Instant.ofEpochMilli(250L)
    )
    val base = List(req, att, needs)
      .foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    val human = RefTo[User]("admin-1")
    def resolved(by: RefTo[User]): Event = Event.EffectReconciliationResolved(
      env.copy(id = EventId(s"resolved-${by.value}"), t = Instant.ofEpochMilli(300L)),
      teId,
      EffectReconciliationResolution.ConfirmedSucceeded,
      "verified at provider",
      by,
      Instant.ofEpochMilli(300L)
    )

    Writer.validateBatch(
      defs,
      TypedDb.detached(base),
      List(resolved(human)),
      allowSystemEntities = true
    ) match
      case Left(WriterError.MissingRef(entity, ref)) =>
        assertEquals(entity, EntityName("user"))
        assertEquals(ref, human.toRef)
      case other => fail(s"expected missing reconciliation principal, got $other")

    val withHuman = base.updated(
      EntityName("user"),
      Map(human.toRef -> Map.empty)
    )
    assertEquals(
      Writer.validateBatch(
        defs,
        TypedDb.detached(withHuman),
        List(resolved(human)),
        allowSystemEntities = true
      ),
      Right(())
    )
    assertEquals(
      Writer.validateBatch(
        defs,
        TypedDb.detached(base),
        List(resolved(FrameworkPrincipal.SupervisorAdmin)),
        allowSystemEntities = true
      ),
      Right(())
    )

  private val withJobDefs: Map[EntityName, EntityDef[?]] =
    defs + (MarcelEntity.of[TrackedJob].name -> summon[MarcelEntity[TrackedJob]].entityDef)

  private def validateAfter(history: List[Event], batch: List[Event]) =
    val state =
      history.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, withJobDefs))
    Writer.validateBatch(withJobDefs, TypedDb.detached(state), batch, allowSystemEntities = true)

  private def rejectionOf(result: Either[WriterError, Unit]): String = result match
    case Left(WriterError.InvalidEffectLifecycle(_, reason)) => reason
    case other => fail(s"expected an effect lifecycle rejection, got $other")

  // Only a log written before 116.0.0 ends a carrier that holds an attempt.
  private def lostCarrierHistory(mode: EffectDeliveryMode): List[Event] =
    val lostAt = Instant.ofEpochMilli(240L)
    List(
      requested(env.copy(id = EventId("requested"), t = Instant.ofEpochMilli(100L)), mode = mode),
      carrierRequested(),
      carrierAttempted(),
      attempted(env.copy(id = EventId("attempted"), t = Instant.ofEpochMilli(200L)), 1, 200L),
      Event.JobCancelled(env.copy(id = EventId("lost"), t = lostAt), jobId, "worker lost", lostAt)
    )

  private def validatedSteps(history: List[Event], batches: List[List[Event]]): List[Event] =
    batches.foldLeft(history) { (past, batch) =>
      assertEquals(validateAfter(past, batch), Right(()), batch)
      past ++ batch
    }

  test("a lost carrier closes its attempt only in the shape its delivery mode dictates"):
    val lostAt = Instant.ofEpochMilli(300L)
    val replacement = RefTo[TrackedJob]("job-replacement")
    val lost = Some(CarrierClose.Lost(CarrierAttempt(jobId, 1)))
    val retry: Event.EffectAttemptFailed = Event.EffectAttemptFailed(
      env.copy(id = EventId("retry"), t = lostAt),
      teId,
      1,
      "carrier lost",
      lostAt,
      Some(lostAt),
      outcomeUnknown = true,
      carrierClose = lost
    )
    val park: Event.EffectNeedsManualReconciliation = Event.EffectNeedsManualReconciliation(
      env.copy(id = EventId("park"), t = lostAt),
      teId,
      1,
      crashed,
      "carrier lost",
      lostAt,
      lost
    )
    val atMostOnce = lostCarrierHistory(EffectDeliveryMode.AtMostOnce)
    val idempotent = lostCarrierHistory(EffectDeliveryMode.ProviderIdempotent)
    val request = carrierRequested(300L, replacement)
    assertEquals(validateAfter(idempotent, List(retry, request)), Right(()))
    val unreplaced = rejectionOf(validateAfter(idempotent, List(retry)))
    assert(unreplaced.contains("the same batch must request its replacement"), unreplaced)
    val knownIdempotent = rejectionOf(
      validateAfter(idempotent, List(retry.copy(outcomeUnknown = false), request))
    )
    assert(
      knownIdempotent.contains("a lost provider-idempotent attempt ends only"),
      knownIdempotent
    )
    val lostPark = rejectionOf(validateAfter(atMostOnce, List(park)))
    assert(lostPark.contains("only a recovering carrier requested for it decides"), lostPark)
    rejectionOf(validateAfter(atMostOnce, List(retry, request))): Unit
    val unnamed = rejectionOf(validateAfter(atMostOnce, List(park.copy(carrierClose = None))))
    assert(unnamed.contains("only a recovering carrier requested for it decides"), unnamed)
    val recovered = validatedSteps(
      atMostOnce,
      List(List(request), List(carrierAttempted(1, 300L, replacement)))
    )
    assertEquals(
      decodeTe(
        recovered.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs)),
        teId
      ).execution,
      ExecutionLink.Recovering(CarrierAttempt(jobId, 1), replacement)
    )
    assertEquals(
      validateAfter(recovered, List(park.copy(carrierClose = producedBy(1, replacement)))),
      Right(())
    )
    val unnamedRetry = rejectionOf(
      validateAfter(recovered, List(retry.copy(outcomeUnknown = false, carrierClose = None)))
    )
    assert(unnamedRetry.contains("only a park by its recovering carrier decides"), unnamedRetry)

  private def openedHistory(mode: EffectDeliveryMode): List[Event] = List(
    requested(env.copy(id = EventId("requested"), t = Instant.ofEpochMilli(100L)), mode = mode),
    carrierRequested(),
    carrierAttempted(),
    attempted(env.copy(id = EventId("attempted"), t = Instant.ofEpochMilli(200L)), 1, 200L)
  )

  private def unknownRetry(attemptNumber: Int, at: Long): Event.EffectAttemptFailed =
    Event.EffectAttemptFailed(
      env.copy(id = EventId(s"retry-$attemptNumber"), t = Instant.ofEpochMilli(at)),
      teId,
      attemptNumber,
      "timeout",
      Instant.ofEpochMilli(at),
      Some(Instant.ofEpochMilli(at)),
      outcomeUnknown = true
    )

  test("only the carrier attempt holding the provider attempt decides its definite failure"):
    val reattempted = openedHistory(EffectDeliveryMode.ProviderIdempotent) ++ List(
      unknownRetry(1, 250L),
      carrierAttempted(2, 300L),
      attempted(env.copy(id = EventId("attempted-2"), t = Instant.ofEpochMilli(300L)), 2, 300L, 2)
    )
    def declinedBy(attemptNumber: Int) = Event.EffectAttemptFailed(
      env.copy(id = EventId("declined"), t = Instant.ofEpochMilli(350L)),
      teId,
      2,
      "declined",
      Instant.ofEpochMilli(350L),
      None,
      outcomeUnknown = false,
      carrierClose = producedBy(attemptNumber)
    )
    val stale = rejectionOf(validateAfter(reattempted, List(declinedBy(1))))
    assert(stale.contains("settles no attempt of this effect"), stale)
    assertEquals(validateAfter(reattempted, List(declinedBy(2))), Right(()))

  test("a carrier attempt opens at most one provider attempt"):
    val retried = openedHistory(EffectDeliveryMode.ProviderIdempotent) :+ unknownRetry(1, 250L)
    val reused = rejectionOf(
      validateAfter(
        retried,
        List(
          attempted(env.copy(id = EventId("attempted-2"), t = Instant.ofEpochMilli(300L)), 2, 300L)
        )
      )
    )
    assert(reused.contains(s"${CarrierAttempt(jobId, 1)} already opened attempt 1"), reused)

  test("a late answer lands only on an attempt a recovery parked, not on an ordinary park"):
    val opened = openedHistory(EffectDeliveryMode.AtMostOnce)
    def parked(cause: ParkCause, decider: Int) = Event.EffectNeedsManualReconciliation(
      env.copy(id = EventId("parked"), t = Instant.ofEpochMilli(300L)),
      teId,
      1,
      ManualParkReason.Unconsultable(cause),
      "outcome unknown",
      Instant.ofEpochMilli(300L),
      producedBy(decider)
    )
    val lateAnswer = Event.EffectAttemptSucceeded(
      env.copy(id = EventId("late"), t = Instant.ofEpochMilli(400L)),
      teId,
      1,
      Instant.ofEpochMilli(400L),
      Some(CarrierClose.ProducedAfterCarrierEnd(CarrierAttempt(jobId, 1)))
    )
    val ordinary = validatedSteps(opened, List(List(parked(ParkCause.NoAnswer, 1))))
    val refused = rejectionOf(validateAfter(ordinary, List(lateAnswer)))
    assert(
      refused.contains("is not a late success on an attempt a recovery declared unknown"),
      refused
    )
    val recovered = validatedSteps(
      opened,
      List(List(carrierAttempted(2, 300L), parked(ParkCause.CrashedMidAttempt, 2)))
    )
    assertEquals(validateAfter(recovered, List(lateAnswer)), Right(()))

  test("a recovery's claim leaves the attempt it took over only its late success"):
    val recovered = openedHistory(EffectDeliveryMode.AtMostOnce) :+ carrierAttempted(2, 300L)
    val raw =
      recovered.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, withJobDefs))
    val original = CarrierAttempt(jobId, 1)
    val recovery = CarrierAttempt(jobId, 2)
    val held = ExecutionLink.Attempting(original)
    def settled(producer: CarrierAttempt, answer: ProducerAnswer) =
      Carrier.settledAttempt(raw, decodeTe(raw, teId), producer, answer)
    assertEquals(
      settled(original, ProducerAnswer.Undecided),
      Left(s"$original's Undecided settles no attempt of this effect under $held")
    )
    assertEquals(
      settled(original, ProducerAnswer.DefiniteFailure),
      Left(s"$original's DefiniteFailure settles no attempt of this effect under $held")
    )
    assertEquals(
      settled(original, ProducerAnswer.Success),
      Right(SettledAttempt(1, CarrierClose.ProducedBy(original), SettleAuthority.ProviderAnswer))
    )
    assertEquals(
      settled(recovery, ProducerAnswer.Undecided),
      Right(SettledAttempt(1, CarrierClose.ProducedBy(recovery), SettleAuthority.LiveClaim))
    )
    val parkedByOriginal = Event.EffectNeedsManualReconciliation(
      env.copy(id = EventId("parked-by-original"), t = Instant.ofEpochMilli(310L)),
      teId,
      1,
      ManualParkReason.Unconsultable(ParkCause.NoAnswer),
      "outcome unknown",
      Instant.ofEpochMilli(310L),
      producedBy(1)
    )
    assertEquals(
      rejectionOf(validateAfter(recovered, List(parkedByOriginal))),
      s"$original's Undecided settles no attempt of this effect under $held"
    )

  test("only a provider success settles the held attempt without a live claim"):
    val opened = openedHistory(EffectDeliveryMode.AtMostOnce)
    val raw = opened.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, withJobDefs))
    val producer = CarrierAttempt(jobId, 1)
    def authorityOf(answer: ProducerAnswer) =
      Carrier.settledAttempt(raw, decodeTe(raw, teId), producer, answer).map(_.authority)
    assertEquals(authorityOf(ProducerAnswer.Success), Right(SettleAuthority.ProviderAnswer))
    assertEquals(authorityOf(ProducerAnswer.DefiniteFailure), Right(SettleAuthority.LiveClaim))
    assertEquals(authorityOf(ProducerAnswer.Undecided), Right(SettleAuthority.LiveClaim))

  test("a carrier ends while it holds the provider attempt only in a batch that closes it"):
    val opened = openedHistory(EffectDeliveryMode.ProviderIdempotent)
    val cancelledAt = Instant.ofEpochMilli(300L)
    val cancelled =
      Event.JobCancelled(
        env.copy(id = EventId("cancelled"), t = cancelledAt),
        jobId,
        "x",
        cancelledAt
      )
    val implicitLoss = rejectionOf(validateAfter(opened, List(cancelled)))
    assert(implicitLoss.contains("the same batch must close that attempt"), implicitLoss)
    val lostRetry =
      unknownRetry(1, 300L).copy(carrierClose = Some(CarrierClose.Lost(CarrierAttempt(jobId, 1))))
    val replacement = carrierRequested(300L, RefTo[TrackedJob]("job-replacement"))
    assertEquals(validateAfter(opened, List(cancelled, lostRetry, replacement)), Right(()))

  test("a live attempts update is validated as written; an untranslatable one fails replay"):
    val opened = openedHistory(EffectDeliveryMode.ProviderIdempotent)
    def attemptsUpdate(attempts: Json) = Event.FieldUpdated(
      env.copy(id = EventId("attempts-updated"), t = Instant.ofEpochMilli(300L)),
      EntityName("trackedEffect"),
      teId.toRef,
      Map("attempts" -> attempts),
      Version(1)
    )
    val legacyEntry = Json.arr(
      Json.obj("attemptNumber" -> 5.asJson, "startedAt" -> 200.asJson, "outcome" -> Json.Null)
    )
    val malformed = rejectionOf(validateAfter(opened, List(attemptsUpdate(legacyEntry))))
    assert(malformed.contains("attempts must be effect attempts"), malformed)
    val state = opened.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))
    intercept[UntranslatableLegacyEvent](
      Projection.applyEvent(state, attemptsUpdate(legacyEntry), defs)
    ): Unit

  test("an effect attempt opens only from an open attempt of its queued active carrier"):
    val queued = List(
      requested(env.copy(id = EventId("requested"), t = Instant.ofEpochMilli(100L))),
      carrierRequested()
    )
    def attempt(executionAttemptNumber: Int) = attempted(
      env.copy(id = EventId("attempted"), t = Instant.ofEpochMilli(200L)),
      1,
      200L,
      executionAttemptNumber
    )
    val unclaimed = rejectionOf(validateAfter(queued, List(attempt(1))))
    assert(unclaimed.contains("is not an open attempt of an active carrier"), unclaimed)
    val otherAttempt = rejectionOf(validateAfter(queued :+ carrierAttempted(), List(attempt(2))))
    assert(otherAttempt.contains("is not an open attempt of an active carrier"), otherAttempt)
    assertEquals(validateAfter(queued :+ carrierAttempted(), List(attempt(1))), Right(()))
    val idle = rejectionOf(validateAfter(queued.take(1), List(attempt(1))))
    assert(idle.contains("cannot open an attempt of an effect linked as Idle"), idle)

  private val rewritesWrittenBy1151: List[Event] =
    Files
      .readString(Path.of("framework/test/resources/effect-legacy-rewrites-115.1.0.ndjson"))
      .linesIterator
      .filter(_.nonEmpty)
      .toList
      .map(line => decode[Event](line).fold(error => fail(s"$error: $line"), identity))

  test("a 115.1.0 log replays an attempt rewrite, an early refire request and a recovery park"):
    val replayed = rewritesWrittenBy1151.foldLeft(Map.empty: RawDb)((state, event) =>
      Projection.applyEvent(state, event, withJobDefs)
    )
    def effect(name: String) = decodeTe(replayed, RefTo[TrackedEffect](s"te-$name"))
    def at(millis: Long) = Instant.ofEpochMilli(millis)
    assertEquals(
      effect("field").attempts,
      List(
        EffectAttempt(
          1,
          CarrierAttempt(RefTo[TrackedJob]("job-field"), 1),
          at(200L),
          Some(AttemptOutcome.Succeeded(at(250L)))
        )
      )
    )
    assertEquals(effect("refire").status, EffectStatus.Queued)
    assertEquals(
      effect("refire").execution,
      ExecutionLink.Queued(RefTo[TrackedJob]("job-refire-2"))
    )
    assertEquals(
      effect("recovery").attempts.map(_.outcome),
      List(
        Some(
          AttemptOutcome.OutcomeUnknown(
            "process restarted after the at-most-once attempt was durably opened",
            at(300L),
            Some(CarrierAttempt(RefTo[TrackedJob]("job-recovery"), 2))
          )
        )
      )
    )

  private val reconciliationJob = RefTo[TrackedJob]("job-reconciliation")

  private def autoReconciliationStarted(
      start: AutoReconciliationStart = AutoReconciliationStart.UnknownOutcome(ParkCause.NoAnswer),
      attemptNumber: Int = 1,
      reason: String = "gateway timed out",
      carrierClose: Option[CarrierClose] = producedBy()
  ): Event.EffectAutoReconciliationStarted =
    Event.EffectAutoReconciliationStarted(
      env.copy(id = EventId(s"started-${start.trigger}"), t = Instant.ofEpochMilli(300L)),
      teId,
      attemptNumber,
      start,
      reason,
      Instant.ofEpochMilli(300L),
      carrierClose
    )

  private val reconciliationRequested: Event.JobRequested =
    carrierRequested(300L, reconciliationJob).copy(jobType = BuiltInJobTypes.EffectReconciliation)

  private def reconciled(
      finding: ReconciliationFinding,
      attemptNumber: Int = 1,
      carrierClose: Option[CarrierClose] = producedBy(1, reconciliationJob)
  ): Event.EffectReconciled =
    Event.EffectReconciled(
      env.copy(id = EventId(s"reconciled-$finding"), t = Instant.ofEpochMilli(400L)),
      teId,
      attemptNumber,
      finding,
      Instant.ofEpochMilli(400L),
      carrierClose
    )

  private val reconcilingHistory: List[Event] =
    validatedSteps(
      openedHistory(EffectDeliveryMode.AtMostOnce),
      List(
        List(autoReconciliationStarted(), reconciliationRequested),
        List(carrierAttempted(1, 350L, reconciliationJob))
      )
    )

  private def replayed(history: List[Event]): TrackedEffect =
    decodeTe(
      history.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, withJobDefs)),
      teId
    )

  test("reconciliation facts round-trip, and an absent carrier close stays absent"):
    val events: List[Event] = List(
      autoReconciliationStarted(),
      autoReconciliationStarted(carrierClose = None),
      reconciled(ReconciliationFinding.ProviderFailed("declined", Json.fromString("declined"))),
      reconciled(ReconciliationFinding.ProviderSucceeded, carrierClose = None)
    )
    events.foreach { event =>
      val json = event.asJson
      assertEquals(json.as[Event], Right(event))
      assertEquals(
        json.hcursor.downField("carrierClose").succeeded,
        Carrier.closedBy(event).isDefined,
        json.noSpaces
      )
    }
    val drafts: List[EventDraft] = List(
      EventDraft.EffectAutoReconciliationStarted(
        teId,
        1,
        AutoReconciliationStart.UnknownOutcome(ParkCause.NoAnswer),
        "gateway timed out",
        Instant.ofEpochMilli(300L),
        None
      ),
      EventDraft.EffectReconciled(
        teId,
        1,
        ReconciliationFinding.ProviderSucceeded,
        Instant.ofEpochMilli(400L),
        producedBy(1, reconciliationJob)
      )
    )
    drafts.foreach { draft =>
      val json = draft.asJson
      assertEquals(json.as[EventDraft], Right(draft))
      assert(json.hcursor.downField("kind").succeeded, json.noSpaces)
    }
    assert(!drafts.head.asJson.hcursor.downField("carrierClose").succeeded)

  test("an open at-most-once attempt with no answer enters AutoReconciling under its new job"):
    val effect = replayed(reconcilingHistory)
    effect.status match
      case EffectStatus.AutoReconciling(trigger, since) =>
        assertEquals(trigger, AutoReconciliationTrigger.UnknownOutcome(ParkCause.NoAnswer))
        assertEquals(since, Instant.ofEpochMilli(300L))
      case other => fail(s"expected AutoReconciling, got $other")
    assertEquals(effect.execution, ExecutionLink.Reconciling(reconciliationJob))
    assertEquals(effect.unknownAttempt.map(_.attemptNumber), Some(1))

  test(
    "starting automatic reconciliation rejects a blank reason, a wrong attempt or a cause no lookup can settle"
  ):
    val opened = openedHistory(EffectDeliveryMode.AtMostOnce)
    def rejected(started: Event) = rejectionOf(validateAfter(opened, List(started)))
    assert(rejected(autoReconciliationStarted(reason = " ")).contains("reason"), "blank reason")
    val wrongAttempt = rejected(autoReconciliationStarted(attemptNumber = 2))
    assert(
      wrongAttempt.contains("attempt 2 must be the one matching open attempt"),
      wrongAttempt
    )
    val keyConflict = rejected(
      autoReconciliationStarted(start =
        AutoReconciliationStart.UnknownOutcome(ParkCause.KeyConflict)
      )
    )
    assert(keyConflict.contains("KeyConflict"), keyConflict)
    val operator = rejected(
      autoReconciliationStarted(
        start = AutoReconciliationStart
          .OperatorConfirmedSuccess("checked", FrameworkPrincipal.SupervisorAdmin),
        carrierClose = None
      )
    )
    assert(operator.contains("cannot start automatic reconciliation from Attempting"), operator)

  test("a person's confirmed success on a parked attempt starts one more lookup"):
    val parked = validatedSteps(
      openedHistory(EffectDeliveryMode.AtMostOnce),
      List(
        List(
          Event.EffectNeedsManualReconciliation(
            env.copy(id = EventId("parked"), t = Instant.ofEpochMilli(300L)),
            teId,
            1,
            ManualParkReason.Unconsultable(ParkCause.NoAnswer),
            "gateway timed out",
            Instant.ofEpochMilli(300L),
            producedBy()
          )
        )
      )
    )
    val start =
      AutoReconciliationStart.OperatorConfirmedSuccess(
        "checked",
        FrameworkPrincipal.SupervisorAdmin
      )
    assertEquals(
      validateAfter(
        parked,
        List(autoReconciliationStarted(start = start, carrierClose = None), reconciliationRequested)
      ),
      Right(())
    )
    val blank = rejectionOf(
      validateAfter(
        parked,
        List(
          autoReconciliationStarted(
            start = AutoReconciliationStart
              .OperatorConfirmedSuccess(" ", FrameworkPrincipal.SupervisorAdmin),
            carrierClose = None
          )
        )
      )
    )
    assert(blank.contains("explanation"), blank)

  test("a reconciliation finding settles only its AutoReconciling attempt, as its job"):
    val sent = replayed(
      validatedSteps(
        reconcilingHistory,
        List(List(reconciled(ReconciliationFinding.ProviderSucceeded)))
      )
    )
    assert(sent.status.isSent, sent.status.toString)
    assertEquals(sent.execution, ExecutionLink.Idle)
    assert(sent.attempts.head.outcome.exists(_.isInstanceOf[AttemptOutcome.Succeeded]))
    val failed = replayed(
      validatedSteps(
        reconcilingHistory,
        List(
          List(
            reconciled(ReconciliationFinding.ProviderFailed("card declined", declinedJson))
          )
        )
      )
    )
    assert(failed.status.isFailed, failed.status.toString)
    val blankError = rejectionOf(
      validateAfter(
        reconcilingHistory,
        List(reconciled(ReconciliationFinding.ProviderFailed(" ", declinedJson)))
      )
    )
    assert(blankError.contains("provider failure must be non-empty"), blankError)
    val unverified = rejectionOf(
      validateAfter(
        reconcilingHistory,
        List(reconciled(ReconciliationFinding.OperatorConfirmedUnverified))
      )
    )
    assert(
      unverified.contains("only an operator's success is confirmed without a lookup"),
      unverified
    )
    assertEquals(
      rejectionOf(
        validateAfter(
          reconcilingHistory,
          List(reconciled(ReconciliationFinding.ProviderSucceeded, attemptNumber = 2))
        )
      ),
      "attempt 2 must be the attempt whose provider outcome is unknown"
    )
    assertEquals(
      rejectionOf(
        validateAfter(
          reconcilingHistory,
          List(reconciled(ReconciliationFinding.ProviderSucceeded, carrierClose = producedBy()))
        )
      ),
      s"${CarrierAttempt(jobId, 1)} is not an open attempt of this effect's active carrier, and " +
        "its Finding is not a late success on an attempt a recovery declared unknown"
    )
    val notReconciling = rejectionOf(
      validateAfter(
        openedHistory(EffectDeliveryMode.AtMostOnce),
        List(reconciled(ReconciliationFinding.ProviderSucceeded, carrierClose = producedBy()))
      )
    )
    assert(notReconciling.contains("cannot reconcile an effect from Attempting"), notReconciling)

  test("a person's success on a park no lookup can settle starts no lookup"):
    val keyConflict = validatedSteps(
      openedHistory(EffectDeliveryMode.ProviderIdempotent),
      List(
        List(
          Event.EffectNeedsManualReconciliation(
            env.copy(id = EventId("parked"), t = Instant.ofEpochMilli(300L)),
            teId,
            1,
            ManualParkReason.Unconsultable(ParkCause.KeyConflict),
            "key reused with other content",
            Instant.ofEpochMilli(300L),
            producedBy()
          )
        )
      )
    )
    val start =
      AutoReconciliationStart.OperatorConfirmedSuccess(
        "checked",
        FrameworkPrincipal.SupervisorAdmin
      )
    assertEquals(
      rejectionOf(
        validateAfter(
          keyConflict,
          List(autoReconciliationStarted(start = start, carrierClose = None))
        )
      ),
      "attempt 1 must be the parked attempt a lookup can find"
    )

  test("a park after automatic reconciliation names the job attempt that gave up"):
    val giver = CarrierAttempt(reconciliationJob, 1)
    val parked = replayed(
      validatedSteps(
        reconcilingHistory,
        List(
          List(
            Event.EffectNeedsManualReconciliation(
              env.copy(id = EventId("gave-up"), t = Instant.ofEpochMilli(400L)),
              teId,
              1,
              ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.PolicyEnded),
              "automatic reconciliation gave up",
              Instant.ofEpochMilli(400L),
              producedBy(1, reconciliationJob)
            )
          )
        )
      )
    )
    assertEquals(
      parked.attempts.map(_.outcome),
      List(
        Some(
          AttemptOutcome.OutcomeUnknown(
            "gateway timed out",
            Instant.ofEpochMilli(300L),
            None,
            Some(giver)
          )
        )
      )
    )

  test("a repair mark names the attempt a reconciliation settled, before a later attempt"):
    val failedAfterUnknown = Event.EffectAttemptFailed(
      env.copy(id = EventId("not-sent-2"), t = Instant.ofEpochMilli(260L)),
      teId,
      2,
      "connection refused",
      Instant.ofEpochMilli(260L),
      None,
      false,
      None,
      producedBy(2)
    )
    val reconciledFirst = validatedSteps(
      openedHistory(EffectDeliveryMode.ProviderIdempotent),
      List(
        List(unknownRetry(1, 220L)),
        List(
          carrierAttempted(2, 240L),
          attempted(
            env.copy(id = EventId("attempted-2"), t = Instant.ofEpochMilli(240L)),
            2,
            240L,
            2
          )
        ),
        List(
          failedAfterUnknown,
          autoReconciliationStarted(
            start = AutoReconciliationStart.UnknownOutcome(ParkCause.RetriesEndedAfterNoAnswer),
            carrierClose = None
          ),
          reconciliationRequested
        ),
        List(carrierAttempted(1, 350L, reconciliationJob)),
        List(reconciled(ReconciliationFinding.ProviderSucceeded))
      )
    )
    val mark = Event.EffectLocalCompletionRejected(
      env.copy(id = EventId("mark-1"), t = Instant.ofEpochMilli(410L)),
      teId,
      1,
      "onSucceeded was refused",
      Instant.ofEpochMilli(410L)
    )
    assertEquals(validateAfter(reconciledFirst, List(mark)), Right(()))

  test("a reconciliation job ends only in the write that settles or parks its effect"):
    val cancelled = Event.JobCancelled(
      env.copy(id = EventId("cancel-reconciliation"), t = Instant.ofEpochMilli(400L)),
      reconciliationJob,
      "admin",
      Instant.ofEpochMilli(400L)
    )
    val stranded = rejectionOf(validateAfter(reconcilingHistory, List(cancelled)))
    assert(stranded.contains("reconciliation"), stranded)
    val replacement = carrierRequested(400L, RefTo[TrackedJob]("job-reconciliation-2"))
      .copy(jobType = BuiltInJobTypes.EffectReconciliation)
    val replaced = rejectionOf(validateAfter(reconcilingHistory, List(cancelled, replacement)))
    assert(replaced.contains("must settle or park the effect"), replaced)
    val opened = openedHistory(EffectDeliveryMode.AtMostOnce)
    val startedAndEnded = rejectionOf(
      validateAfter(opened, List(autoReconciliationStarted(), reconciliationRequested, cancelled))
    )
    assert(startedAndEnded.contains("must settle or park the effect"), startedAndEnded)

  test("a late success supersedes the lookup it cancels; any other cancel leaves attempts open"):
    val at = Instant.ofEpochMilli(400L)
    val lateSuccess = Event.EffectAttemptSucceeded(
      env.copy(id = EventId("late"), t = at),
      teId,
      1,
      at,
      Some(CarrierClose.ProducedAfterCarrierEnd(CarrierAttempt(jobId, 1)))
    )
    def cancelled(job: RefTo[TrackedJob]) =
      Event.JobCancelled(env.copy(id = EventId(s"cancel-${job.value}"), t = at), job, "x", at)
    val settled = validatedSteps(
      openedHistory(EffectDeliveryMode.AtMostOnce),
      List(
        List(
          carrierAttempted(2, 300L),
          autoReconciliationStarted(
            AutoReconciliationStart.UnknownOutcome(ParkCause.CrashedMidAttempt),
            carrierClose = producedBy(2)
          ),
          reconciliationRequested
        ),
        List(carrierAttempted(1, 350L, reconciliationJob)),
        List(lateSuccess, cancelled(reconciliationJob))
      )
    )
    def attemptOutcomes(history: List[Event], job: RefTo[TrackedJob]) =
      Carrier
        .jobRow(
          history.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, withJobDefs)),
          job
        )
        .map(_.attempts.map(_.outcome))
    assertEquals(
      attemptOutcomes(settled, reconciliationJob),
      Some(List(Some(JobAttemptOutcome.Superseded(at))))
    )
    val ordinary = RefTo[TrackedJob]("job-ordinary")
    val ordinaryHistory = List(
      carrierRequested(100L, ordinary).copy(jobType = "Ordinary", payload = Json.obj()),
      carrierAttempted(1, 200L, ordinary),
      cancelled(ordinary)
    )
    assertEquals(attemptOutcomes(ordinaryHistory, ordinary), Some(List(None)))

  private val parkedWrittenBy116: List[Event] =
    Files
      .readString(Path.of("framework/test/resources/effect-parked-116.0.0.ndjson"))
      .linesIterator
      .filter(_.nonEmpty)
      .toList
      .map(line => decode[Event](line).fold(error => fail(s"$error: $line"), identity))

  test("a 116.0.0 log replays its parks, keeps their repair marks, and a park can reconcile"):
    val replayedLog = parkedWrittenBy116.foldLeft(Map.empty: RawDb)((state, event) =>
      Projection.applyEvent(state, event, withJobDefs)
    )
    def effect(name: String) = decodeTe(replayedLog, RefTo[TrackedEffect](s"te-$name"))
    def job(name: String) = Carrier.jobRow(replayedLog, RefTo[TrackedJob](s"job-$name-1")).get
    assertEquals(
      effect("parked").status,
      EffectStatus.NeedsManualReconciliation(
        ManualParkReason.Unconsultable(ParkCause.NoAnswer),
        "outcome unknown",
        Instant.ofEpochMilli(250L)
      )
    )
    assertEquals(effect("confirmed").status, EffectStatus.Sent(Instant.ofEpochMilli(300L)))
    List("parked", "confirmed").foreach { name =>
      assertEquals(effect(name).execution, ExecutionLink.Idle)
      assertEquals(effect(name).executionErrors, Nil)
      assert(job(name).status.isInstanceOf[JobStatus.Failed], job(name).status.toString)
    }
    List("marked-confirmed", "marked-late").foreach { name =>
      assert(effect(name).status.isSent, effect(name).status.toString)
      assertEquals(effect(name).localCompletionFailure.map(_.reason), Some("park hook rejected"))
    }
    val parkedId = RefTo[TrackedEffect]("te-parked")
    val started = Event.EffectAutoReconciliationStarted(
      env.copy(id = EventId("parked-started"), t = Instant.ofEpochMilli(400L)),
      parkedId,
      1,
      AutoReconciliationStart
        .OperatorConfirmedSuccess("checked", FrameworkPrincipal.SupervisorAdmin),
      "a person confirmed success: checked",
      Instant.ofEpochMilli(400L)
    )
    val request = carrierRequested(400L, RefTo[TrackedJob]("job-parked-2")).copy(
      jobType = BuiltInJobTypes.EffectReconciliation,
      payload = Json.obj("trackedEffectId" -> parkedId.asJson)
    )
    assertEquals(
      Writer.validateBatch(
        withJobDefs,
        TypedDb.detached(replayedLog),
        List(started, request),
        allowSystemEntities = true
      ),
      Right(())
    )
