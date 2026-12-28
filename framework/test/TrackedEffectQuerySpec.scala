package marcel.test

import java.time.Instant

import io.circe.Json
import io.circe.syntax.*
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.jobs.*
import marcel.read.*
import marcel.write.*
import munit.FunSuite

/** Verifies `db.trackedEffects[E]` returns the right rows in the right order, filters by
  * `forEntity`, narrows by terminal/in-flight state, and decodes payload to the typed `E`.
  *
  * Mirrors the projection spec by building state via `Projection.applyEvent` rather than
  * synthesizing TrackedEffect rows directly — confirms the round-trip from event-stream to query is
  * wired end-to-end.
  */
class TrackedEffectQuerySpec extends FunSuite:

  // Dummy "user" entity to anchor `RefTo[User]` typing (avoid collision with framework's User).
  case class Account(
      id: RefTo[Account],
      createdAt: Instant,
      updatedAt: Instant,
      label: String
  ) extends Entity[Account] derives MarcelCodec, MarcelEntity

  case class WelcomeMailRequested(account: RefTo[Account], lang: String)
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[WelcomeMailRequested] =
    EffectRequested.captured[WelcomeMailRequested](EffectDeliveryMode.ProviderIdempotent)

  case class CrmSyncRequested(account: RefTo[Account]) extends EffectRequested[TestRefusal]
      derives MarcelCodec
  given EffectRequestedMeta[CrmSyncRequested] =
    EffectRequested.captured[CrmSyncRequested](EffectDeliveryMode.ProviderIdempotent)

  private val defs: Map[EntityName, EntityDef[?]] =
    Map(EntityName("trackedEffect") -> summon[MarcelEntity[TrackedEffect]].entityDef)

  private def env(t: Long, id: String): EventEnvelope =
    EventEnvelope(EventId(id), t = Instant.ofEpochMilli(t), txn = TxnId("txn-1"), causation = None)

  private def enqueue[E <: EffectRequested[TestRefusal]](
      teId: String,
      ts: Long,
      e: E
  )(using meta: EffectRequestedMeta[E]): Event =
    Event.EffectRequested(
      env(ts, s"req-$teId"),
      trackedEffectId = RefTo[TrackedEffect](teId),
      effectType = meta.effectType,
      deliveryMode = meta.deliveryMode,
      providerIdempotencyKey =
        Option.when(meta.deliveryMode == EffectDeliveryMode.ProviderIdempotent)(teId),
      payload = meta.encoder(e),
      context = meta.extractContext(e),
      principal = JobPrincipal.anonymous
    )

  private def project(events: List[Event]): RawDb =
    events.foldLeft(Map.empty: RawDb)((s, e) => Projection.applyEvent(s, e, defs))

  // Filter by effectType

  test("db.trackedEffects[E] returns only rows matching E's effectType"):
    val alice = RefTo[Account]("acc-alice")
    val bob = RefTo[Account]("acc-bob")
    val state = project(
      List(
        enqueue("te-1", 100L, WelcomeMailRequested(alice, "pt-BR")),
        enqueue("te-2", 200L, CrmSyncRequested(alice)),
        enqueue("te-3", 300L, WelcomeMailRequested(bob, "en-US"))
      )
    )

    val mails = state.trackedEffects[WelcomeMailRequested].all
    assertEquals(mails.size, 2)
    assertEquals(mails.map(_.value.account), List(alice, bob))

    val syncs = state.trackedEffects[CrmSyncRequested].all
    assertEquals(syncs.size, 1)
    assertEquals(syncs.head.value.account, alice)

  test("pending keeps to the effect type and the row asked for"):
    val alice = RefTo[Account]("acc-alice")
    val bob = RefTo[Account]("acc-bob")
    val state = project(
      List(
        enqueue("te-1", 100L, WelcomeMailRequested(alice, "pt-BR")),
        enqueue("te-2", 200L, CrmSyncRequested(alice)),
        enqueue("te-3", 300L, WelcomeMailRequested(bob, "en-US"))
      )
    )
    val mails = state.trackedEffects[WelcomeMailRequested]
    assertEquals(mails.pending.map(_.id.value), List("te-1", "te-3"))
    assertEquals(mails.forEntity(bob).pending.map(_.id.value), List("te-3"))

  test("effects are searched by being pending first, and by their type last"):
    import TrackedEffectKey.*
    val keys = List(
      Pending,
      About("mail", Ref("a")),
      Flawed,
      OfType("mail", EffectDeliveryMode.AtMostOnce)
    )
    assertEquals(
      keys.tails.map(rest => TrackedEffectKey.narrowest(rest.reverse.toSet)).toList,
      keys.map(Some(_)) :+ None
    )

  // forEntity narrows by context ref

  test("forEntity narrows to TrackedEffects whose context contains the ref"):
    val alice = RefTo[Account]("acc-alice")
    val bob = RefTo[Account]("acc-bob")
    val state = project(
      List(
        enqueue("te-1", 100L, WelcomeMailRequested(alice, "pt-BR")),
        enqueue("te-2", 200L, WelcomeMailRequested(bob, "en-US")),
        enqueue("te-3", 300L, WelcomeMailRequested(alice, "es-ES"))
      )
    )

    val aliceMails = state.trackedEffects[WelcomeMailRequested].forEntity(alice).all
    assertEquals(aliceMails.size, 2)
    assertEquals(aliceMails.map(_.value.lang), List("pt-BR", "es-ES"))

    val bobMails = state.trackedEffects[WelcomeMailRequested].forEntity(bob).all
    assertEquals(bobMails.size, 1)
    assertEquals(bobMails.head.value.lang, "en-US")

  // latest picks the most recent by updatedAt

  test("latest returns the most-recently-updated matching row, decoded"):
    val alice = RefTo[Account]("acc-alice")
    val state = project(
      List(
        enqueue("te-1", 100L, WelcomeMailRequested(alice, "pt-BR")),
        enqueue("te-2", 200L, WelcomeMailRequested(alice, "en-US"))
      )
    )

    val latest = state.trackedEffects[WelcomeMailRequested].forEntity(alice).latest
    assertEquals(latest.map(_.value.lang), Some("en-US"))
    assertEquals(latest.map(_.status), Some(EffectStatus.Queued))

  test("latest returns None when no rows match"):
    val alice = RefTo[Account]("acc-alice")
    val state = project(List(enqueue("te-1", 100L, CrmSyncRequested(alice))))
    val latest = state.trackedEffects[WelcomeMailRequested].forEntity(alice).latest
    assertEquals(latest, None)

  // Status narrowing

  test("succeeded / failed / pending partition correctly"):
    val alice = RefTo[Account]("acc-alice")
    val req1 = enqueue("te-1", 100L, WelcomeMailRequested(alice, "pt-BR"))
    val a1 =
      Event.EffectAttempted(
        env(110L, "ev-a1"),
        RefTo[TrackedEffect]("te-1"),
        1,
        RefTo[TrackedJob]("job-1"),
        1,
        Instant.ofEpochMilli(110L)
      )
    val ok1 = Event.EffectAttemptSucceeded(
      env(120L, "ev-ok1"),
      RefTo[TrackedEffect]("te-1"),
      1,
      finishedAt = Instant.ofEpochMilli(120L)
    )
    val localFailure1 = Event.EffectLocalCompletionRejected(
      env(121L, "ev-local-failure-1"),
      RefTo[TrackedEffect]("te-1"),
      1,
      "APP_EVENT_UNHANDLED: no handler",
      rejectedAt = Instant.ofEpochMilli(121L)
    )

    val req2 = enqueue("te-2", 200L, WelcomeMailRequested(alice, "en-US"))
    val a2 =
      Event.EffectAttempted(
        env(210L, "ev-a2"),
        RefTo[TrackedEffect]("te-2"),
        1,
        RefTo[TrackedJob]("job-2"),
        1,
        Instant.ofEpochMilli(210L)
      )
    val fail2 = Event.EffectAttemptFailed(
      env(220L, "ev-fail2"),
      RefTo[TrackedEffect]("te-2"),
      1,
      "smtp down",
      finishedAt = Instant.ofEpochMilli(220L),
      retryAt = None,
      outcomeUnknown = false
    )

    val req3 = enqueue("te-3", 300L, WelcomeMailRequested(alice, "es-ES"))
    // te-3 stays in Queued state — no attempted events for it.

    val state = project(List(req1, a1, ok1, localFailure1, req2, a2, fail2, req3))

    val q = state.trackedEffects[WelcomeMailRequested].forEntity(alice)

    val ok = q.succeeded
    assertEquals(ok.size, 1)
    assertEquals(ok.head.value.lang, "pt-BR")
    assertEquals(
      ok.head.localCompletionFailure,
      Some(
        EffectLocalCompletionFailure("APP_EVENT_UNHANDLED: no handler", Instant.ofEpochMilli(121L))
      )
    )
    assertEquals(q.localCompletionFailures.map(_.value.lang), List("pt-BR"))

    val failed = q.failed
    assertEquals(failed.size, 1)
    assertEquals(failed.head.value.lang, "en-US")

    val pending = q.pending
    assertEquals(pending.size, 1)
    assertEquals(pending.head.value.lang, "es-ES")

  test("needsManualReconciliation returns only the parked rows"):
    val alice = RefTo[Account]("acc-alice")
    def attempted(effectId: String, startedAtMillis: Long): Event =
      Event.EffectAttempted(
        env(startedAtMillis, s"attempt-$effectId"),
        RefTo[TrackedEffect](effectId),
        1,
        RefTo[TrackedJob](s"job-$effectId"),
        1,
        Instant.ofEpochMilli(startedAtMillis)
      )
    val parked = Event.EffectNeedsManualReconciliation(
      env(120L, "park-te-1"),
      RefTo[TrackedEffect]("te-1"),
      attemptNumber = 1,
      parkReason = ManualParkReason.Unconsultable(ParkCause.NoAnswer),
      reason = "provider outcome unknown",
      detectedAt = Instant.ofEpochMilli(120L)
    )
    val state = project(
      List(
        enqueue("te-1", 100L, WelcomeMailRequested(alice, "pt-BR")),
        attempted("te-1", 110L),
        parked,
        enqueue("te-2", 200L, WelcomeMailRequested(alice, "en-US")),
        attempted("te-2", 210L),
        attemptFailed("te-2", 220L, None),
        enqueue("te-3", 300L, WelcomeMailRequested(alice, "es-ES"))
      )
    )

    assertEquals(
      state.trackedEffects[WelcomeMailRequested].needsManualReconciliation.map(_.id),
      List(RefTo[TrackedEffect]("te-1"))
    )

  private def attemptFailed(teId: String, ts: Long, knownError: Option[Json]): Event =
    Event.EffectAttemptFailed(
      env(ts, s"fail-$teId"),
      RefTo[TrackedEffect](teId),
      1,
      "refused",
      finishedAt = Instant.ofEpochMilli(ts),
      retryAt = None,
      outcomeUnknown = false,
      knownError = knownError
    )

  test("a failed row reads its known error typed; a failure without one reads None"):
    val alice = RefTo[Account]("acc-alice")
    val declined = TestRefusal.Refused("card declined")
    val state = project(
      List(
        enqueue("te-1", 100L, WelcomeMailRequested(alice, "pt-BR")),
        attemptFailed("te-1", 110L, Some(declined.asJson)),
        enqueue("te-2", 200L, WelcomeMailRequested(alice, "en-US")),
        attemptFailed("te-2", 210L, None),
        enqueue("te-3", 300L, WelcomeMailRequested(alice, "es-ES")),
        Event.EffectDispatchFailed(
          env(310L, "dispatch-te-3"),
          RefTo[TrackedEffect]("te-3"),
          "refused",
          Instant.ofEpochMilli(310L),
          knownError = Some(declined.asJson)
        )
      )
    )
    val failed = state.trackedEffects[WelcomeMailRequested].failed
    assertEquals(
      failed.map(record => record.value.lang -> record.knownError),
      List("pt-BR" -> Some(declined), "en-US" -> None, "es-ES" -> Some(declined))
    )

  test("a failed row whose known error no longer decodes stays visible without it"):
    val alice = RefTo[Account]("acc-alice")
    val retired = Json.obj("Retired" -> Json.obj())
    val state = project(
      List(
        enqueue("te-1", 100L, WelcomeMailRequested(alice, "pt-BR")),
        attemptFailed("te-1", 110L, Some(retired))
      )
    )
    val query = state.trackedEffects[WelcomeMailRequested]
    def view(record: TrackedEffectRecord[WelcomeMailRequested]) =
      (record.value.lang, record.status, record.knownError)
    val expected: (String, EffectStatus, Option[TestRefusal]) =
      ("pt-BR", EffectStatus.Failed("refused", Instant.ofEpochMilli(110L), Some(retired)), None)
    assertEquals(query.all.map(view), List(expected))
    assertEquals(query.failed.map(view), List(expected))
    assertEquals(query.latest.map(view), Some(expected))

  test("a row whose payload no longer decodes is left out"):
    val alice = RefTo[Account]("acc-alice")
    val unreadable = enqueue("te-1", 100L, WelcomeMailRequested(alice, "pt-BR")) match
      case requested: Event.EffectRequested => requested.copy(payload = Json.obj())
      case other => fail(s"expected an effect request, got $other")
    val state = project(
      List(
        unreadable,
        attemptFailed("te-1", 110L, None),
        enqueue("te-2", 200L, WelcomeMailRequested(alice, "en-US")),
        attemptFailed("te-2", 210L, None)
      )
    )
    val query = state.trackedEffects[WelcomeMailRequested]
    assertEquals(query.all.map(_.value.lang), List("en-US"))
    assertEquals(query.failed.map(_.value.lang), List("en-US"))

  // Ordering: all returns oldest-first by createdAt

  test("all returns rows oldest-first by createdAt"):
    val alice = RefTo[Account]("acc-alice")
    val state = project(
      List(
        // Insert out of order to verify the query sorts.
        enqueue("te-2", 200L, WelcomeMailRequested(alice, "second")),
        enqueue("te-1", 100L, WelcomeMailRequested(alice, "first")),
        enqueue("te-3", 300L, WelcomeMailRequested(alice, "third"))
      )
    )
    val rows = state.trackedEffects[WelcomeMailRequested].all
    assertEquals(rows.map(_.value.lang), List("first", "second", "third"))

  // TypedDb extension — same behavior

  test("db.trackedEffects[E] also works on TypedDb (no .rawDb hop)"):
    val alice = RefTo[Account]("acc-alice")
    val state = project(List(enqueue("te-1", 100L, WelcomeMailRequested(alice, "pt-BR"))))
    val typed = TypedDb.detached[Any](state)
    val latest = typed.trackedEffects[WelcomeMailRequested].forEntity(alice).latest
    assertEquals(latest.map(_.value.lang), Some("pt-BR"))

  private val jobDefs: Map[EntityName, EntityDef[?]] =
    Map(EntityName("trackedJob") -> summon[MarcelEntity[TrackedJob]].entityDef)

  private def stateWithJob(jobId: String): RawDb =
    Projection.applyEvent(
      Map.empty,
      Event.JobRequested(
        env(100L, s"req-$jobId"),
        trackedJobId = RefTo[TrackedJob](jobId),
        jobType = "EffectExecution",
        payload = Json.obj("trackedEffectId" -> Json.fromString("te-1")),
        context = Nil,
        runAt = Instant.ofEpochMilli(1000L),
        groupKey = "",
        priority = 0,
        principal = JobPrincipal.unprivilegedSystem
      ),
      jobDefs
    )

  private def soleEffect(state: RawDb): TrackedEffect =
    state.find(summon[MarcelEntity[TrackedEffect]].entityDef, Ref("te-1")) match
      case Some(effect) => effect
      case None => fail("expected the projected trackedEffect row to decode")

  test("carrierJob is empty while no carrier is linked"):
    val effect = soleEffect(
      project(List(enqueue("te-1", 100L, WelcomeMailRequested(RefTo[Account]("acc-1"), "pt-BR"))))
    )
    assertEquals(effect.execution, ExecutionLink.Idle)
    given TypedDb[Any] = TypedDb.detached[Any](stateWithJob("job-1"))
    assertEquals(effect.carrierJob, None)

  test("carrierJob resolves the linked carrier"):
    val effect = soleEffect(
      project(List(enqueue("te-1", 100L, WelcomeMailRequested(RefTo[Account]("acc-1"), "pt-BR"))))
    ).copy(execution = ExecutionLink.Queued(RefTo[TrackedJob]("job-1")))
    given TypedDb[Any] = TypedDb.detached[Any](stateWithJob("job-1"))
    assertEquals(effect.carrierJob.map(_.id.value), Some("job-1"))

  test("a dangling carrier id reads as no carrier rather than throwing"):
    val effect = soleEffect(
      project(List(enqueue("te-1", 100L, WelcomeMailRequested(RefTo[Account]("acc-1"), "pt-BR"))))
    ).copy(execution = ExecutionLink.Queued(RefTo[TrackedJob]("job-gone")))
    given TypedDb[Any] = TypedDb.detached[Any](stateWithJob("job-1"))
    assertEquals(effect.carrierJob, None)

  test("carrierJob is empty against a db holding no trackedJob rows at all"):
    val effect = soleEffect(
      project(List(enqueue("te-1", 100L, WelcomeMailRequested(RefTo[Account]("acc-1"), "pt-BR"))))
    ).copy(execution = ExecutionLink.Queued(RefTo[TrackedJob]("job-1")))
    given TypedDb[Any] = TypedDb.detached[Any](Map.empty)
    assertEquals(effect.carrierJob, None)
