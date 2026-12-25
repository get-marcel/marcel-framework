package marcel.test

import java.time.Instant

import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.jobs.*
import marcel.read.*
import marcel.write.*
import marcel.effects.*
import io.circe.syntax.*
import marcel.jobs.{EffectExecution, EffectExecutionJobHandler, JobCtx, JobError, JobRun, JobWorker}
import munit.FunSuite
import marcel.test.ProviderPhase.withConstantCompletion
import marcel.i18n.TestMessages

/** `EffectExecutionJobHandler` is the built-in carrier that turns a job-level terminal failure into
  * the app-facing hook. Which hook it picks — compensate, or park for reconciliation — is a pure
  * routing decision the integration suites can only observe indirectly (they count operational
  * events), so it is unit-tested here against a projected `TrackedEffect` row.
  *
  * Also covers `JobWorker.newWorkerId`, the lease-owner identity every claim is written under.
  */
class EffectExecutionCarrierSpec extends FunSuite:

  final case class Account(
      id: RefTo[Account],
      createdAt: Instant,
      updatedAt: Instant,
      label: String
  ) extends Entity[Account] derives MarcelCodec, MarcelEntity

  final case class ChargeRequested(account: RefTo[Account], amountCents: Long)
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[ChargeRequested] =
    EffectRequested.captured[ChargeRequested](EffectDeliveryMode.ProviderIdempotent)

  final class RoutingHandler extends EffectHandler[Any, Any, ChargeRequested, TestRefusal]:
    var terminalCalls: List[(ChargeRequested, TerminalFailure[TestRefusal])] = Nil
    var reconciliationCalls: List[(ChargeRequested, ReconciliationRequired)] = Nil
    var reconciliationContexts: List[EffectCtx] = Nil
    var renderedText: Option[String] = None

    def callProvider(req: ChargeRequested, ctx: EffectCtx, ports: Any)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        renderedText = Some(
          ctx.i18n.default.render(
            TestMessages
              .text("Charged {amount}", "amount" -> req.amountCents.toString)
          )
        )
        Right(Nil)

    def onTerminalFailure(
        req: ChargeRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      terminalCalls = terminalCalls :+ ((req, failure))
      List(EventDraft.EntityCreated(EntityName("compensation"), Map.empty))

    def onNeedsManualReconciliation(
        req: ChargeRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      reconciliationCalls = reconciliationCalls :+ ((req, required))
      reconciliationContexts = reconciliationContexts :+ ctx
      List(EventDraft.EntityCreated(EntityName("parked"), Map.empty))

  final case class MarcelNoticeRequested(account: RefTo[Account])
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[MarcelNoticeRequested] =
    EffectRequested.captured[MarcelNoticeRequested](EffectDeliveryMode.ProviderIdempotent)

  final class TerminalSettlingHandler
      extends EffectHandler[Any, FrameworkEffectPorts, MarcelNoticeRequested, TestRefusal]:
    var terminalFailures: List[TerminalFailure[TestRefusal]] = Nil

    def callProvider(req: MarcelNoticeRequested, ctx: EffectCtx, ports: FrameworkEffectPorts)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] = withConstantCompletion(
      Right(Nil)
    )

    def onTerminalFailure(
        req: MarcelNoticeRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      terminalFailures = terminalFailures :+ failure
      Nil

    def onNeedsManualReconciliation(
        req: MarcelNoticeRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  private val chargeMeta: EffectRequestedMeta[ChargeRequested] =
    summon[EffectRequestedMeta[ChargeRequested]]

  private val chargeRequest: ChargeRequested = ChargeRequested(RefTo[Account]("acc-1"), 4999L)

  private val trackedEffectDefs: Map[EntityName, EntityDef[?]] =
    Map(EntityName("trackedEffect") -> summon[MarcelEntity[TrackedEffect]].entityDef)

  /** A projected `TrackedEffect` row for `chargeRequest` carrying `attemptCount` recorded attempts.
    */
  private def effectState(trackedEffectId: String, attemptCount: Int): RawDb =
    effectStateOf(trackedEffectId, attemptCount, chargeMeta, chargeRequest)

  private def effectStateOf[E <: EffectRequested[TestRefusal]](
      trackedEffectId: String,
      attemptCount: Int,
      meta: EffectRequestedMeta[E],
      request: E
  ): RawDb =
    val effectRef = RefTo[TrackedEffect](trackedEffectId)
    val requested = Event.EffectRequested(
      EventEnvelope(
        EventId(s"req-$trackedEffectId"),
        t = Instant.ofEpochMilli(1L),
        txn = TxnId("txn-1")
      ),
      trackedEffectId = effectRef,
      effectType = meta.effectType,
      deliveryMode = meta.deliveryMode,
      providerIdempotencyKey = Some(trackedEffectId),
      payload = meta.encoder(request),
      context = meta.extractContext(request),
      principal = JobPrincipal.unprivilegedSystem
    )
    val attempts = (1 to attemptCount).toList.map { attemptNumber =>
      Event.EffectAttempted(
        EventEnvelope(
          EventId(s"att-$trackedEffectId-$attemptNumber"),
          t = Instant.ofEpochMilli(1L),
          txn = TxnId("txn-1")
        ),
        trackedEffectId = effectRef,
        attemptNumber = attemptNumber,
        executionJobId = RefTo[TrackedJob](s"job-$attemptNumber"),
        executionAttemptNumber = 1,
        startedAt = Instant.ofEpochMilli(10L * attemptNumber)
      )
    }
    (requested :: attempts).foldLeft(Map.empty: RawDb)((state, event) =>
      Projection.applyEvent(state, event, trackedEffectDefs)
    )

  private val carrierCtx: JobCtx =
    JobCtx(
      trackedJobId = RefTo[TrackedJob]("job-1"),
      attemptNumber = 1,
      startedAt = Instant.ofEpochMilli(100L),
      principal = JobPrincipal.unprivilegedSystem,
      idempotencyKey = "job-1"
    )

  private def carrierWith(handler: RoutingHandler): EffectExecutionJobHandler[Any] =
    new EffectExecutionJobHandler[Any](
      EffectHandlerRegistry(List(handler), FrameworkEffects.none),
      marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
    )

  private val noticeRequest: MarcelNoticeRequested = MarcelNoticeRequested(RefTo[Account]("acc-1"))

  private def noticeState(trackedEffectId: String, attemptCount: Int): RawDb =
    effectStateOf(
      trackedEffectId,
      attemptCount,
      summon[EffectRequestedMeta[MarcelNoticeRequested]],
      noticeRequest
    )

  private def terminalCarrierWith(
      handler: TerminalSettlingHandler
  ): EffectExecutionJobHandler[Any] =
    new EffectExecutionJobHandler[Any](
      EffectHandlerRegistry[Any](
        Nil,
        FrameworkEffects.of(List(handler), FrameworkEffectPorts.unconfigured)
      ),
      marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
    )

  extension (carrier: EffectExecutionJobHandler[Any])
    private def terminalHook(job: EffectExecution, ctx: JobCtx, error: JobError)(using
        db: TypedDb[Any]
    ): Either[JobError, List[EventDraft]] =
      val payload = job.asJson
      carrier
        .providerFailureClosingFromJson(payload, ctx, error, ctx.startedAt, None, db)
        .flatMap(carrier.closingHookFromJson(payload, ctx, _, db))

  private def entityNamesOf(drafts: List[EventDraft]): List[EntityName] =
    drafts.map {
      case EventDraft.EntityCreated(entity, _, _) => entity
      case other => fail(s"expected an EntityCreated draft, got $other")
    }

  test("a permanent failure routes to the app's terminal-failure compensation hook"):
    val handler = new RoutingHandler
    given TypedDb[Any] = TypedDb.detached[Any](effectState("te-1", attemptCount = 2))
    val drafts = carrierWith(handler).terminalHook(
      EffectExecution(RefTo[TrackedEffect]("te-1")),
      carrierCtx,
      JobError.Permanent("card declined")
    )
    assertEquals(drafts.map(entityNamesOf), Right(List(EntityName("compensation"))))
    assertEquals(handler.reconciliationCalls, Nil)

  test("the compensation hook receives the decoded request and its decoded known error"):
    val handler = new RoutingHandler
    given TypedDb[Any] = TypedDb.detached[Any](effectState("te-1", attemptCount = 2))
    val declined = TestRefusal.Refused("card declined")
    val _ = carrierWith(handler).terminalHook(
      EffectExecution(RefTo[TrackedEffect]("te-1")),
      carrierCtx,
      JobError.KnownFailure(EncodedKnownError(declined.asJson, declined.toString))
    )
    assertEquals(handler.terminalCalls, List((chargeRequest, TerminalFailure.Known(declined)(2))))

  test("a known error the effect's codec cannot read reaches the hook as unrunnable"):
    val handler = new RoutingHandler
    given TypedDb[Any] = TypedDb.detached[Any](effectState("te-1", attemptCount = 1))
    val _ = carrierWith(handler).terminalHook(
      EffectExecution(RefTo[TrackedEffect]("te-1")),
      carrierCtx,
      JobError.KnownFailure(EncodedKnownError(io.circe.Json.fromString("gone"), "gone"))
    )
    handler.terminalCalls match
      case List((`chargeRequest`, TerminalFailure.Unrunnable(detail))) =>
        assert(detail.contains("known error decode failed"), detail)
      case other => fail(s"expected one unrunnable terminal call, got: $other")

  test("an exhausted retryable failure compensates too, reported as retries exhausted"):
    val handler = new RoutingHandler
    given TypedDb[Any] = TypedDb.detached[Any](effectState("te-1", attemptCount = 3))
    val _ = carrierWith(handler).terminalHook(
      EffectExecution(RefTo[TrackedEffect]("te-1")),
      carrierCtx,
      JobError.Retryable("smtp timeout")
    )
    assertEquals(
      handler.terminalCalls,
      List((chargeRequest, TerminalFailure.RetriesExhausted("smtp timeout")(3)))
    )

  test("the attempt count comes from the TrackedEffect row, not from the carrier job's attempt"):
    val handler = new RoutingHandler
    given TypedDb[Any] = TypedDb.detached[Any](effectState("te-1", attemptCount = 4))
    val _ = carrierWith(handler).terminalHook(
      EffectExecution(RefTo[TrackedEffect]("te-1")),
      carrierCtx.copy(attemptNumber = 1),
      JobError.Permanent("declined")
    )
    assertEquals(handler.terminalCalls.map(_._2.attempts), List(4))

  test("a hook sees the attempt its own run opened after a recovery opened a newer one"):
    val effectRef = RefTo[TrackedEffect]("te-1")
    val jobRef = RefTo[TrackedJob]("job-1")
    def envelope(id: String): EventEnvelope =
      EventEnvelope(EventId(id), t = Instant.ofEpochMilli(1L), txn = TxnId("txn-1"))
    def opened(attemptNumber: Int, startedAtMillis: Long): Event =
      Event.EffectAttempted(
        envelope(s"att-$attemptNumber"),
        trackedEffectId = effectRef,
        attemptNumber = attemptNumber,
        executionJobId = jobRef,
        executionAttemptNumber = attemptNumber,
        startedAt = Instant.ofEpochMilli(startedAtMillis)
      )
    val recoveredFirstAttempt = Event.EffectAttemptFailed(
      envelope("recovered-1"),
      trackedEffectId = effectRef,
      attemptNumber = 1,
      error = "process restarted",
      finishedAt = Instant.ofEpochMilli(300L),
      retryAt = Some(Instant.ofEpochMilli(300L)),
      outcomeUnknown = true
    )
    val state = List(opened(1, 100L), recoveredFirstAttempt, opened(2, 300L)).foldLeft(
      effectState("te-1", attemptCount = 0)
    )((current, event) => Projection.applyEvent(current, event, trackedEffectDefs))
    given TypedDb[Any] = TypedDb.detached[Any](state)
    def hookAttempt(carrierAttempt: Int, carrierStartedAtMillis: Long): List[(Int, Instant)] =
      val handler = new RoutingHandler
      val _ = carrierWith(handler).terminalHook(
        EffectExecution(effectRef),
        carrierCtx.copy(
          attemptNumber = carrierAttempt,
          startedAt = Instant.ofEpochMilli(carrierStartedAtMillis)
        ),
        JobError.ProviderOutcomeUnknown("no answer")
      )
      handler.reconciliationContexts.map(ctx => (ctx.attemptNumber, ctx.startedAt))
    assertEquals(hookAttempt(1, 100L), List((1, Instant.ofEpochMilli(100L))))
    assertEquals(hookAttempt(2, 300L), List((2, Instant.ofEpochMilli(300L))))

  test("an unknown provider outcome parks for reconciliation instead of compensating"):
    val handler = new RoutingHandler
    given TypedDb[Any] = TypedDb.detached[Any](effectState("te-1", attemptCount = 1))
    val drafts = carrierWith(handler).terminalHook(
      EffectExecution(RefTo[TrackedEffect]("te-1")),
      carrierCtx,
      JobError.ProviderOutcomeUnknown("connection dropped mid-charge")
    )
    assertEquals(drafts.map(entityNamesOf), Right(List(EntityName("parked"))))
    assertEquals(handler.terminalCalls, Nil)
    assertEquals(
      handler.reconciliationCalls.map(call => (call._2.parkReason, call._2.reason)),
      List(
        ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer) ->
          "connection dropped mid-charge"
      )
    )

  test("an explicit reconciliation park routes to the reconciliation hook"):
    val handler = new RoutingHandler
    given TypedDb[Any] = TypedDb.detached[Any](effectState("te-1", attemptCount = 1))
    val _ = carrierWith(handler).terminalHook(
      EffectExecution(RefTo[TrackedEffect]("te-1")),
      carrierCtx,
      JobError.NeedsReconciliation(ParkCause.KeyConflict, "operator must confirm")
    )
    assertEquals(
      handler.reconciliationCalls.map(call => (call._2.parkReason, call._2.reason)),
      List(ManualParkReason.Unconsultable(ParkCause.KeyConflict) -> "operator must confirm")
    )

  test("an at-most-once crash-recovery park also routes to reconciliation"):
    val handler = new RoutingHandler
    given TypedDb[Any] = TypedDb.detached[Any](effectState("te-1", attemptCount = 1))
    val _ = carrierWith(handler).terminalHook(
      EffectExecution(RefTo[TrackedEffect]("te-1")),
      carrierCtx,
      JobError.RecoveryNeedsReconciliation("worker died mid-call")
    )
    assertEquals(
      handler.reconciliationCalls.map(call => (call._2.parkReason, call._2.reason)),
      List(ManualParkReason.Unconsultable(ParkCause.CrashedMidAttempt) -> "worker died mid-call")
    )

  test("the reconciliation summary carries the row's delivery mode and attempt count"):
    val handler = new RoutingHandler
    given TypedDb[Any] = TypedDb.detached[Any](effectState("te-1", attemptCount = 2))
    val _ = carrierWith(handler).terminalHook(
      EffectExecution(RefTo[TrackedEffect]("te-1")),
      carrierCtx,
      JobError.NeedsReconciliation(ParkCause.NoAnswer, "unknown")
    )
    assertEquals(
      handler.reconciliationCalls,
      List(
        (
          chargeRequest,
          ReconciliationRequired(
            ManualParkReason.Unconsultable(ParkCause.NoAnswer),
            "unknown",
            2,
            EffectDeliveryMode.ProviderIdempotent
          )
        )
      )
    )

  private val noticeEffectId = RefTo[TrackedEffect]("te-1")

  private def failureDrafts(
      carrier: EffectExecutionJobHandler[Any],
      effect: RefTo[TrackedEffect],
      error: JobError
  )(using db: TypedDb[Any]): List[EventDraft] =
    carrier
      .providerFailureClosingFromJson(
        EffectExecution(effect).asJson,
        carrierCtx,
        error,
        Instant.ofEpochMilli(200L),
        None,
        db
      )
      .fold(problem => fail(problem.message), _.drafts(producedHere))

  private val producedHere =
    CarrierClose.ProducedBy(CarrierAttempt(carrierCtx.trackedJobId, carrierCtx.attemptNumber))

  test("an unknown outcome the handler settles terminally closes the attempt as unknown"):
    given TypedDb[Any] = TypedDb.detached[Any](noticeState("te-1", attemptCount = 1))
    val drafts = failureDrafts(
      terminalCarrierWith(new TerminalSettlingHandler),
      noticeEffectId,
      JobError.ProviderOutcomeUnknown("connection reset")
    )
    assertEquals(
      drafts,
      List(
        EventDraft.EffectAttemptFailed(
          trackedEffectId = noticeEffectId,
          attemptNumber = 1,
          error = "connection reset",
          finishedAt = Instant.ofEpochMilli(200L),
          retryAt = None,
          outcomeUnknown = true,
          carrierClose = Some(producedHere)
        )
      )
    )

  test("a handler that awaits reconciliation parks an unknown outcome as before"):
    given TypedDb[Any] = TypedDb.detached[Any](effectState("te-1", attemptCount = 1))
    val drafts = failureDrafts(
      carrierWith(new RoutingHandler),
      RefTo[TrackedEffect]("te-1"),
      JobError.ProviderOutcomeUnknown("connection reset")
    )
    assertEquals(
      drafts,
      List(
        EventDraft.EffectNeedsManualReconciliation(
          trackedEffectId = RefTo[TrackedEffect]("te-1"),
          attemptNumber = 1,
          parkReason = ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer),
          reason = "connection reset",
          detectedAt = Instant.ofEpochMilli(200L),
          carrierClose = Some(producedHere)
        )
      )
    )

  private def uninvokedDrafts(
      carrier: EffectExecutionJobHandler[Any],
      effect: RefTo[TrackedEffect],
      failure: PreInvocationFailure,
      state: RawDb
  ): List[EventDraft] =
    carrier.uninvokedSettlement(
      EffectExecution(effect),
      carrierCtx,
      failure,
      Instant.ofEpochMilli(200L)
    )(using TypedDb.detached[Any](state)) match
      case UninvokedSettlement.Outcome(outcome) =>
        outcome.drafts(CarrierClose.ProducedBy(outcome.producer))
      case other => fail(s"expected an effect outcome, got $other")

  test("a refused recovery claim settles an open attempt as its carrier would"):
    val refused = PreInvocationFailure.ActorRejected("ASYNC_ACTOR_INACTIVE")
    assertEquals(
      uninvokedDrafts(
        terminalCarrierWith(new TerminalSettlingHandler),
        noticeEffectId,
        refused,
        noticeState("te-1", attemptCount = 1)
      ),
      List(
        EventDraft.EffectAttemptFailed(
          trackedEffectId = noticeEffectId,
          attemptNumber = 1,
          error = "ASYNC_ACTOR_INACTIVE; a prior provider attempt remains open",
          finishedAt = Instant.ofEpochMilli(200L),
          retryAt = None,
          outcomeUnknown = true,
          carrierClose = Some(CarrierClose.ProducedBy(CarrierAttempt(carrierCtx.trackedJobId, 1)))
        )
      )
    )

  test("an open attempt parks for the cause that stopped its next carrier attempt"):
    List[(PreInvocationFailure, ParkCause)](
      PreInvocationFailure.ActorRejected("ASYNC_ACTOR_INACTIVE") ->
        ParkCause.RetriesEndedAfterNoAnswer,
      PreInvocationFailure.Unrunnable(JobError.Permanent("payload decode failed")) ->
        ParkCause.CannotRunHandler
    ).foreach: (failure, cause) =>
      val parked = uninvokedDrafts(
        carrierWith(new RoutingHandler),
        RefTo[TrackedEffect]("te-1"),
        failure,
        effectState("te-1", attemptCount = 1)
      )
      assertEquals(
        parked.collect { case park: EventDraft.EffectNeedsManualReconciliation => park.parkReason },
        List(ManualParkReason.Unconsultable(cause)),
        failure.toString
      )

  test("a terminally settled effect's hook reports why it failed and skips an unknown outcome"):
    List[(JobError, List[TerminalFailure[TestRefusal]])](
      JobError.Permanent("unreadable") -> List(TerminalFailure.Unrunnable("unreadable")(3)),
      JobError.Retryable("connection refused") ->
        List(TerminalFailure.RetriesExhausted("connection refused")(3)),
      JobError.ProviderOutcomeUnknown("reset") -> Nil,
      JobError.NeedsReconciliation(ParkCause.KeyConflict, "key conflict") -> Nil
    ).foreach: (error, expectedFailures) =>
      val handler = new TerminalSettlingHandler
      given TypedDb[Any] = TypedDb.detached[Any](noticeState("te-1", attemptCount = 3))
      val hookDrafts = terminalCarrierWith(handler).terminalHook(
        EffectExecution(noticeEffectId),
        carrierCtx,
        error
      )
      assertEquals(handler.terminalFailures, expectedFailures, error.toString)
      if expectedFailures.isEmpty then assertEquals(hookDrafts, Right(Nil), error.toString)

  private val noticeStateAfterUnknownAttempt: RawDb =
    Projection.applyEvent(
      noticeState("te-1", attemptCount = 2),
      Event.EffectAttemptFailed(
        EventEnvelope(EventId("unknown-te-1"), t = Instant.ofEpochMilli(15L), txn = TxnId("txn-1")),
        trackedEffectId = noticeEffectId,
        attemptNumber = 1,
        error = "timeout",
        finishedAt = Instant.ofEpochMilli(15L),
        retryAt = Some(Instant.ofEpochMilli(15L)),
        outcomeUnknown = true
      ),
      trackedEffectDefs
    )

  test("after an unknown attempt an unkeyed definite failure parks with its own cause"):
    val chargeStateAfterUnknownAttempt = Projection.applyEvent(
      effectState("te-1", attemptCount = 2),
      Event.EffectAttemptFailed(
        EventEnvelope(EventId("unknown-te-1"), t = Instant.ofEpochMilli(15L), txn = TxnId("txn-1")),
        trackedEffectId = RefTo[TrackedEffect]("te-1"),
        attemptNumber = 1,
        error = "timeout",
        finishedAt = Instant.ofEpochMilli(15L),
        retryAt = Some(Instant.ofEpochMilli(15L)),
        outcomeUnknown = true
      ),
      trackedEffectDefs
    )
    given TypedDb[Any] = TypedDb.detached[Any](chargeStateAfterUnknownAttempt)
    val declined = TestRefusal.Refused("declined")
    val known = JobError.KnownFailure(EncodedKnownError(declined.asJson, declined.toString))
    List[(JobError, ParkCause)](
      JobError.Permanent("unreadable") -> ParkCause.CannotRunHandler,
      known -> ParkCause.RetriesEndedAfterNoAnswer
    ).foreach: (error, cause) =>
      val handler = new RoutingHandler
      val carrier = carrierWith(handler)
      val drafts = failureDrafts(carrier, RefTo[TrackedEffect]("te-1"), error)
      val _ = carrier.terminalHook(
        EffectExecution(RefTo[TrackedEffect]("te-1")),
        carrierCtx,
        error
      )
      assertEquals(
        drafts.collect {
          case failed: EventDraft.EffectAttemptFailed => failed.knownError
          case parked: EventDraft.EffectNeedsManualReconciliation => parked.parkReason
        },
        List(
          error.knownError.map(_.json),
          ManualParkReason.Unconsultable(cause)
        ),
        error.toString
      )
      assertEquals(
        handler.reconciliationCalls.map(_._2.parkReason),
        List(ManualParkReason.Unconsultable(cause)),
        error.toString
      )
      assertEquals(handler.terminalCalls, Nil)

  test("after an unknown attempt a terminally settled effect compensates only a keyed answer"):
    val declined = TestRefusal.Refused("declined")
    val known = JobError.KnownFailure(EncodedKnownError(declined.asJson, declined.toString))
    given TypedDb[Any] = TypedDb.detached[Any](noticeStateAfterUnknownAttempt)
    List[(JobError, List[TerminalFailure[TestRefusal]])](
      JobError.KeyedProviderAnswer(known) -> List(TerminalFailure.Known(declined)(2)),
      JobError.KeyedProviderAnswer(JobError.Permanent("unreadable")) ->
        List(TerminalFailure.Unrunnable("unreadable")(2)),
      known -> Nil,
      JobError.Permanent("unreadable") -> Nil
    ).foreach: (error, expectedFailures) =>
      val handler = new TerminalSettlingHandler
      val hookDrafts = terminalCarrierWith(handler).terminalHook(
        EffectExecution(noticeEffectId),
        carrierCtx,
        error
      )
      assertEquals(handler.terminalFailures, expectedFailures, error.toString)
      if expectedFailures.isEmpty then assertEquals(hookDrafts, Right(Nil), error.toString)
    assertEquals(
      failureDrafts(terminalCarrierWith(new TerminalSettlingHandler), noticeEffectId, known),
      List(
        EventDraft.EffectAttemptFailed(
          trackedEffectId = noticeEffectId,
          attemptNumber = 2,
          error = "Refused(declined)",
          finishedAt = Instant.ofEpochMilli(200L),
          retryAt = None,
          outcomeUnknown = false,
          knownError = Some(declined.asJson),
          carrierClose = Some(producedHere)
        )
      )
    )

  test("a missing TrackedEffect row yields no drafts instead of throwing"):
    val handler = new RoutingHandler
    given TypedDb[Any] = TypedDb.detached[Any](Map.empty)
    assertEquals(
      carrierWith(handler).terminalHook(
        EffectExecution(RefTo[TrackedEffect]("te-gone")),
        carrierCtx,
        JobError.Permanent("declined")
      ),
      Right(Nil)
    )
    assertEquals(handler.terminalCalls, Nil)

  test("an effect type with no registered handler reports its hook cannot run"):
    val carrier = new EffectExecutionJobHandler[Any](
      EffectHandlerRegistry(Nil, FrameworkEffects.none),
      marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
    )
    given TypedDb[Any] = TypedDb.detached[Any](effectState("te-1", attemptCount = 1))
    assertEquals(
      carrier
        .terminalHook(
          EffectExecution(RefTo[TrackedEffect]("te-1")),
          carrierCtx,
          JobError.Permanent("declined")
        )
        .left
        .map(_.message),
      Left(s"unknown effect handler: ${summon[EffectRequestedMeta[ChargeRequested]].effectType}")
    )

  test("the carrier hands its catalogs to the handler, so an effect writes in the app's language"):
    val handler = new RoutingHandler
    val carrier = new EffectExecutionJobHandler[Any](
      EffectHandlerRegistry(List(handler), FrameworkEffects.none),
      new marcel.i18n.I18nCatalogs(
        marcel.i18n.Locales.frameworkDefault,
        Map(
          marcel.i18n.Locale.PtBr -> marcel.i18n.Catalog(
            marcel.i18n.Locale.PtBr,
            Map("Charged {amount}" -> marcel.i18n.CatalogEntry.Text("Cobrado {amount}")),
            Map.empty
          )
        ),
        marcel.i18n.CopyCatalog.empty
      )
    )
    val carrierJob = TrackedJob(
      id = carrierCtx.trackedJobId,
      createdAt = Instant.ofEpochMilli(1L),
      updatedAt = Instant.ofEpochMilli(1L),
      jobType = EffectExecution.jobType,
      payload = EffectExecution(RefTo[TrackedEffect]("te-1")).asJson,
      context = Nil,
      runAt = Instant.ofEpochMilli(1L),
      groupKey = "",
      priority = 0,
      status = JobStatus.Queued,
      attempts = Nil,
      principalKind = JobPrincipalKind.System,
      principalActorId = None,
      principalSystemScope = AsyncWriteScope.none
    )
    given IdempotentWriteEffect = TestOnlyEffectCapabilities.idempotentWrite
    carrier.handleTrackedFromJson(
      carrierJob,
      carrierCtx,
      (),
      TypedDb.detached(effectState("te-1", attemptCount = 1))
    ) match
      case JobRun.ProviderPhase(Right(_)) => ()
      case other => fail(s"expected the handler to run, got: $other")
    assertEquals(handler.renderedText, Some("Cobrado 4999"))

  test("the carrier schedules no retries of its own"):
    assertEquals(
      new EffectExecutionJobHandler[Any](
        EffectHandlerRegistry(Nil, FrameworkEffects.none),
        marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
      ).retryPolicy.maxAttempts,
      RetryPolicy.none.maxAttempts
    )

  // JobWorker.newWorkerId — the lease-owner identity written into every claim

  test("a worker id is app id, pid and a uuid, colon-separated"):
    JobWorker.newWorkerId(Some("app-42")).split(":").toList match
      case appSegment :: pidSegment :: uuidSegment :: Nil =>
        assertEquals(appSegment, "app-42")
        assertEquals(pidSegment.toLongOption, Some(ProcessHandle.current().pid()))
        assertEquals(java.util.UUID.fromString(uuidSegment).toString, uuidSegment)
      case other => fail(s"expected three colon-separated segments, got $other")

  test("a missing app id falls back to the 'local' segment"):
    assertEquals(JobWorker.newWorkerId(None).split(":").head, "local")

  test("a blank app id is treated as missing"):
    assertEquals(JobWorker.newWorkerId(Some("")).split(":").head, "local")

  test("two worker ids minted in the same process are distinct, so two leases never collide"):
    assertNotEquals(
      JobWorker.newWorkerId(Some("app-42")),
      JobWorker.newWorkerId(Some("app-42"))
    )
