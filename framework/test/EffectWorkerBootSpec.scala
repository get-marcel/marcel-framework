package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.Encoder
import io.circe.syntax.*
import marcel.async.*
import marcel.boot.*
import marcel.codec.*
import marcel.codec.Codecs.given
import marcel.core.*
import marcel.entity.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.effects.*
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.util.concurrent.ConcurrentLinkedQueue
import scala.concurrent.duration.*
import marcel.test.ProviderPhase.withConstantCompletion

/** Runtime verification: when an app declares `RuntimeOptions.effectHandlers`, the runtime
  * registers the built-in `EffectExecution` job handler and effect emissions get dispatched
  * end-to-end by the single `JobWorker` via the reactive log-subscription path. Latency is
  * sub-millisecond in steady state (the job worker reacts to the commit event, not a 100ms polling
  * tick); the 250ms sleep below is generous slack for the consumer fiber wake-up + handler
  * execution + the outcome writes back through the writer lock.
  */
class EffectWorkerBootSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 15.seconds

  case class TestAccount(
      id: RefTo[TestAccount],
      createdAt: Instant,
      updatedAt: Instant,
      label: String
  ) extends Entity[TestAccount] derives MarcelCodec, MarcelEntity

  case class TestPingRequested(account: RefTo[TestAccount], note: String)
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[TestPingRequested] =
    EffectRequested.captured[TestPingRequested](EffectDeliveryMode.ProviderIdempotent)

  case class MaterializedPingRequested(account: RefTo[TestAccount])
      extends EffectRequested[TestRefusal] derives MarcelCodec
  case class PreparedPing(label: String) derives MarcelCodec
  given EffectRequestedMeta[MaterializedPingRequested] =
    EffectRequested.materialized[MaterializedPingRequested, PreparedPing](
      EffectDeliveryMode.ProviderIdempotent,
      preparedVersion = 2
    )

  class MaterializedPingHandler
      extends MaterializedEffectHandler[
        Any,
        Unit,
        MaterializedPingRequested,
        TestRefusal,
        PreparedPing,
        Unit
      ]:
    def prepare(req: MaterializedPingRequested)(using db: TypedDb[Any]) =
      Preparation.Ready(PreparedPing("current"))
    def execute(prepared: PreparedPing, ctx: EffectCtx, ports: Unit)(using
        cap: NonIdempotentWriteEffect
    ) = Right(())
    def onSucceeded(
        req: MaterializedPingRequested,
        ctx: EffectCtx,
        prepared: PreparedPing,
        result: Unit
    )(using db: TypedDb[Any]) = Nil
    def onSkipped(req: MaterializedPingRequested, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ) = Nil
    def onTerminalFailure(
        req: MaterializedPingRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ) = Nil
    def onNeedsManualReconciliation(
        req: MaterializedPingRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]) = Nil

  /** Handler that records every call into a concurrent queue. Used to assert the worker dispatched
    * the event end-to-end through the boot path.
    */
  class RecordingHandler extends EffectHandler[Any, Unit, TestPingRequested, TestRefusal]:
    val seen: ConcurrentLinkedQueue[TestPingRequested] = new ConcurrentLinkedQueue()
    def callProvider(req: TestPingRequested, ctx: EffectCtx, ports: Unit)(using
        cap: marcel.effects.NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        seen.add(req)
        Right(Nil)
    def onTerminalFailure(
        req: TestPingRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: TestPingRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  private def freshOpts(
      handler: EffectHandler[?, Unit, ?, ?]
  ): IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("effect-execution-boot-spec-", ".db")).map { p =>
      effectOpts(p, List(handler)).copy(startJobWorker = true)
    }

  private def effectOpts(
      path: java.nio.file.Path,
      effectHandlers: List[EffectHandler[?, Unit, ?, ?]]
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      dbPath = path,
      entities = List(MarcelEntity.of[TestAccount]),
      ports = (),
      handlers = Nil,
      effectHandlers = effectHandlers,
      startJobWorker = false
    )

  private def seedEffect(
      path: java.nio.file.Path,
      mode: EffectDeliveryMode,
      providerKey: Option[String],
      terminal: Boolean = false
  ): IO[Unit] =
    val effectId = RefTo[TrackedEffect]("effect-contract-1")
    val jobId = RefTo[TrackedJob]("effect-contract-job-1")
    val requested = Event.EffectRequested(
      EventEnvelope(
        EventId("effect-contract-requested"),
        Instant.ofEpochMilli(1000L),
        TxnId("effect-contract"),
        None
      ),
      effectId,
      summon[EffectRequestedMeta[TestPingRequested]].effectType,
      mode,
      providerKey,
      TestPingRequested(RefTo[TestAccount]("account-1"), "ping").asJson,
      List(Ref("account-1")),
      JobPrincipal.anonymous,
      PersistedAsyncDataMode.CapturedAtRequest,
      None
    )
    val terminalEvents =
      if terminal then
        List(
          Event.EffectAttempted(
            EventEnvelope(
              EventId("effect-contract-attempted"),
              Instant.ofEpochMilli(1001L),
              TxnId("effect-contract"),
              None
            ),
            effectId,
            1,
            jobId,
            1,
            Instant.ofEpochMilli(1001L)
          ),
          Event.EffectAttemptSucceeded(
            EventEnvelope(
              EventId("effect-contract-succeeded"),
              Instant.ofEpochMilli(1002L),
              TxnId("effect-contract"),
              None
            ),
            effectId,
            1,
            Instant.ofEpochMilli(1002L)
          )
        )
      else Nil
    EventStore.open(path).use(_.append(requested :: terminalEvents).void)

  private def seedMaterializedDrift(path: java.nio.file.Path, terminal: Boolean): IO[Unit] =
    val effectId = RefTo[TrackedEffect]("materialized-contract-1")
    val jobId = RefTo[TrackedJob]("materialized-contract-job-1")
    val requested = Event.EffectRequested(
      EventEnvelope(
        EventId("materialized-contract-requested"),
        Instant.ofEpochMilli(1000L),
        TxnId("materialized")
      ),
      effectId,
      summon[EffectRequestedMeta[MaterializedPingRequested]].effectType,
      EffectDeliveryMode.ProviderIdempotent,
      Some(effectId.value),
      MaterializedPingRequested(RefTo[TestAccount]("account-1")).asJson,
      List(Ref("account-1")),
      JobPrincipal.anonymous,
      PersistedAsyncDataMode.MaterializeOnceAtExecution(1, "prepared-v1:old"),
      None
    )
    val terminalEvents =
      if terminal then
        List(
          Event.EffectAttempted(
            EventEnvelope(
              EventId("materialized-attempted"),
              Instant.ofEpochMilli(1001L),
              TxnId("materialized")
            ),
            effectId,
            1,
            jobId,
            1,
            Instant.ofEpochMilli(1001L)
          ),
          Event.EffectAttemptSucceeded(
            EventEnvelope(
              EventId("materialized-succeeded"),
              Instant.ofEpochMilli(1002L),
              TxnId("materialized")
            ),
            effectId,
            1,
            Instant.ofEpochMilli(1002L)
          )
        )
      else Nil
    EventStore.open(path).use(_.append(requested :: terminalEvents).void)

  /** Poll runtime state until the sole tracked effect reaches terminal Sent — replaces fixed sleeps
    * (which flake under CI load). 250 * 20ms = 5s budget; normal completion is far under that, and
    * the retry test polls right through its 100ms retry delay.
    */
  private def awaitTrackedEffectSent(
      runtime: Runtime[IO, ?, ?, ?],
      remaining: Int = 250
  ): IO[RawDb] =
    def sole(state: RawDb): Option[TrackedEffect] =
      state
        .getOrElse(EntityName("trackedEffect"), Map.empty)
        .values
        .toList
        .flatMap(inst => TrackedEffectCodec.decodeFromMap(inst).toOption)
        .headOption
    runtime.state.flatMap { state =>
      sole(state) match
        case Some(te) if te.status.isInstanceOf[EffectStatus.Sent] => IO.pure(state)
        case other if remaining <= 0 =>
          IO.raiseError(
            new RuntimeException(s"trackedEffect did not reach Sent: ${other.map(_.status)}")
          )
        case _ => IO.sleep(20.millis) *> awaitTrackedEffectSent(runtime, remaining - 1)
    }

  test("emitting EffectRequested via runtime.append spins through the boot-spawned worker"):
    val handler = new RecordingHandler
    for
      opts <- freshOpts(handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          // Emit one effect request — the implicit conversion lets us pass the case class to
          // the EventDraft API directly.
          _ <- runtime.append(
            EffectRequested.toDraft(TestPingRequested(RefTo[TestAccount]("acc-1"), "hi"))
          )
          // Reactive job worker reacts to the commit; poll until the tracked effect is terminal
          // (replaces a fixed 250ms sleep that flaked under CI load).
          state <- awaitTrackedEffectSent(runtime)
        yield
          assertEquals(handler.seen.size, 1, "handler should have been called exactly once")
          val te = state
            .getOrElse(EntityName("trackedEffect"), Map.empty)
            .values
            .toList
            .flatMap(inst => TrackedEffectCodec.decodeFromMap(inst).toOption)
            .head
          te.status match
            case _: EffectStatus.Sent => ()
            case s => fail(s"expected terminal Sent, got $s")
      }
    yield ()

  /** A handler that fails Retryable on attempt 1 and succeeds on attempt 2+. Drives the reactive
    * worker's retry-timer path: the first failure schedules a sleep fiber via `scheduleRetry`, the
    * fiber fires at `retryAt`, the consumer re-dispatches.
    */
  class FlakeyHandler extends EffectHandler[Any, Unit, TestPingRequested, TestRefusal]:
    val attempts: java.util.concurrent.atomic.AtomicInteger =
      new java.util.concurrent.atomic.AtomicInteger(0)
    // Tight retry window: 100ms fixed delay so the test doesn't drag.
    override val retryPolicy: RetryPolicy =
      RetryPolicy.fixed(maxAttempts = 3, delayMs = 100L)
    def callProvider(req: TestPingRequested, ctx: EffectCtx, ports: Unit)(using
        cap: marcel.effects.NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        val n = attempts.incrementAndGet()
        if n == 1 then Left(PortFailure.NotSent("flaky"))
        else Right(Nil)
    def onTerminalFailure(
        req: TestPingRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: TestPingRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  test("reactive retry: first attempt Retryable → timer fiber re-dispatches at retryAt"):
    val handler = new FlakeyHandler
    for
      opts <- freshOpts(handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- runtime.append(
            EffectRequested.toDraft(TestPingRequested(RefTo[TestAccount]("acc-9"), "x"))
          )
          // attempt 1 fails Retryable → 100ms retry → attempt 2 succeeds. Poll until terminal Sent
          // (replaces a fixed 500ms sleep that flaked under CI load); polling spans the retry delay.
          state <- awaitTrackedEffectSent(runtime)
        yield
          assertEquals(handler.attempts.get(), 2, "handler should have been called twice")
          val te = state
            .getOrElse(EntityName("trackedEffect"), Map.empty)
            .values
            .toList
            .flatMap(inst => TrackedEffectCodec.decodeFromMap(inst).toOption)
            .head
          te.status match
            case _: EffectStatus.Sent => ()
            case s => fail(s"expected terminal Sent after retry, got $s")
          assertEquals(te.attempts.size, 2)
      }
    yield ()

  test("boot rejects unsafe contracts while allowing handler removal after terminal work"):
    val handler = new RecordingHandler
    for
      missingPath <- IO(JFiles.createTempFile("effect-contract-missing-", ".db"))
      _ <- seedEffect(missingPath, EffectDeliveryMode.AtMostOnce, None)
      missing <- Runtime.create(effectOpts(missingPath, Nil)).use_.attempt
      settledPath <- IO(JFiles.createTempFile("effect-contract-settled-", ".db"))
      _ <- seedEffect(settledPath, EffectDeliveryMode.AtMostOnce, None, terminal = true)
      settled <- Runtime.create(effectOpts(settledPath, Nil)).use_.attempt
      malformedPath <- IO(JFiles.createTempFile("effect-contract-key-", ".db"))
      _ <- seedEffect(malformedPath, EffectDeliveryMode.ProviderIdempotent, None)
      malformed <- Runtime.create(effectOpts(malformedPath, List(handler))).use_.attempt
      changedPath <- IO(JFiles.createTempFile("effect-contract-mode-", ".db"))
      _ <- seedEffect(changedPath, EffectDeliveryMode.AtMostOnce, None, terminal = true)
      changed <- Runtime.create(effectOpts(changedPath, List(handler))).use_.attempt
    yield
      assert(
        missing.left.toOption.exists(_.getMessage.contains("requires missing effect handler")),
        s"expected missing-handler rejection, got $missing"
      )
      assertEquals(settled, Right(()), "a handler may be removed after all its work is terminal")
      assert(
        malformed.left.toOption.exists(_.getMessage.contains("requires providerIdempotencyKey")),
        s"expected malformed-key rejection, got $malformed"
      )
      assert(
        changed.left.toOption.exists(_.getMessage.contains("differs from current metadata")),
        s"terminal history must still pin its delivery contract, got $changed"
      )

  test("boot rejects prepared-codec drift only while materialized work is active"):
    val handler = new MaterializedPingHandler
    for
      activePath <- IO(JFiles.createTempFile("materialized-contract-active-", ".db"))
      _ <- seedMaterializedDrift(activePath, terminal = false)
      active <- Runtime.create(effectOpts(activePath, List(handler))).use_.attempt
      terminalPath <- IO(JFiles.createTempFile("materialized-contract-terminal-", ".db"))
      _ <- seedMaterializedDrift(terminalPath, terminal = true)
      terminal <- Runtime.create(effectOpts(terminalPath, List(handler))).use_.attempt
    yield
      assert(
        active.left.toOption.exists(_.getMessage.contains("differs from handler metadata")),
        s"expected active prepared-contract drift rejection, got $active"
      )
      assertEquals(terminal, Right(()))

  case class TestOnceRequested(account: RefTo[TestAccount]) extends EffectRequested[TestRefusal]
      derives MarcelCodec
  given EffectRequestedMeta[TestOnceRequested] =
    EffectRequested.captured[TestOnceRequested](EffectDeliveryMode.AtMostOnce)

  case class NewTestAccount(label: String) derives MarcelCodec

  class OnceHandler extends EffectHandler[Any, Unit, TestOnceRequested, TestRefusal]:
    val calls: java.util.concurrent.atomic.AtomicInteger =
      new java.util.concurrent.atomic.AtomicInteger(0)
    def callProvider(req: TestOnceRequested, ctx: EffectCtx, ports: Unit)(using
        cap: marcel.effects.NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        calls.incrementAndGet()
        Right(Nil)
    def onTerminalFailure(
        req: TestOnceRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using db: TypedDb[Any]): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: TestOnceRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] = Nil

  private val lostEffect = RefTo[TrackedEffect]("effect-lost")
  private val lostCarrier = RefTo[TrackedJob]("job-lost")
  private val legacyReplacement = RefTo[TrackedJob]("job-replacement-requested-before-116")

  private def seedLostCarrier(
      path: java.nio.file.Path,
      effectType: String,
      mode: EffectDeliveryMode,
      payload: io.circe.Json,
      principal: JobPrincipal = JobPrincipal.anonymous,
      hasCarrierRows: Boolean = true
  ): IO[Unit] =
    def envelope(id: String, at: Long) =
      EventEnvelope(EventId(id), Instant.ofEpochMilli(at), TxnId(s"txn-$id"), None)
    def requestJob(id: String, job: RefTo[TrackedJob], at: Long) =
      Event.JobRequested(
        envelope(id, at),
        job,
        BuiltInJobTypes.EffectExecution,
        EffectExecution(lostEffect).asJson,
        List(Ref("account-1")),
        runAt = Instant.ofEpochMilli(at),
        groupKey = "",
        priority = 0,
        principal = principal,
        dataMode = PersistedAsyncDataMode.BuiltInJob
      )
    val requested = Event.EffectRequested(
      envelope("lost-requested", 1000L),
      lostEffect,
      effectType,
      mode,
      Option.when(mode == EffectDeliveryMode.ProviderIdempotent)(lostEffect.value),
      payload,
      List(Ref("account-1")),
      principal,
      PersistedAsyncDataMode.CapturedAtRequest,
      None
    )
    val attempted = Event.EffectAttempted(
      envelope("lost-attempted", 1001L),
      lostEffect,
      1,
      lostCarrier,
      1,
      Instant.ofEpochMilli(1001L)
    )
    val carrierRows = List(
      requestJob("lost-job-requested", lostCarrier, 1000L),
      Event.JobAttempted(
        envelope("lost-job-attempted", 1001L),
        lostCarrier,
        1,
        Some("worker-gone"),
        Instant.ofEpochMilli(1001L),
        Some(Instant.ofEpochMilli(2001L))
      ),
      attempted,
      Event.JobCancelled(
        envelope("lost-job-cancelled", 1002L),
        lostCarrier,
        "operator cancelled",
        Instant.ofEpochMilli(1002L)
      ),
      requestJob("lost-replacement-requested", legacyReplacement, 1003L)
    )
    val events = if hasCarrierRows then requested :: carrierRows else List(requested, attempted)
    EventStore.open(path).use(_.append(events).void)

  private def lostEffectRow(state: RawDb): TrackedEffect =
    TrackedEffectCodec
      .decodeFromMap(state(EntityName("trackedEffect"))(lostEffect.toRef))
      .fold(error => fail(error.toString), identity)

  private def awaitStatus(
      runtime: Runtime[IO, ?, ?, ?],
      isReached: EffectStatus => Boolean,
      remaining: Int = 250
  ): IO[RawDb] =
    runtime.state.flatMap { state =>
      val status = lostEffectRow(state).status
      if isReached(status) then IO(rowsInMemory(state))
      else if remaining <= 0 then IO.raiseError(new RuntimeException(s"stuck at $status"))
      else IO.sleep(20.millis) *> awaitStatus(runtime, isReached, remaining - 1)
    }

  private def jobStatuses(state: RawDb): Map[RefTo[TrackedJob], JobStatus] =
    state.trackedJobs.all.map(job => job.id -> job.status).toMap

  test("boot retries a provider-idempotent attempt whose carrier was lost, and boots again"):
    val handler = new RecordingHandler
    for
      path <- IO(JFiles.createTempFile("lost-carrier-idempotent-", ".db"))
      _ <- seedLostCarrier(
        path,
        summon[EffectRequestedMeta[TestPingRequested]].effectType,
        EffectDeliveryMode.ProviderIdempotent,
        TestPingRequested(RefTo[TestAccount]("account-1"), "ping").asJson
      )
      settled <- Runtime
        .create(effectOpts(path, List(handler)).copy(startJobWorker = true))
        .use(awaitStatus(_, _.isSent))
      rebooted <- Runtime.create(effectOpts(path, List(handler))).use(_.state.map(rowsInMemory))
    yield
      val effect = lostEffectRow(settled)
      assertEquals(handler.seen.size, 1)
      assertEquals(effect.execution, ExecutionLink.Idle)
      assert(
        effect.attempts.head.outcome.exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown]),
        effect.attempts.toString
      )
      assertEquals(effect.attempts.head.carrierAttempt, CarrierAttempt(lostCarrier, 1))
      val replacement = effect.attempts.last.carrierAttempt.carrier
      assert(!Set(lostCarrier, legacyReplacement).contains(replacement), replacement.value)
      val statuses = jobStatuses(settled)
      assert(statuses(legacyReplacement).isInstanceOf[JobStatus.Cancelled], statuses.toString)
      assert(statuses(replacement).isSucceeded, statuses.toString)
      assertEquals(lostEffectRow(rebooted), effect)
      assertEquals(jobStatuses(rebooted), statuses)

  private def awaitParked(runtime: Runtime[IO, ?, ?, ?]): IO[RawDb] =
    awaitStatus(runtime, _.isInstanceOf[EffectStatus.NeedsManualReconciliation])

  private def recoveredBy(effect: TrackedEffect): Option[CarrierAttempt] =
    effect.attempts.head.outcome.collect { case unknown: AttemptOutcome.OutcomeUnknown =>
      unknown.recoveredBy
    }.flatten

  test("the carrier requested before 116.0.0 recovers a lost at-most-once attempt, once"):
    val handler = new OnceHandler
    for
      path <- IO(JFiles.createTempFile("lost-carrier-once-", ".db"))
      _ <- seedLostCarrier(
        path,
        summon[EffectRequestedMeta[TestOnceRequested]].effectType,
        EffectDeliveryMode.AtMostOnce,
        TestOnceRequested(RefTo[TestAccount]("account-1")).asJson
      )
      parked <- Runtime
        .create(effectOpts(path, List(handler)).copy(startJobWorker = true))
        .use(awaitParked)
      rebooted <- Runtime
        .create(effectOpts(path, List(handler)).copy(startJobWorker = true))
        .use(runtime => IO.sleep(200.millis) *> runtime.state.map(rowsInMemory))
    yield
      val effect = lostEffectRow(parked)
      assertEquals(handler.calls.get(), 0)
      effect.status match
        case EffectStatus.NeedsManualReconciliation(reason, _, _) =>
          assertEquals(reason, ManualParkReason.Unconsultable(ParkCause.CrashedMidAttempt))
        case other => fail(s"expected a park, got $other")
      assertEquals(effect.execution, ExecutionLink.Idle)
      assertEquals(recoveredBy(effect), Some(CarrierAttempt(legacyReplacement, 1)))
      val statuses = jobStatuses(parked)
      assertEquals(statuses.keySet, Set(lostCarrier, legacyReplacement))
      assert(statuses(legacyReplacement).isTerminal, statuses.toString)
      assertEquals(lostEffectRow(rebooted), effect)
      assertEquals(jobStatuses(rebooted), statuses)

  test("boot requests a recovering carrier for a lost attempt whose carrier row is missing"):
    val handler = new OnceHandler
    for
      path <- IO(JFiles.createTempFile("lost-carrier-missing-row-", ".db"))
      _ <- seedLostCarrier(
        path,
        summon[EffectRequestedMeta[TestOnceRequested]].effectType,
        EffectDeliveryMode.AtMostOnce,
        TestOnceRequested(RefTo[TestAccount]("account-1")).asJson,
        hasCarrierRows = false
      )
      requested <- Runtime.create(effectOpts(path, List(handler))).use(_.state.map(rowsInMemory))
      parked <- Runtime
        .create(effectOpts(path, List(handler)).copy(startJobWorker = true))
        .use(awaitParked)
    yield
      val recoverer = lostEffectRow(requested).execution match
        case ExecutionLink.Recovering(lost, carrier) =>
          assertEquals(lost, CarrierAttempt(lostCarrier, 1))
          carrier
        case other => fail(s"expected a recovering carrier, got $other")
      assertEquals(jobStatuses(requested).keySet, Set(recoverer))
      assertEquals(handler.calls.get(), 0)
      assertEquals(recoveredBy(lostEffectRow(parked)), Some(CarrierAttempt(recoverer, 1)))
      assertEquals(jobStatuses(parked).keySet, Set(recoverer))

  test("a lost at-most-once attempt of a removed actor parks without its hook"):
    val handler = new ReconcilingOnceHandler(isHookRejected = false)
    for
      path <- IO(JFiles.createTempFile("lost-carrier-removed-actor-", ".db"))
      _ <- seedLostCarrier(
        path,
        summon[EffectRequestedMeta[TestOnceRequested]].effectType,
        EffectDeliveryMode.AtMostOnce,
        TestOnceRequested(RefTo[TestAccount]("account-1")).asJson,
        principal = JobPrincipal.Actor(Some(RefTo[User]("actor-removed")))
      )
      parked <- Runtime
        .create(effectOpts(path, List(handler)).copy(startJobWorker = true))
        .use(awaitParked)
      events <- EventStore.open(path).use(_.readAll)
    yield
      lostEffectRow(parked).status match
        case EffectStatus.NeedsManualReconciliation(reason, _, _) =>
          assertEquals(reason, ManualParkReason.Unconsultable(ParkCause.CrashedMidAttempt))
        case other => fail(s"expected a park, got $other")
      assert(lostEffectRow(parked).localCompletionFailure.isDefined)
      assertEquals(handler.reconciliations.get(), 0)
      assertEquals(reconciledAccounts(parked), Nil)
      assertEquals(events.collect { case produced: Event.AppEventProduced => produced }, Nil)

  private val reconciledLabel = "reconciled after a lost carrier"

  private final class ReconcilingOnceHandler(isHookRejected: Boolean) extends OnceHandler:
    val reconciliations = new java.util.concurrent.atomic.AtomicInteger(0)
    override def onNeedsManualReconciliation(
        req: TestOnceRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] =
      reconciliations.incrementAndGet()
      if isHookRejected then List(EventDraft.EntityCreated(EntityName("ghost"), Map.empty))
      else List(EventDraft.createEntity[TestAccount](NewTestAccount(reconciledLabel)).draft)

  private def reconciledAccounts(state: RawDb): List[String] =
    state
      .getOrElse(MarcelEntity.of[TestAccount].name, Map.empty)
      .values
      .flatMap(_.get("label").flatMap(_.asString))
      .toList

  private def seedLostOnce(prefix: String): IO[java.nio.file.Path] =
    for
      path <- IO(JFiles.createTempFile(prefix, ".db"))
      _ <- seedLostCarrier(
        path,
        summon[EffectRequestedMeta[TestOnceRequested]].effectType,
        EffectDeliveryMode.AtMostOnce,
        TestOnceRequested(RefTo[TestAccount]("account-1")).asJson
      )
    yield path

  test("a runtime without its job worker runs no reconciliation hook at construction"):
    val handler = new ReconcilingOnceHandler(isHookRejected = false)
    for
      path <- seedLostOnce("lost-carrier-no-worker-")
      state <- Runtime.create(effectOpts(path, List(handler))).use(_.state.map(rowsInMemory))
    yield
      assertEquals(handler.reconciliations.get(), 0)
      assertEquals(
        lostEffectRow(state).execution,
        ExecutionLink.Recovering(CarrierAttempt(lostCarrier, 1), legacyReplacement)
      )

  test("the recovering carrier parks a lost at-most-once attempt with its hook, once"):
    val handler = new ReconcilingOnceHandler(isHookRejected = false)
    for
      path <- seedLostOnce("lost-carrier-hook-")
      parked <- Runtime
        .create(effectOpts(path, List(handler)).copy(startJobWorker = true))
        .use(awaitParked)
      rebooted <- Runtime
        .create(effectOpts(path, List(handler)).copy(startJobWorker = true))
        .use(runtime => IO.sleep(200.millis) *> runtime.state.map(rowsInMemory))
      events <- EventStore.open(path).use(_.readAll)
    yield
      val effect = lostEffectRow(parked)
      assertEquals(effect.localCompletionFailure, None)
      assertEquals(handler.reconciliations.get(), 1)
      assertEquals(handler.calls.get(), 0)
      assertEquals(reconciledAccounts(parked), List(reconciledLabel))
      assertEquals(reconciledAccounts(rebooted), List(reconciledLabel))
      val parks = events.collect { case park: Event.EffectNeedsManualReconciliation => park }
      assertEquals(
        parks.map(_.carrierClose),
        List(Some(CarrierClose.ProducedBy(CarrierAttempt(legacyReplacement, 1))))
      )
      assertEquals(lostEffectRow(rebooted), effect)

  test("the recovering carrier parks a lost attempt whose hook is rejected with a repair mark"):
    val handler = new ReconcilingOnceHandler(isHookRejected = true)
    for
      path <- seedLostOnce("lost-carrier-rejected-hook-")
      parked <- Runtime
        .create(effectOpts(path, List(handler)).copy(startJobWorker = true))
        .use(awaitParked)
      rebooted <- Runtime
        .create(effectOpts(path, List(handler)).copy(startJobWorker = true))
        .use(runtime => IO.sleep(200.millis) *> runtime.state.map(rowsInMemory))
      events <- EventStore.open(path).use(_.readAll)
    yield
      val effect = lostEffectRow(parked)
      assert(
        effect.localCompletionFailure.exists(_.reason.contains("ghost")),
        effect.localCompletionFailure.toString
      )
      assertEquals(handler.reconciliations.get(), 1)
      assertEquals(reconciledAccounts(parked), Nil)
      assertEquals(
        events.collect { case mark: Event.EffectLocalCompletionRejected => mark }.size,
        1
      )
      assertEquals(lostEffectRow(rebooted), effect)

  test("a 115.1.0 log boots twice and runs the carrier its refire requested once"):
    val ping = new RecordingHandler
    val once = new OnceHandler
    val refired = RefTo[TrackedEffect]("te-refire")
    def refiredEffect(state: RawDb): TrackedEffect =
      TrackedEffectCodec
        .decodeFromMap(state(EntityName("trackedEffect"))(refired.toRef))
        .fold(error => fail(error.toString), identity)
    def awaitRefiredSent(runtime: Runtime[IO, ?, ?, ?], remaining: Int = 250): IO[RawDb] =
      runtime.state.flatMap { state =>
        if refiredEffect(state).status.isSent then IO(rowsInMemory(state))
        else if remaining <= 0 then IO.raiseError(new RuntimeException("refire never sent"))
        else IO.sleep(20.millis) *> awaitRefiredSent(runtime, remaining - 1)
      }
    def refireCarriers(state: RawDb): Map[RefTo[TrackedJob], JobStatus] =
      state.trackedJobs.all
        .filter(job =>
          job.jobType == BuiltInJobTypes.EffectExecution &&
            job.payload.hcursor.get[String]("trackedEffectId").contains(refired.value)
        )
        .map(job => job.id -> job.status)
        .toMap
    for
      path <- IO(JFiles.createTempFile("legacy-rewrites-115-1-", ".db"))
      events <- IO(
        JFiles
          .readString(
            java.nio.file.Path.of("framework/test/resources/effect-legacy-rewrites-115.1.0.ndjson")
          )
          .linesIterator
          .filter(_.nonEmpty)
          .toList
          .map(line =>
            io.circe.parser.decode[Event](line).fold(error => fail(s"$error: $line"), identity)
          )
      )
      _ <- EventStore.open(path).use(_.append(events).void)
      sent <- Runtime
        .create(effectOpts(path, List(ping, once)).copy(startJobWorker = true))
        .use(awaitRefiredSent(_))
      rebooted <- Runtime
        .create(effectOpts(path, List(ping, once)).copy(startJobWorker = true))
        .use(runtime => IO.sleep(200.millis) *> runtime.state.map(rowsInMemory))
    yield
      assertEquals(once.calls.get(), 1)
      val carriers = refireCarriers(sent)
      assertEquals(carriers.keySet.map(_.value), Set("job-refire-1", "job-refire-2"))
      assert(carriers(RefTo[TrackedJob]("job-refire-2")).isSucceeded, carriers.toString)
      assertEquals(refireCarriers(rebooted), carriers)
      assertEquals(refiredEffect(rebooted), refiredEffect(sent))
