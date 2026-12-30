package marcel.test

import java.time.Instant
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicLong

import cats.effect.{Deferred, IO}
import io.circe.syntax.*
import marcel.async.*
import marcel.auth.*
import marcel.boot.*
import marcel.codec.*
import marcel.codec.Codecs.given
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.test.AppAccessFixtures.seedMember
import marcel.values.*
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import scala.concurrent.duration.*

class EffectReconciliationSpec extends CatsEffectSuite:

  case class Wallet(
      id: RefTo[Wallet],
      createdAt: Instant,
      updatedAt: Instant,
      label: String
  ) extends Entity[Wallet] derives MarcelCodec, MarcelEntity

  case class ChargeRequested(wallet: RefTo[Wallet], note: String)
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[ChargeRequested] =
    EffectRequested.captured[ChargeRequested](EffectDeliveryMode.AtMostOnce)

  case class KeyedChargeRequested(wallet: RefTo[Wallet], note: String)
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[KeyedChargeRequested] =
    EffectRequested.captured[KeyedChargeRequested](EffectDeliveryMode.ProviderIdempotent)

  type Lookup = Either[PortFailure[TestRefusal], Option[ReconciledOutcome[TestRefusal, String]]]

  trait PaymentGateway:
    def charge_!(reference: String)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], String]
    def find_!(reference: String)(using ReadEffect): Lookup

  case class Gateway(payments: PaymentGateway)

  final class FakeProvider(
      charges: List[Either[PortFailure[TestRefusal], String]],
      lookups: List[Lookup]
  ) extends PaymentGateway derives Effect:
    private val pendingCharges = new ConcurrentLinkedQueue(java.util.List.of(charges*))
    private val pendingLookups = new ConcurrentLinkedQueue(java.util.List.of(lookups*))
    val chargeReferences = new ConcurrentLinkedQueue[String]()
    val lookupReferences = new ConcurrentLinkedQueue[String]()

    def charge_!(reference: String)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], String] =
      chargeReferences.add(reference): Unit
      Option(pendingCharges.poll()).getOrElse(Right(s"charge-$reference"))

    def find_!(reference: String)(using ReadEffect): Lookup =
      lookupReferences.add(reference): Unit
      Option(pendingLookups.poll()).getOrElse(Right(None))

    final def lookupCount: Int = lookupReferences.size
    final def charged: List[String] = chargeReferences.toArray(Array.empty[String]).toList
    final def lookedUp: List[String] = lookupReferences.toArray(Array.empty[String]).toList

  enum RecursiveIn derives CanEqual:
    case Declaration, Lookup, TerminalFailure, WriteScope

  final class ChargeHandler(
      isAutomatic: Boolean,
      policy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L),
      doesLookupReadWallet: Boolean = false,
      isDeclarationBroken: Boolean = false,
      recursiveIn: Option[RecursiveIn] = None
  ) extends CapturedEffectHandler[Any, Gateway, ChargeRequested, TestRefusal, String]:
    val parkReasons = new ConcurrentLinkedQueue[ManualParkReason]()
    val terminalFailures = new ConcurrentLinkedQueue[TerminalFailure[TestRefusal]]()

    private def recurseIf(at: RecursiveIn): Unit =
      if recursiveIn.contains(at) then EndlessRecursion.depth(0): Unit

    override def systemWriteScope: AsyncWriteScope =
      recurseIf(RecursiveIn.WriteScope)
      AsyncWriteScope.none

    override def retryPolicy: RetryPolicy = RetryPolicy.none

    override def reconciliation
        : Reconciliation[Any, Gateway, ChargeRequested, TestRefusal, String] =
      recurseIf(RecursiveIn.Declaration)
      if isDeclarationBroken then throw new IllegalStateException("no policy configured")
      else if isAutomatic then
        Reconciliation.automatic(policy) { (req, ctx, gateway) =>
          recurseIf(RecursiveIn.Lookup)
          if doesLookupReadWallet then summon[TypedDb[Any]].view[Wallet].find(req.wallet): Unit
          gateway.payments.find_!(ctx.callReference)
        }
      else Reconciliation.Manual

    def execute(req: ChargeRequested, ctx: EffectCtx, gateway: Gateway)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], String] = gateway.payments.charge_!(ctx.callReference)

    def onSucceeded(req: ChargeRequested, ctx: EffectCtx, chargeId: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = stamp(req.wallet, s"paid:$chargeId")

    def onSkipped(req: ChargeRequested, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

    def onTerminalFailure(
        req: ChargeRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      recurseIf(RecursiveIn.TerminalFailure)
      terminalFailures.add(failure): Unit
      stamp(req.wallet, s"failed:${TestRefusal.describe(failure)}")

    def onNeedsManualReconciliation(
        req: ChargeRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] =
      parkReasons.add(required.parkReason): Unit
      stamp(req.wallet, "review")

  final class KeyedChargeHandler
      extends CapturedEffectHandler[Any, Gateway, KeyedChargeRequested, TestRefusal, Unit]:
    def execute(req: KeyedChargeRequested, ctx: EffectCtx, gateway: Gateway)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], Unit] =
      gateway.payments.charge_!(ctx.callReference).map(_ => ())
    def onSucceeded(req: KeyedChargeRequested, ctx: EffectCtx, result: Unit)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onSkipped(req: KeyedChargeRequested, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onTerminalFailure(
        req: KeyedChargeRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using db: TypedDb[Any]): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: KeyedChargeRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] = Nil

  case class AckRequested(wallet: RefTo[Wallet]) extends EffectRequested[TestRefusal]
      derives MarcelCodec
  given EffectRequestedMeta[AckRequested] =
    EffectRequested.captured[AckRequested](EffectDeliveryMode.AtMostOnce)

  // Keep in step with the skeleton's CapturedAsyncHandler alias.
  abstract class AppCapturedHandler[E <: EffectRequested[Err], Err, Result](using
      EffectRequestedMeta[E],
      ResultShape[Result]
  ) extends CapturedEffectHandler[Any, Gateway, E, Err, Result]

  final class AckHandler(isAutomatic: Boolean = true, isDeclarationBroken: Boolean = false)
      extends AppCapturedHandler[AckRequested, TestRefusal, Unit]:
    override def retryPolicy: RetryPolicy = RetryPolicy.none

    override def reconciliation: Reconciliation[Any, Gateway, AckRequested, TestRefusal, Unit] =
      if isDeclarationBroken then throw new IllegalStateException("no policy configured")
      else if isAutomatic then
        Reconciliation.automatic(RetryPolicy.fixed(maxAttempts = 1, delayMs = 0L))(
          (_, ctx, gateway) =>
            gateway.payments
              .find_!(ctx.callReference)
              .map(_.map {
                case ReconciledOutcome.Succeeded(_) => ReconciledOutcome.Succeeded(())
                case ReconciledOutcome.Failed(error) => ReconciledOutcome.Failed(error)
              })
        )
      else Reconciliation.Manual

    def execute(req: AckRequested, ctx: EffectCtx, gateway: Gateway)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], Unit] =
      gateway.payments.charge_!(ctx.callReference).map(_ => ())

    def onSucceeded(req: AckRequested, ctx: EffectCtx, result: Unit)(using
        db: TypedDb[Any]
    ): List[EventDraft] = stamp(req.wallet, "acked")
    def onSkipped(req: AckRequested, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onTerminalFailure(
        req: AckRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using db: TypedDb[Any]): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: AckRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] = Nil

  enum SilentRefusal derives MarcelCodec:
    case Declined(code: String)

    override def toString: String = ""

  case class SilentChargeRequested(wallet: RefTo[Wallet]) extends EffectRequested[SilentRefusal]
      derives MarcelCodec
  given EffectRequestedMeta[SilentChargeRequested] =
    EffectRequested.captured[SilentChargeRequested](EffectDeliveryMode.AtMostOnce)

  final class SilentRefusalHandler
      extends CapturedEffectHandler[Any, Gateway, SilentChargeRequested, SilentRefusal, Unit]:
    val terminalFailures = new ConcurrentLinkedQueue[TerminalFailure[SilentRefusal]]()

    override def retryPolicy: RetryPolicy = RetryPolicy.none

    override def reconciliation
        : Reconciliation[Any, Gateway, SilentChargeRequested, SilentRefusal, Unit] =
      Reconciliation.automatic(RetryPolicy.fixed(maxAttempts = 1, delayMs = 0L)) {
        (_, ctx, gateway) =>
          gateway.payments.find_!(ctx.callReference): Unit
          Right(Some(ReconciledOutcome.Failed(SilentRefusal.Declined("declined"))))
      }

    def execute(req: SilentChargeRequested, ctx: EffectCtx, gateway: Gateway)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[SilentRefusal], Unit] =
      gateway.payments
        .charge_!(ctx.callReference)
        .map(_ => ())
        .left
        .map(_.mapKnown(_ => SilentRefusal.Declined("unexpected")))
    def onSucceeded(req: SilentChargeRequested, ctx: EffectCtx, result: Unit)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onSkipped(req: SilentChargeRequested, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onTerminalFailure(
        req: SilentChargeRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[SilentRefusal]
    )(using db: TypedDb[Any]): List[EventDraft] =
      terminalFailures.add(failure): Unit
      stamp(req.wallet, "failed")
    def onNeedsManualReconciliation(
        req: SilentChargeRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] = Nil

  final class KeyedAutomaticChargeHandler
      extends CapturedEffectHandler[Any, Gateway, KeyedChargeRequested, TestRefusal, String]:
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 2, delayMs = 0L)

    override def reconciliation
        : Reconciliation[Any, Gateway, KeyedChargeRequested, TestRefusal, String] =
      Reconciliation.automatic(RetryPolicy.fixed(maxAttempts = 1, delayMs = 0L)) {
        (_, ctx, gateway) => gateway.payments.find_!(ctx.callReference)
      }

    def execute(req: KeyedChargeRequested, ctx: EffectCtx, gateway: Gateway)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], String] = gateway.payments.charge_!(ctx.callReference)
    def onSucceeded(req: KeyedChargeRequested, ctx: EffectCtx, chargeId: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = stamp(req.wallet, s"paid:$chargeId")
    def onSkipped(req: KeyedChargeRequested, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onTerminalFailure(
        req: KeyedChargeRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using db: TypedDb[Any]): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: KeyedChargeRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] = Nil

  private def stamp(wallet: RefTo[Wallet], mark: String)(using db: TypedDb[Any]): List[EventDraft] =
    db.view[Wallet]
      .find(wallet)
      .toList
      .map(found => found.update(current => current.copy(label = s"${current.label}|$mark")).draft)

  private val i18n = marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)

  private def opts(
      provider: FakeProvider,
      handlers: List[EffectHandler[?, Gateway, ?, ?]]
  ): IO[RuntimeOptions[Unit, Unit, Gateway]] =
    IO(JFiles.createTempFile("effect-reconciliation-spec-", ".db")).map { path =>
      RuntimeOptions[Unit, Unit, Gateway](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = path,
        entities = List(MarcelEntity.of[Wallet]),
        ports = Gateway(provider),
        handlers = Nil,
        effectHandlers = handlers,
        effectOperationGuard = summon[EffectOperationGuard[Gateway]],
        startJobWorker = false
      )
    }

  private def worker(
      runtime: Runtime[IO, ?, ?, Gateway],
      provider: FakeProvider,
      handlers: List[EffectHandler[?, Gateway, ?, ?]],
      clock: IO[Instant],
      hooks: JobWorker.Hooks = JobWorker.Hooks.noop
  ): JobWorker[Gateway] =
    val registry = EffectHandlerRegistry(handlers, FrameworkEffects.none)
    new JobWorker[Gateway](
      runtime,
      Map(
        BuiltInJobTypes.EffectExecution -> new EffectExecutionJobHandler(registry, i18n),
        BuiltInJobTypes.EffectReconciliation -> new EffectReconciliationJobHandler(registry, i18n)
      ),
      ports = summon[EffectOperationGuard[Gateway]].guard(Gateway(provider)),
      clock = clock,
      hooks = hooks
    )

  private def fakeClock: IO[(AtomicLong, IO[Instant])] = IO.realTime.map { now =>
    val ref = new AtomicLong(now.toMillis)
    (ref, IO.realTime.map(real => Instant.ofEpochMilli(math.max(ref.get(), real.toMillis))))
  }

  private def createWallet(runtime: Runtime[IO, ?, ?, ?]): IO[RefTo[Wallet]] =
    runtime
      .append(EventDraft.EntityCreated(EntityName("wallet"), Map("label" -> "open".asJson)))
      .map {
        case event: Event.EntityCreated => RefTo[Wallet](event.ref.value)
        case other => throw new IllegalStateException(s"expected EntityCreated, got $other")
      }

  private def requestCharge[E <: EffectRequested[?]](
      runtime: Runtime[IO, ?, ?, ?],
      request: E,
      principal: JobPrincipal = JobPrincipal.anonymous
  )(using
      EffectRequestedMeta[E]
  ): IO[Unit] =
    runtime
      .appendInternalWithDrafts(
        Nil,
        List(EffectRequested.toDraft(request)),
        principal = principal
      )
      .void

  private def soleEffect(state: RawDb): TrackedEffect =
    state
      .getOrElse(EntityName("trackedEffect"), Map.empty)
      .values
      .toList
      .flatMap(TrackedEffectCodec.decodeFromMap(_).toOption) match
      case List(effect) => effect
      case other => fail(s"expected one tracked effect, got $other")

  private def walletLabel(state: RawDb, wallet: RefTo[Wallet]): Option[String] =
    TypedDb.detached[Any](state).view[Wallet].find(wallet).map(_.label)

  private def jobsOfType(state: RawDb, jobType: String): List[TrackedJob] =
    state.trackedJobs.all.filter(_.jobType == jobType)

  private val actor = RefTo[User]("019e2188-bbbb-7000-8000-reconactor")

  private val actorUser: User = User(
    id = actor,
    createdAt = Instant.ofEpochMilli(1L),
    updatedAt = Instant.ofEpochMilli(1L),
    email = Email.unsafe("reconciliation-actor@example.com"),
    isActive = true,
    scopes = PermissionScopes(Set.empty)
  )

  private def deactivateActor(path: java.nio.file.Path): IO[Unit] =
    IO.realTime.flatMap(now =>
      EventStore
        .open(path)
        .use(
          _.append(
            List(
              Event.FieldUpdated(
                EventEnvelope(
                  EventId("deactivate-actor"),
                  Instant.ofEpochMilli(now.toMillis),
                  TxnId("txn-deactivate-actor")
                ),
                User.marcelEntity.entityDef.name,
                actor.toRef,
                Map("isActive" -> false.asJson),
                Version(1)
              )
            )
          ).void
        )
    )

  private val inactiveActorHookSkipped =
    s"its hook did not run: ASYNC_ACTOR_INACTIVE: async actor '${actor.value}' is inactive"

  private def relabel(runtime: Runtime[IO, ?, ?, ?], wallet: RefTo[Wallet], label: String) =
    runtime.state.flatMap(state =>
      TypedDb.detached[Any](state).view[Wallet].find(wallet) match
        case Some(found) => runtime.append(found.update(_.copy(label = label)).draft).void
        case None => IO.raiseError(new IllegalStateException(s"missing wallet ${wallet.value}"))
    )

  private val noAnswer: Either[PortFailure[TestRefusal], String] =
    Left(PortFailure.OutcomeUnknown("gateway timed out"))

  private def scenario(
      provider: FakeProvider,
      handler: ChargeHandler,
      ticksAfterCharge: Int,
      hooks: JobWorker.Hooks = JobWorker.Hooks.noop
  )(
      between: (Runtime[IO, ?, ?, Gateway], RefTo[Wallet]) => IO[Unit] = (_, _) => IO.unit
  ): IO[(RawDb, List[Event], RefTo[Wallet])] =
    for
      options <- opts(provider, List(handler))
      result <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, ChargeRequested(wallet, "order-1"))
          jobs = worker(runtime, provider, List(handler), clock, hooks)
          _ <- jobs.tick
          _ <- between(runtime, wallet)
          _ <- (1 to ticksAfterCharge).toList.traverse_(_ => jobs.tick.void)
          state <- runtime.state.map(rowsInMemory)
          events <- EventStore.readAll(options.dbPath)
        yield (state, events, wallet)
      }
    yield result

  extension [A](list: List[A])
    private def traverse_(run: A => IO[Unit]): IO[Unit] =
      list.foldLeft(IO.unit)((acc, item) => acc *> run(item))

  test("an unknown outcome enters AutoReconciling with its reconciliation job, not a park"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler = ChargeHandler(isAutomatic = true)
    scenario(provider, handler, ticksAfterCharge = 0)().map { (state, events, wallet) =>
      val effect = soleEffect(state)
      effect.status match
        case EffectStatus.AutoReconciling(AutoReconciliationTrigger.UnknownOutcome(cause), _) =>
          assertEquals(cause, ParkCause.NoAnswer)
        case other => fail(s"expected AutoReconciling, got $other")
      val reconciliation = jobsOfType(state, BuiltInJobTypes.EffectReconciliation)
      assertEquals(reconciliation.map(_.status.isTerminal), List(false))
      assertEquals(effect.execution, ExecutionLink.Reconciling(reconciliation.head.id))
      assertEquals(events.count(_.isInstanceOf[Event.EffectNeedsManualReconciliation]), 0)
      assertEquals(walletLabel(state, wallet), Some("open"))
      assertEquals(handler.parkReasons.size, 0)
    }

  test("a lookup that finds the charge settles Sent with onSucceeded's drafts"):
    val provider = FakeProvider(
      List(noAnswer),
      List(Right(None), Right(Some(ReconciledOutcome.Succeeded("ch_42"))))
    )
    val handler = ChargeHandler(isAutomatic = true)
    scenario(provider, handler, ticksAfterCharge = 2)().map { (state, events, wallet) =>
      val effect = soleEffect(state)
      assert(effect.status.isSent, effect.status.toString)
      assertEquals(effect.execution, ExecutionLink.Idle)
      assertEquals(effect.localCompletionFailure, None)
      assertEquals(walletLabel(state, wallet), Some("open|paid:ch_42"))
      assertEquals(provider.lookupCount, 2)
      val reference = s"${effect.id.value}:1"
      assertEquals(provider.charged, List(reference))
      assertEquals(provider.lookedUp, List(reference, reference))
      val reconciled = events.collect { case event: Event.EffectReconciled => event }
      assertEquals(reconciled.map(_.finding), List(ReconciliationFinding.ProviderSucceeded))
      assertEquals(
        effect.attempts.map(_.outcome.map(_.isInstanceOf[AttemptOutcome.Succeeded])),
        List(Some(true))
      )
      val job = jobsOfType(state, BuiltInJobTypes.EffectReconciliation).head
      assert(job.status.isInstanceOf[JobStatus.Succeeded], job.status.toString)
    }

  test("a lookup that finds a failure settles Failed and runs onTerminalFailure"):
    val provider = FakeProvider(
      List(noAnswer),
      List(Right(Some(ReconciledOutcome.Failed(TestRefusal.Refused("card declined")))))
    )
    val handler = ChargeHandler(isAutomatic = true)
    scenario(provider, handler, ticksAfterCharge = 1)().map { (state, _, wallet) =>
      val effect = soleEffect(state)
      effect.status match
        case EffectStatus.Failed(error, _, knownError) =>
          assertEquals(error, "Refused(card declined)")
          assertEquals(knownError, Some((TestRefusal.Refused("card declined"): TestRefusal).asJson))
        case other => fail(s"expected Failed, got $other")
      assertEquals(walletLabel(state, wallet), Some("open|failed:card declined"))
      assertEquals(
        handler.terminalFailures
          .toArray(Array.empty[TerminalFailure[TestRefusal]])
          .toList
          .map(TestRefusal.describe),
        List("card declined")
      )
    }

  test("a policy that ends without a finding parks the effect and runs the park hook"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler =
      ChargeHandler(isAutomatic = true, policy = RetryPolicy.fixed(maxAttempts = 2, delayMs = 0L))
    scenario(provider, handler, ticksAfterCharge = 3)().map { (state, _, wallet) =>
      val effect = soleEffect(state)
      effect.status match
        case EffectStatus.NeedsManualReconciliation(parkReason, reason, _) =>
          assertEquals(
            parkReason,
            ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.PolicyEnded)
          )
          assertEquals(
            reason,
            "automatic reconciliation gave up: the provider had no answer by the last lookup"
          )
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      val reconciliationJob = jobsOfType(state, BuiltInJobTypes.EffectReconciliation).head.id
      assertEquals(
        effect.attempts.map(_.outcome.collect { case unknown: AttemptOutcome.OutcomeUnknown =>
          unknown.gaveUpBy
        }),
        List(Some(Some(CarrierAttempt(reconciliationJob, 2))))
      )
      assertEquals(provider.lookupCount, 2)
      assertEquals(walletLabel(state, wallet), Some("open|review"))
      assertEquals(
        handler.parkReasons.toArray(Array.empty[ManualParkReason]).toList,
        List(ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.PolicyEnded))
      )
      assertEquals(effect.execution, ExecutionLink.Idle)
    }

  test("a handler that is no longer automatic parks the effect on its next lookup"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val automatic = ChargeHandler(isAutomatic = true)
    val manual = ChargeHandler(isAutomatic = false)
    for
      options <- opts(provider, List(automatic))
      _ <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, ChargeRequested(wallet, "order-1"))
          _ <- worker(runtime, provider, List(automatic), clock).tick
        yield ()
      }
      settled <- Runtime
        .create[Unit, Unit, Gateway](options.copy(effectHandlers = List(manual)))
        .use { runtime =>
          for
            (_, clock) <- fakeClock
            _ <- worker(runtime, provider, List(manual), clock).tick
            state <- runtime.state.map(rowsInMemory)
          yield state
        }
    yield
      soleEffect(settled).status match
        case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
          assertEquals(
            parkReason,
            ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.NoLongerAutomatic)
          )
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertEquals(provider.lookupCount, 0)
      assertEquals(manual.parkReasons.size, 1)

  test("a manual handler parks an unknown outcome for a person, as before"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler = ChargeHandler(isAutomatic = false)
    scenario(provider, handler, ticksAfterCharge = 1)().map { (state, _, wallet) =>
      val effect = soleEffect(state)
      effect.status match
        case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
          assertEquals(parkReason, ManualParkReason.Unconsultable(ParkCause.NoAnswer))
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertEquals(jobsOfType(state, BuiltInJobTypes.EffectReconciliation), Nil)
      assertEquals(walletLabel(state, wallet), Some("open|review"))
    }

  test("a late provider success during AutoReconciling settles Sent and cancels the lookup job"):
    val provider = FakeProvider(List(Right("ch_late")), Nil)
    val handler = ChargeHandler(isAutomatic = true)
    for
      options <- opts(provider, List(handler))
      returned <- Deferred[IO, Unit]
      release <- Deferred[IO, Unit]
      result <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (clockRef, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, ChargeRequested(wallet, "order-1"))
          slow = worker(
            runtime,
            provider,
            List(handler),
            clock,
            JobWorker.Hooks.noop
              .copy(afterHandlerReturned = returned.complete(()).void *> release.get)
          )
          lookupJob <- slow.tick.background.use { slowTick =>
            for
              _ <- IO.race(returned.get, slowTick.flatMap(_.embedNever)).flatMap {
                case Left(()) => IO.unit
                case Right(_) => IO(fail("the slow tick ended before its handler returned"))
              }
              _ <- IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L + 1000L))
              _ <- worker(runtime, provider, List(handler), clock).tick
              reconciling <- runtime.state
              _ = assert(
                soleEffect(reconciling).status.isAutoReconciling,
                soleEffect(reconciling).status.toString
              )
              _ <- release.complete(())
              _ <- slowTick.flatMap(_.embedNever)
            yield jobsOfType(reconciling, BuiltInJobTypes.EffectReconciliation) match
              case List(job) => job.id
              case other => fail(s"expected one reconciliation job, got $other")
          }
          state <- runtime.state.map(rowsInMemory)
          events <- EventStore.readAll(options.dbPath)
        yield (state, events, wallet, lookupJob)
      }
    yield
      val (state, events, wallet, lookupJob) = result
      val effect = soleEffect(state)
      assert(effect.status.isSent, effect.status.toString)
      assertEquals(effect.localCompletionFailure, None)
      assertEquals(walletLabel(state, wallet), Some("open|paid:ch_late"))
      assertEquals(
        jobsOfType(state, BuiltInJobTypes.EffectReconciliation).map(job =>
          job.id -> job.status.isInstanceOf[JobStatus.Cancelled]
        ),
        List(lookupJob -> true)
      )
      val succeeded = events.collect { case event: Event.EffectAttemptSucceeded => event }
      val cancelled = events.collect {
        case event: Event.JobCancelled if event.trackedJobId == lookupJob => event
      }
      assertEquals(cancelled.size, 1)
      assertEquals(succeeded.map(_.envelope.txn), cancelled.map(_.envelope.txn))
      assertEquals(provider.lookupCount, 0)

  test("a lookup whose account can no longer act parks without its hook, marked for repair"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler = ChargeHandler(isAutomatic = true)
    for
      options <- opts(provider, List(handler))
      _ <- seedMember(options.dbPath, actorUser)
      wallet <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(
            runtime,
            ChargeRequested(wallet, "order-1"),
            JobPrincipal.Actor(Some(actor))
          )
          _ <- worker(runtime, provider, List(handler), clock).tick
          reconciling <- runtime.state.map(soleEffect)
        yield
          assert(reconciling.status.isAutoReconciling, reconciling.status.toString)
          wallet
      }
      _ <- deactivateActor(options.dbPath)
      state <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        fakeClock.flatMap((_, clock) => worker(runtime, provider, List(handler), clock).tick) *>
          runtime.state.map(rowsInMemory)
      }
    yield
      val effect = soleEffect(state)
      effect.status match
        case EffectStatus.NeedsManualReconciliation(parkReason, reason, _) =>
          assertEquals(
            parkReason,
            ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.PrincipalGone)
          )
          assertEquals(
            reason,
            "automatic reconciliation gave up: the account the effect runs as can no longer act"
          )
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertEquals(effect.localCompletionFailure.map(_.reason), Some(inactiveActorHookSkipped))
      assertEquals(effect.execution, ExecutionLink.Idle)
      assertEquals(provider.lookupCount, 0)
      assertEquals(handler.parkReasons.size, 0)
      assertEquals(walletLabel(state, wallet), Some("open"))
      assertEquals(
        jobsOfType(state, BuiltInJobTypes.EffectReconciliation)
          .map(_.status.getClass.getSimpleName),
        List("Failed")
      )

  test("a crashed charge whose account can no longer act parks without a lookup or its hook"):
    val provider = FakeProvider(Nil, Nil)
    val handler = ChargeHandler(isAutomatic = true)
    for
      options <- opts(provider, List(handler))
      _ <- seedMember(options.dbPath, actorUser)
      wallet <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          wallet <- createWallet(runtime)
          _ <- requestCharge(
            runtime,
            ChargeRequested(wallet, "order-1"),
            JobPrincipal.Actor(Some(actor))
          )
          state <- runtime.state
          effect = soleEffect(state)
          job = jobsOfType(state, BuiltInJobTypes.EffectExecution).head.id
          now <- IO.realTime.map(real => Instant.ofEpochMilli(real.toMillis))
          _ <- runtime.appendInternalWithDrafts(
            Nil,
            List(
              EventDraft
                .JobAttempted(job, 1, Some("crashed-worker"), now, Some(now.plusMillis(1L))),
              EventDraft.EffectAttempted(effect.id, 1, job, 1, now)
            ),
            principal = JobPrincipal.Actor(Some(actor))
          )
        yield wallet
      }
      _ <- deactivateActor(options.dbPath)
      state <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (clockRef, clock) <- fakeClock
          _ <- IO(clockRef.addAndGet(1000L))
          _ <- worker(runtime, provider, List(handler), clock).tick
          state <- runtime.state.map(rowsInMemory)
        yield state
      }
    yield
      val effect = soleEffect(state)
      effect.status match
        case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
          assertEquals(
            parkReason,
            ManualParkReason.AutomaticGaveUp(ParkCause.CrashedMidAttempt, GaveUp.PrincipalGone)
          )
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertEquals(effect.localCompletionFailure.map(_.reason), Some(inactiveActorHookSkipped))
      assertEquals(effect.execution, ExecutionLink.Idle)
      assertEquals(provider.charged, Nil)
      assertEquals(provider.lookupCount, 0)
      assertEquals(handler.parkReasons.size, 0)
      assertEquals(walletLabel(state, wallet), Some("open"))
      assertEquals(jobsOfType(state, BuiltInJobTypes.EffectReconciliation), Nil)

  test("a lookup job recovered past its policy's last lookup parks without looking up again"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler =
      ChargeHandler(isAutomatic = true, policy = RetryPolicy.fixed(maxAttempts = 1, delayMs = 0L))
    for
      options <- opts(provider, List(handler))
      result <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (clockRef, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, ChargeRequested(wallet, "order-1"))
          jobs = worker(runtime, provider, List(handler), clock)
          _ <- jobs.tick
          lookupJob <- runtime.state.map(
            jobsOfType(_, BuiltInJobTypes.EffectReconciliation).head.id
          )
          now <- clock
          _ <- runtime.appendInternalWithDrafts(
            Nil,
            List(
              EventDraft
                .JobAttempted(lookupJob, 1, Some("crashed-worker"), now, Some(now.plusMillis(1L)))
            ),
            principal = JobPrincipal.anonymous
          )
          _ <- IO(clockRef.set(now.toEpochMilli + 1000L))
          _ <- jobs.tick
          state <- runtime.state.map(rowsInMemory)
        yield (state, wallet, lookupJob)
      }
    yield
      val (state, wallet, lookupJob) = result
      val effect = soleEffect(state)
      effect.status match
        case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
          assertEquals(
            parkReason,
            ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.PolicyEnded)
          )
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertEquals(
        effect.attempts.map(_.outcome.collect { case unknown: AttemptOutcome.OutcomeUnknown =>
          unknown.gaveUpBy
        }),
        List(Some(Some(CarrierAttempt(lookupJob, 2))))
      )
      assertEquals(effect.localCompletionFailure, None)
      assertEquals(provider.lookupCount, 0)
      assertEquals(walletLabel(state, wallet), Some("open|review"))
      assertEquals(
        handler.parkReasons.toArray(Array.empty[ManualParkReason]).toList,
        List(ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.PolicyEnded))
      )

  test("a lookup whose reads changed before its write ends its attempt, which the policy counts"):
    val provider =
      FakeProvider(List(noAnswer), List(Right(Some(ReconciledOutcome.Succeeded("ch_1")))))
    val handler = ChargeHandler(
      isAutomatic = true,
      policy = RetryPolicy.fixed(maxAttempts = 1, delayMs = 0L),
      doesLookupReadWallet = true
    )
    for
      options <- opts(provider, List(handler))
      result <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, ChargeRequested(wallet, "order-1"))
          _ <- worker(runtime, provider, List(handler), clock).tick
          _ <- worker(
            runtime,
            provider,
            List(handler),
            clock,
            JobWorker.Hooks.noop.copy(afterHandlerReturned = relabel(runtime, wallet, "moved"))
          ).tick
          _ <- worker(runtime, provider, List(handler), clock).tick
          state <- runtime.state.map(rowsInMemory)
          events <- EventStore.readAll(options.dbPath)
        yield (state, events, wallet)
      }
    yield
      val (state, events, wallet) = result
      val effect = soleEffect(state)
      effect.status match
        case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
          assertEquals(
            parkReason,
            ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.PolicyEnded)
          )
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertEquals(provider.lookupCount, 1)
      assert(!walletLabel(state, wallet).exists(_.contains("paid")), walletLabel(state, wallet))
      val lookupJob = jobsOfType(state, BuiltInJobTypes.EffectReconciliation) match
        case List(job) => job
        case other => fail(s"expected one reconciliation job, got $other")
      assertEquals(
        events.collect {
          case attempted: Event.JobAttempted if attempted.trackedJobId == lookupJob.id =>
            attempted.attemptNumber
        },
        List(1, 2)
      )

  private def operatorDecision(
      runtime: Runtime[IO, ?, ?, ?],
      resolution: EffectReconciliationResolution
  ): IO[Either[OperatorResolution.Refusal, OperatorResolution.Resolved]] =
    runtime.state.flatMap(state =>
      runtime.resolveParkedEffect(
        soleEffect(state).id,
        resolution,
        "checked the provider dashboard",
        FrameworkPrincipal.SupervisorAdmin
      )
    )

  test("a person's success on an automatic handler returns the effect for a single lookup"):
    val provider = FakeProvider(
      List(noAnswer),
      Nil
    )
    val handler =
      ChargeHandler(isAutomatic = true, policy = RetryPolicy.fixed(maxAttempts = 1, delayMs = 0L))
    scenario(provider, handler, ticksAfterCharge = 2) { (runtime, _) =>
      for
        (_, clock) <- fakeClock
        _ <- worker(runtime, provider, List(handler), clock).tick
        parked <- runtime.state.map(soleEffect)
        _ = assert(parked.status.isParkedForReconciliation, parked.status.toString)
        resolved <- operatorDecision(runtime, EffectReconciliationResolution.ConfirmedSucceeded)
        reconciling <- runtime.state.map(soleEffect)
      yield
        assertEquals(resolved, Right(OperatorResolution.Resolved.Reconciling))
        reconciling.status match
          case EffectStatus.AutoReconciling(
                AutoReconciliationTrigger.OperatorConfirmedSuccess(explanation),
                _
              ) =>
            assertEquals(explanation, "checked the provider dashboard")
          case other => fail(s"expected AutoReconciling, got $other")
    }.map { (state, _, wallet) =>
      val effect = soleEffect(state)
      assert(effect.status.isSent, effect.status.toString)
      assertEquals(provider.lookupCount, 2)
      assertEquals(
        effect.localCompletionFailure.map(_.reason),
        Some(OperatorResolution.ConfirmedResultUnknown)
      )
      assertEquals(walletLabel(state, wallet), Some("open|review"))
    }

  test(
    "a person's success on a manual handler settles Sent, marked for repair when Result has data"
  ):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler = ChargeHandler(isAutomatic = false)
    scenario(provider, handler, ticksAfterCharge = 0) { (runtime, _) =>
      for
        (_, clock) <- fakeClock
        _ <- worker(runtime, provider, List(handler), clock).tick
        resolved <- operatorDecision(runtime, EffectReconciliationResolution.ConfirmedSucceeded)
      yield assertEquals(resolved, Right(OperatorResolution.Resolved.Settled))
    }.map { (state, _, wallet) =>
      val effect = soleEffect(state)
      assert(effect.status.isSent, effect.status.toString)
      assertEquals(
        effect.localCompletionFailure.map(_.reason),
        Some(OperatorResolution.ConfirmedResultUnknown)
      )
      assertEquals(walletLabel(state, wallet), Some("open|review"))
      assertEquals(jobsOfType(state, BuiltInJobTypes.EffectReconciliation), Nil)
    }

  test("a person's failure runs onTerminalFailure with the operator's explanation"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler = ChargeHandler(isAutomatic = false)
    scenario(provider, handler, ticksAfterCharge = 0) { (runtime, _) =>
      for
        (_, clock) <- fakeClock
        _ <- worker(runtime, provider, List(handler), clock).tick
        resolved <- operatorDecision(runtime, EffectReconciliationResolution.ConfirmedFailed)
      yield assertEquals(resolved, Right(OperatorResolution.Resolved.Settled))
    }.map { (state, _, wallet) =>
      val effect = soleEffect(state)
      assert(effect.status.isFailed, effect.status.toString)
      assertEquals(
        walletLabel(state, wallet),
        Some("open|review|failed:checked the provider dashboard")
      )
      handler.terminalFailures.toArray(Array.empty[TerminalFailure[TestRefusal]]).toList match
        case List(failure: TerminalFailure.ConfirmedByOperator[?]) =>
          assertEquals(failure.attempts, 1)
        case other => fail(s"expected one ConfirmedByOperator failure, got $other")
    }

  test("a person's success the one lookup cannot verify settles Sent marked, even for Unit"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler = new AckHandler
    for
      options <- opts(provider, List(handler))
      result <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, AckRequested(wallet))
          jobs = worker(runtime, provider, List(handler), clock)
          _ <- jobs.tick
          _ <- jobs.tick
          parked <- runtime.state.map(soleEffect)
          _ = assert(parked.status.isParkedForReconciliation, parked.status.toString)
          resolved <- operatorDecision(runtime, EffectReconciliationResolution.ConfirmedSucceeded)
          _ <- jobs.tick
          state <- runtime.state.map(rowsInMemory)
        yield (resolved, state, wallet)
      }
    yield
      val (resolved, state, wallet) = result
      assertEquals(resolved, Right(OperatorResolution.Resolved.Reconciling))
      val effect = soleEffect(state)
      assert(effect.status.isSent, effect.status.toString)
      assertEquals(
        effect.localCompletionFailure.map(_.reason),
        Some(OperatorResolution.ConfirmedResultUnknown)
      )
      assertEquals(walletLabel(state, wallet), Some("open"))
      assertEquals(provider.lookupCount, 2)

  test("a person's success on a manual Unit handler runs onSucceeded without a repair mark"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler = new AckHandler(isAutomatic = false)
    for
      options <- opts(provider, List(handler))
      result <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, AckRequested(wallet))
          _ <- worker(runtime, provider, List(handler), clock).tick
          parked <- runtime.state.map(soleEffect)
          _ = assert(parked.status.isParkedForReconciliation, parked.status.toString)
          resolved <- operatorDecision(runtime, EffectReconciliationResolution.ConfirmedSucceeded)
          state <- runtime.state.map(rowsInMemory)
        yield (resolved, state, wallet)
      }
    yield
      val (resolved, state, wallet) = result
      assertEquals(resolved, Right(OperatorResolution.Resolved.Settled))
      val effect = soleEffect(state)
      assert(effect.status.isSent, effect.status.toString)
      assertEquals(effect.localCompletionFailure, None)
      assertEquals(walletLabel(state, wallet), Some("open|acked"))
      assertEquals(provider.lookupCount, 0)

  test("a person's resolution during a stop drain is refused and leaves the park"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler = ChargeHandler(isAutomatic = false)
    for
      options <- opts(provider, List(handler))
      result <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, ChargeRequested(wallet, "order-1"))
          _ <- worker(runtime, provider, List(handler), clock).tick
          drained <- runtime.drainJobsForStop(50.millis, 1.minute, Duration.Zero)
          resolved <- operatorDecision(
            runtime,
            EffectReconciliationResolution.ConfirmedFailed
          ).attempt
          state <- runtime.state.map(rowsInMemory)
        yield (drained, resolved, state, wallet)
      }
    yield
      val (drained, resolved, state, wallet) = result
      assert(drained.isInstanceOf[JobScheduling.DrainForStopResult.Ready], drained.toString)
      resolved match
        case Left(Runtime.StopDrainingException) => ()
        case other => fail(s"expected a stop-drain refusal, got $other")
      soleEffect(state).status match
        case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
          assertEquals(parkReason, ManualParkReason.Unconsultable(ParkCause.NoAnswer))
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertEquals(handler.terminalFailures.size, 0)
      assertEquals(walletLabel(state, wallet), Some("open|review"))

  private def parkedUndecodableCharge: List[Event] =
    val effectType = summon[EffectRequestedMeta[ChargeRequested]].effectType
    List(
      s"""{"kind":"effect.requested","id":"requested","t":100,"txn":"txn-1","causation":null,"trackedEffectId":"te-charge","effectType":"$effectType","deliveryMode":{"AtMostOnce":{}},"providerIdempotencyKey":null,"payload":{"amount":1},"context":[],"dataMode":{"CapturedAtRequest":{}},"awaitedForMs":null,"principal":{"Actor":{"actor":null}}}""",
      """{"kind":"job.requested","id":"job-requested","t":100,"txn":"txn-1","causation":null,"trackedJobId":"job-charge","jobType":"__marcel.EffectExecution","payload":{"trackedEffectId":"te-charge"},"context":[],"runAt":100,"groupKey":"effect:te-charge","priority":0,"dataMode":{"CapturedAtRequest":{}},"principal":{"Actor":{"actor":null}}}""",
      """{"kind":"job.attempted","id":"job-attempted","t":200,"txn":"txn-2","causation":null,"trackedJobId":"job-charge","attemptNumber":1,"workerId":"worker-1","startedAt":200,"leaseUntil":300}""",
      """{"kind":"effect.attempted","id":"attempted","t":200,"txn":"txn-2","causation":null,"trackedEffectId":"te-charge","attemptNumber":1,"executionJobId":"job-charge","executionAttemptNumber":1,"startedAt":200}""",
      """{"kind":"effect.needs-reconciliation","id":"parked","t":250,"txn":"txn-3","causation":null,"trackedEffectId":"te-charge","attemptNumber":1,"parkReason":{"Unconsultable":{"cause":{"NoAnswer":{}}}},"reason":"outcome unknown","detectedAt":250,"carrierClose":{"ProducedBy":{"attempt":{"carrier":"job-charge","attemptNumber":1}}}}"""
    ).map(line =>
      io.circe.parser.decode[Event](line).fold(error => fail(s"$error: $line"), identity)
    )

  private val undecodableCharge =
    "payload decode failed for ChargeRequested: DecodingFailure at .wallet: Missing required field"

  private def resolveUndecodableThenReboot(
      resolution: EffectReconciliationResolution
  ): IO[(Either[OperatorResolution.Refusal, OperatorResolution.Resolved], RawDb, FakeProvider)] =
    val provider = FakeProvider(Nil, Nil)
    val handler = ChargeHandler(isAutomatic = true)
    for
      options <- opts(provider, List(handler))
      _ <- EventStore.appendTo(options.dbPath)(parkedUndecodableCharge)
      resolved <- Runtime.create[Unit, Unit, Gateway](options).use(operatorDecision(_, resolution))
      rebooted <- Runtime.create[Unit, Unit, Gateway](options).use(_.state.map(rowsInMemory))
    yield (resolved, rebooted, provider)

  test("a person's success on a request that no longer decodes settles Sent marked, and boots"):
    resolveUndecodableThenReboot(EffectReconciliationResolution.ConfirmedSucceeded).map {
      (resolved, rebooted, provider) =>
        assertEquals(resolved, Right(OperatorResolution.Resolved.Settled))
        val effect = soleEffect(rebooted)
        assert(effect.status.isSent, effect.status.toString)
        assertEquals(
          effect.localCompletionFailure.map(_.reason),
          Some(
            s"${OperatorResolution.ConfirmedResultUnknown}; the lookup cannot run: $undecodableCharge"
          )
        )
        assertEquals(jobsOfType(rebooted, BuiltInJobTypes.EffectReconciliation), Nil)
        assertEquals(provider.lookupCount, 0)
    }

  test("a person's failure on a request that no longer decodes settles Failed marked"):
    resolveUndecodableThenReboot(EffectReconciliationResolution.ConfirmedFailed).map {
      (resolved, rebooted, _) =>
        assertEquals(resolved, Right(OperatorResolution.Resolved.Settled))
        val effect = soleEffect(rebooted)
        assert(effect.status.isFailed, effect.status.toString)
        assertEquals(
          effect.localCompletionFailure.map(_.reason),
          Some(s"terminal or reconciliation hook failed: $undecodableCharge")
        )
    }

  test("a reconciliation declaration that throws parks the unknown outcome for a person"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler = ChargeHandler(isAutomatic = true, isDeclarationBroken = true)
    scenario(provider, handler, ticksAfterCharge = 0)().map { (state, _, wallet) =>
      val effect = soleEffect(state)
      effect.status match
        case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
          assertEquals(
            parkReason,
            ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.CannotRunLookup)
          )
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertEquals(jobsOfType(state, BuiltInJobTypes.EffectReconciliation), Nil)
      assertEquals(provider.lookupCount, 0)
      assertEquals(walletLabel(state, wallet), Some("open|review"))
    }

  test("endless recursion in a reconciliation declaration or lookup parks the effect"):
    List(
      (RecursiveIn.Declaration, GaveUp.CannotRunLookup),
      (RecursiveIn.Lookup, GaveUp.PolicyEnded)
    ).traverse_ { (recursiveIn, gaveUp) =>
      val handler = ChargeHandler(
        isAutomatic = true,
        policy = RetryPolicy.fixed(maxAttempts = 2, delayMs = 0L),
        recursiveIn = Some(recursiveIn)
      )
      scenario(FakeProvider(List(noAnswer), Nil), handler, ticksAfterCharge = 3)().map {
        (state, _, wallet) =>
          soleEffect(state).status match
            case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
              assertEquals(
                parkReason,
                ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, gaveUp)
              )
            case other => fail(s"expected NeedsManualReconciliation, got $other")
          assertEquals(walletLabel(state, wallet), Some("open|review"))
      }
    }

  test("endless recursion in onTerminalFailure settles a person's failure marked for repair"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler =
      ChargeHandler(isAutomatic = false, recursiveIn = Some(RecursiveIn.TerminalFailure))
    scenario(provider, handler, ticksAfterCharge = 0) { (runtime, _) =>
      operatorDecision(runtime, EffectReconciliationResolution.ConfirmedFailed)
        .map(assertEquals(_, Right(OperatorResolution.Resolved.Settled)))
    }.map { (state, _, wallet) =>
      val effect = soleEffect(state)
      assert(effect.status.isFailed, effect.status.toString)
      val reason = effect.localCompletionFailure.map(_.reason).getOrElse("")
      assert(reason.contains("StackOverflowError"), reason)
      assertEquals(walletLabel(state, wallet), Some("open|review"))
    }

  test("endless recursion in a handler's write scope fails a person's resolution"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val broken = ChargeHandler(isAutomatic = false, recursiveIn = Some(RecursiveIn.WriteScope))
    val working = ChargeHandler(isAutomatic = false)
    val system = JobPrincipal.System(
      AsyncWriteScope(effects = Set(summon[EffectRequestedMeta[ChargeRequested]].effectType))
    )
    for
      options <- opts(provider, List(broken))
      (resolved, effect) <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, ChargeRequested(wallet, "order-1"), system)
          _ <- worker(runtime, provider, List(working), clock).tick
          resolved <-
            operatorDecision(runtime, EffectReconciliationResolution.ConfirmedFailed).attempt
          state <- runtime.state
        yield (resolved, soleEffect(state))
      }
    yield
      assertEquals(resolved.left.map(_.toString), Left("java.lang.StackOverflowError"))
      assert(effect.status.isParkedForReconciliation, effect.status.toString)

  test("a reconciliation declaration that starts throwing parks the lookup it owned"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val automatic = ChargeHandler(isAutomatic = true)
    val broken = ChargeHandler(isAutomatic = true, isDeclarationBroken = true)
    for
      options <- opts(provider, List(automatic))
      _ <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, ChargeRequested(wallet, "order-1"))
          _ <- worker(runtime, provider, List(automatic), clock).tick
        yield ()
      }
      parked <- Runtime
        .create[Unit, Unit, Gateway](options.copy(effectHandlers = List(broken)))
        .use { runtime =>
          for
            (_, clock) <- fakeClock
            _ <- worker(runtime, provider, List(broken), clock).tick
            state <- runtime.state.map(rowsInMemory)
          yield state
        }
    yield
      soleEffect(parked).status match
        case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
          assertEquals(
            parkReason,
            ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.CannotRunLookup)
          )
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertEquals(provider.lookupCount, 0)
      assertEquals(
        broken.parkReasons.toArray(Array.empty[ManualParkReason]).toList,
        List(ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.CannotRunLookup))
      )
      assertEquals(
        jobsOfType(parked, BuiltInJobTypes.EffectReconciliation).map(_.status.isTerminal),
        List(true)
      )

  test("a declaration or stored call that throws resolves to a lookup that cannot run"):
    val find: ReconciliationLookup[Any, Unit, String, TestRefusal, String] =
      (_, _, _) => Right(None)
    def resolve(
        declared: => Reconciliation[Any, Unit, String, TestRefusal, String],
        call: => Either[HandlerFailure.Unrunnable, String]
    ): ReconciliationMode[Unit] =
      Reconciliation.resolved(
        declared,
        call,
        (error: TestRefusal) => EncodedKnownError(error.asJson, error.toString)
      )((_, _, _) => LocalCompletion(_ => Nil))
    def detailOf(mode: ReconciliationMode[Unit]): String = mode match
      case ReconciliationMode.Unrunnable(detail) => detail
      case other => fail(s"expected Unrunnable, got $other")
    val migrationThrew = detailOf(
      resolve(Reconciliation.automatic()(find), throw new IllegalStateException("migration broke"))
    )
    assert(migrationThrew.contains("migration broke"), migrationThrew)
    val declarationThrew =
      detailOf(resolve(throw new IllegalStateException("no policy configured"), Right("call")))
    assert(declarationThrew.contains("no policy configured"), declarationThrew)
    assertEquals(
      detailOf(
        resolve(Reconciliation.automatic()(find), Left(HandlerFailure.Unrunnable("undecodable")))
      ),
      "undecodable"
    )
    assertEquals(
      resolve(Reconciliation.Manual, throw new IllegalStateException("never read")),
      ReconciliationMode.Manual
    )
    resolve(Reconciliation.automatic()(find), Right("call")) match
      case ReconciliationMode.Automatic(policy, _) =>
        assertEquals(policy, Reconciliation.defaultPolicy)
      case other => fail(s"expected Automatic, got $other")

  test("a found refusal whose description is blank still settles Failed with its hook"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler = new SilentRefusalHandler
    for
      options <- opts(provider, List(handler))
      result <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, SilentChargeRequested(wallet))
          jobs = worker(runtime, provider, List(handler), clock)
          _ <- jobs.tick
          _ <- jobs.tick
          state <- runtime.state.map(rowsInMemory)
        yield (state, wallet)
      }
    yield
      val (state, wallet) = result
      soleEffect(state).status match
        case EffectStatus.Failed(error, _, knownError) =>
          assertEquals(error, "the provider reported that the call failed")
          assertEquals(knownError, Some((SilentRefusal.Declined("declined"): SilentRefusal).asJson))
        case other => fail(s"expected Failed, got $other")
      assertEquals(soleEffect(state).localCompletionFailure, None)
      assertEquals(walletLabel(state, wallet), Some("open|failed"))
      assertEquals(
        handler.terminalFailures.toArray(Array.empty[TerminalFailure[SilentRefusal]]).toList,
        List(TerminalFailure.Known(SilentRefusal.Declined("declined"))(1))
      )

  test("a person's success whose lookup can no longer run settles Sent marked, even for Unit"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val automatic = new AckHandler
    val broken = new AckHandler(isDeclarationBroken = true)
    for
      options <- opts(provider, List(automatic))
      wallet <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, AckRequested(wallet))
          jobs = worker(runtime, provider, List(automatic), clock)
          _ <- jobs.tick
          _ <- jobs.tick
          parked <- runtime.state.map(soleEffect)
          _ = assert(parked.status.isParkedForReconciliation, parked.status.toString)
        yield wallet
      }
      result <- Runtime
        .create[Unit, Unit, Gateway](options.copy(effectHandlers = List(broken)))
        .use { runtime =>
          for
            resolved <- operatorDecision(runtime, EffectReconciliationResolution.ConfirmedSucceeded)
            state <- runtime.state.map(rowsInMemory)
          yield (resolved, state)
        }
    yield
      val (resolved, state) = result
      assertEquals(resolved, Right(OperatorResolution.Resolved.Settled))
      val effect = soleEffect(state)
      assert(effect.status.isSent, effect.status.toString)
      val reason = effect.localCompletionFailure.map(_.reason).getOrElse("")
      assert(reason.startsWith(OperatorResolution.ConfirmedResultUnknown), reason)
      assert(reason.contains("no policy configured"), reason)
      assertEquals(walletLabel(state, wallet), Some("open"))
      assertEquals(provider.lookupCount, 1)

  test("a keyed retry that was not sent hands the earlier unknown call to the lookup"):
    val provider = FakeProvider(
      List(noAnswer, Left(PortFailure.NotSent("rate limited"))),
      List(Right(Some(ReconciledOutcome.Succeeded("ch_1"))))
    )
    val handler = new KeyedAutomaticChargeHandler
    for
      options <- opts(provider, List(handler))
      result <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, KeyedChargeRequested(wallet, "keyed"))
          jobs = worker(runtime, provider, List(handler), clock)
          _ <- jobs.tick
          _ <- jobs.tick
          _ <- jobs.tick
          state <- runtime.state.map(rowsInMemory)
        yield (state, wallet)
      }
    yield
      val (state, wallet) = result
      val effect = soleEffect(state)
      assert(effect.status.isSent, effect.status.toString)
      assertEquals(effect.localCompletionFailure, None)
      val key = effect.providerIdempotencyKey.get
      assertEquals(provider.charged, List(key, key))
      assertEquals(provider.lookedUp, List(key))
      effect.attempts.map(_.outcome) match
        case List(Some(_: AttemptOutcome.Succeeded), Some(_: AttemptOutcome.FailedAttempt)) => ()
        case other => fail(s"expected the unknown first attempt to settle, got $other")
      assertEquals(walletLabel(state, wallet), Some("open|paid:ch_1"))

  test("boot cancels a duplicate carrier before it checks one carrier per effect"):
    val provider = FakeProvider(Nil, Nil)
    val handler = ChargeHandler(isAutomatic = false)
    for
      options <- opts(provider, List(handler))
      queued <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, ChargeRequested(wallet, "order-1"))
          state <- runtime.state
        yield soleEffect(state)
      }
      at <- WallClock.now
      _ <- EventStore.appendTo(options.dbPath)(
        List(
          EffectJob
            .Execution(queued.id)
            .requested(
              queued.context,
              queued.principal,
              EventEnvelope(EventId("duplicate-carrier"), at, TxnId("duplicate-carrier"), None)
            )
        )
      )
      rebooted <- Runtime.create[Unit, Unit, Gateway](options).use(_.state.map(rowsInMemory))
    yield
      val effect = soleEffect(rebooted)
      val jobs = jobsOfType(rebooted, BuiltInJobTypes.EffectExecution)
      assertEquals(jobs.size, 2)
      assertEquals(jobs.count(_.status.isInstanceOf[JobStatus.Cancelled]), 1)
      effect.execution match
        case ExecutionLink.Queued(carrier) =>
          assertEquals(jobs.filterNot(_.status.isTerminal).map(_.id), List(carrier))
        case other => fail(s"expected a queued link, got $other")
      assertEquals(effect.executionErrors, Nil)

  test("boot requests a lookup job for an AutoReconciling effect whose request is missing"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler = ChargeHandler(isAutomatic = true)
    for
      options <- opts(provider, List(handler))
      _ <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, ChargeRequested(wallet, "order-1"))
          _ <- worker(runtime, provider, List(handler), clock).tick
        yield ()
      }
      events <- EventStore.readAll(options.dbPath)
      copied <- IO(JFiles.createTempFile("effect-reconciliation-spec-", ".db"))
      _ <- EventStore.appendTo(copied)(events.filterNot {
        case requested: Event.JobRequested =>
          requested.jobType == BuiltInJobTypes.EffectReconciliation
        case _ => false
      })
      rebooted <- Runtime
        .create[Unit, Unit, Gateway](options.copy(dbPath = copied))
        .use(_.state.map(rowsInMemory))
    yield
      val effect = soleEffect(rebooted)
      assert(effect.status.isAutoReconciling, effect.status.toString)
      jobsOfType(rebooted, BuiltInJobTypes.EffectReconciliation) match
        case List(job) =>
          assertEquals(effect.execution, ExecutionLink.Reconciling(job.id))
          assert(!job.status.isTerminal, job.status.toString)
        case other => fail(s"expected one reconciliation job, got $other")

  test("boot gives an AutoReconciling effect without a live job a new reconciliation job"):
    val provider = FakeProvider(List(noAnswer), Nil)
    val handler = ChargeHandler(isAutomatic = true)
    for
      options <- opts(provider, List(handler))
      orphaned <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, ChargeRequested(wallet, "order-1"))
          _ <- worker(runtime, provider, List(handler), clock).tick
          state <- runtime.state
        yield jobsOfType(state, BuiltInJobTypes.EffectReconciliation).head.id
      }
      at <- WallClock.now
      _ <- EventStore.appendTo(options.dbPath)(
        List(
          Event.JobCancelled(
            EventEnvelope(EventId("stray-cancel"), at, TxnId("stray-cancel"), None),
            orphaned,
            "stray",
            at
          )
        )
      )
      rebooted <- Runtime.create[Unit, Unit, Gateway](options).use(_.state.map(rowsInMemory))
    yield
      val effect = soleEffect(rebooted)
      val jobs = jobsOfType(rebooted, BuiltInJobTypes.EffectReconciliation)
      assert(effect.status.isAutoReconciling, effect.status.toString)
      effect.execution match
        case ExecutionLink.Reconciling(job) =>
          assertNotEquals(job, orphaned)
          assert(jobs.exists(candidate => candidate.id == job && !candidate.status.isTerminal))
        case other => fail(s"expected a reconciling link, got $other")
      assertEquals(jobs.size, 2)

  test("ctx.callReference is the provider key, or the effect id and attempt number"):
    val provider = FakeProvider(Nil, Nil)
    val keyed = new KeyedChargeHandler
    val unkeyed = ChargeHandler(isAutomatic = false)
    for
      options <- opts(provider, List(keyed, unkeyed))
      _ <- Runtime.create[Unit, Unit, Gateway](options).use { runtime =>
        for
          (_, clock) <- fakeClock
          wallet <- createWallet(runtime)
          _ <- requestCharge(runtime, KeyedChargeRequested(wallet, "keyed"))
          _ <- requestCharge(runtime, ChargeRequested(wallet, "unkeyed"))
          jobs = worker(runtime, provider, List(keyed, unkeyed), clock)
          _ <- jobs.tick
          _ <- jobs.tick
          state <- runtime.state
        yield
          val effects = state
            .getOrElse(EntityName("trackedEffect"), Map.empty)
            .values
            .toList
            .flatMap(TrackedEffectCodec.decodeFromMap(_).toOption)
          def effectOf(meta: EffectRequestedMeta[?]) =
            effects.find(_.effectType == meta.effectType).get
          val keyedEffect = effectOf(summon[EffectRequestedMeta[KeyedChargeRequested]])
          val unkeyedEffect = effectOf(summon[EffectRequestedMeta[ChargeRequested]])
          assertEquals(keyedEffect.providerIdempotencyKey, Some(keyedEffect.id.value))
          assertEquals(unkeyedEffect.providerIdempotencyKey, None)
          assertEquals(
            provider.charged.sorted,
            List(keyedEffect.id.value, s"${unkeyedEffect.id.value}:1").sorted
          )
      }
    yield ()
