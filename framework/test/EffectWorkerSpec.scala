package marcel.test

import java.time.Instant
import scala.math.Ordering.Implicits.infixOrderingOps

import cats.effect.{Deferred, IO}
import io.circe.Encoder
import io.circe.syntax.*
import marcel.async.*
import marcel.auth.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.events.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.schema.*
import marcel.server.*
import marcel.values.*
import marcel.write.*
import marcel.test.AppAccessFixtures.seedMember
import marcel.appaccess.AppMembership
import marcel.effects.*
import marcel.jobs.*
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicLong}
import scala.concurrent.duration.*
import marcel.test.ProviderPhase.{registeredAnswer, withConstantCompletion}
import marcel.i18n.TestMessages

/** End-to-end worker behavior: dispatch a TrackedEffect through a real Runtime and verify the
  * resulting state (status, attempts) matches the handler's outcome. Covers happy path, permanent
  * failure, retryable failure with retry scheduling, retry exhaustion, and exception-as-retryable
  * translation.
  *
  * Each test:
  *   1. Sets up a Runtime in a temp file with TrackedEffect auto-registered (Phase-3 systemEntities
  *      injection in Runtime.create). 2. Emits an `EventDraft.EffectRequested` to project the
  *      TrackedEffect row and its built-in EffectExecution job. 3. Constructs a `JobWorker` with a
  *      controllable clock and the internal effect job handler. 4. Calls `worker.tick` to step the
  *      worker one dispatch at a time (no fiber spin). 5. Asserts the resulting TrackedEffect via
  *      `db.trackedEffects[E]`.
  */
class EffectWorkerSpec extends CatsEffectSuite:

  // Test fixtures

  case class TestAccount(
      id: RefTo[TestAccount],
      createdAt: Instant,
      updatedAt: Instant,
      label: String
  ) extends Entity[TestAccount] derives MarcelCodec, MarcelEntity

  case class TestEffectRequested(account: RefTo[TestAccount], note: String)
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[TestEffectRequested] =
    EffectRequested.captured[TestEffectRequested](EffectDeliveryMode.ProviderIdempotent)

  case class AtMostEffectRequested(account: RefTo[TestAccount], note: String)
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[AtMostEffectRequested] =
    EffectRequested.captured[AtMostEffectRequested](EffectDeliveryMode.AtMostOnce)

  case class MaterializedTestEffectRequested(note: String) extends EffectRequested[TestRefusal]
      derives MarcelCodec
  case class PreparedTestEffect(note: String) derives MarcelCodec
  given EffectRequestedMeta[MaterializedTestEffectRequested] =
    EffectRequested.materialized[MaterializedTestEffectRequested, PreparedTestEffect](
      EffectDeliveryMode.ProviderIdempotent
    )

  final class MaterializedTestHandler(
      preparation: () => Preparation[PreparedTestEffect, TestRefusal],
      skippedDrafts: List[EventDraft] = Nil,
      failureDrafts: List[EventDraft] = Nil
  ) extends MaterializedEffectHandler[
        Any,
        Unit,
        MaterializedTestEffectRequested,
        TestRefusal,
        PreparedTestEffect,
        Unit
      ]:
    val prepareCount = new AtomicInteger(0)
    val executeCount = new AtomicInteger(0)
    val executedPrepared = new ConcurrentLinkedQueue[PreparedTestEffect]()
    val terminalFailures =
      new ConcurrentLinkedQueue[TerminalFailure[TestRefusal]]()
    val skippedContexts = new ConcurrentLinkedQueue[EffectCtx]()
    val terminalFailureContexts = new ConcurrentLinkedQueue[EffectCtx]()

    def prepare(req: MaterializedTestEffectRequested)(using
        db: TypedDb[Any]
    ): Preparation[PreparedTestEffect, TestRefusal] =
      prepareCount.incrementAndGet(): Unit
      preparation()

    def execute(prepared: PreparedTestEffect, ctx: EffectCtx, ports: Unit)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], Unit] =
      executeCount.incrementAndGet(): Unit
      executedPrepared.add(prepared): Unit
      Right(())

    def onSucceeded(
        req: MaterializedTestEffectRequested,
        ctx: EffectCtx,
        prepared: PreparedTestEffect,
        result: Unit
    )(using db: TypedDb[Any]): List[EventDraft] = Nil

    def onSkipped(req: MaterializedTestEffectRequested, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      skippedContexts.add(ctx): Unit
      skippedDrafts

    def onTerminalFailure(
        req: MaterializedTestEffectRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      terminalFailures.add(failure): Unit
      terminalFailureContexts.add(ctx): Unit
      failureDrafts

    def onNeedsManualReconciliation(
        req: MaterializedTestEffectRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] = Nil

  final class GuardedHandler(guard: TypedDb[Any] => CurrentGuard)
      extends CapturedEffectHandler[Any, Unit, TestEffectRequested, TestRefusal, Unit]:
    val guardCount = new AtomicInteger(0)
    val executeCount = new AtomicInteger(0)

    override def currentGuard(req: TestEffectRequested)(using db: TypedDb[Any]): CurrentGuard =
      guardCount.incrementAndGet(): Unit
      guard(db)

    def execute(req: TestEffectRequested, ctx: EffectCtx, ports: Unit)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], Unit] =
      executeCount.incrementAndGet(): Unit
      Right(())

    def onSucceeded(req: TestEffectRequested, ctx: EffectCtx, result: Unit)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onSkipped(req: TestEffectRequested, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onTerminalFailure(
        req: TestEffectRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: TestEffectRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  trait MutationPort:
    def read_!(name: String)(using ReadEffect): String
    def lookup_!(name: String)(using ReadEffect): Either[PortFailure[Nothing], String]
    def mutate_!(payload: String)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], String]

  final class RecordingMutationPort(
      outcomes: Map[String, Either[PortFailure[TestRefusal], String]] = Map.empty,
      unknownLookups: Int = 0,
      thrownByPayload: Map[String, Throwable] = Map.empty
  ) extends MutationPort derives Effect:
    private val reads = new ConcurrentLinkedQueue[String]()
    private val lookups = new AtomicInteger(0)
    private val mutations =
      new ConcurrentLinkedQueue[(String, Option[String])]()

    def read_!(name: String)(using ReadEffect): String =
      reads.add(name): Unit
      s"value-$name"

    def lookup_!(name: String)(using ReadEffect): Either[PortFailure[Nothing], String] =
      if lookups.incrementAndGet() <= unknownLookups then
        Left(PortFailure.OutcomeUnknown(s"lookup of $name timed out"))
      else Right(s"value-$name")

    def mutate_!(payload: String)(using
        write: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], String] =
      mutations.add(payload -> write.idempotencyKey): Unit
      thrownByPayload.get(payload).foreach(thrown => throw thrown)
      outcomes.getOrElse(payload, Right(s"provider-$payload"))

    final def observedReads: List[String] = reads.toArray(Array.empty[String]).toList
    final def observedMutations: List[(String, Option[String])] =
      mutations.toArray(Array.empty[(String, Option[String])]).toList

  final class ProviderIdempotentRecoveryRacePort extends MutationPort derives Effect:
    private val calls = new AtomicInteger(0)
    private val mutations =
      new ConcurrentLinkedQueue[(String, Option[String])]()
    private val secondEntered = new CountDownLatch(1)
    private val releaseSecond = new CountDownLatch(1)

    def read_!(name: String)(using ReadEffect): String = s"value-$name"

    def lookup_!(name: String)(using ReadEffect): Either[PortFailure[Nothing], String] =
      Right(s"value-$name")

    def mutate_!(payload: String)(using
        write: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], String] =
      val call = calls.incrementAndGet()
      mutations.add(payload -> write.idempotencyKey): Unit
      if call == 1 then Right("provider-accepted")
      else
        secondEntered.countDown()
        if !releaseSecond.await(10L, TimeUnit.SECONDS) then
          throw new IllegalStateException("timed out waiting to release recovered provider call")
        Left(PortFailure.NotSent("recovered call did not reach the provider"))

    final def awaitSecondCall(): Boolean = secondEntered.await(10L, TimeUnit.SECONDS)
    final def releaseSecondCall(): Unit = releaseSecond.countDown()
    final def observedMutations: List[(String, Option[String])] =
      mutations.toArray(Array.empty[(String, Option[String])]).toList

  /** Deliberately invalid provider implementation for the residual-boundary regression: the one
    * registered public call fans out into two raw mutations. The registry wrapper can count the
    * outer port API call, not arbitrary SDK/network work performed inside its body.
    */
  final class CompositeMutationPort(raw: MutationPort) extends MutationPort derives Effect:
    def read_!(name: String)(using ReadEffect): String = raw.read_!(name)
    def lookup_!(name: String)(using ReadEffect): Either[PortFailure[Nothing], String] =
      raw.lookup_!(name)
    def mutate_!(payload: String)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], String] =
      raw
        .mutate_!(s"$payload-inner-A")
        .flatMap(_ => raw.mutate_!(s"$payload-inner-B"))

  case class MutationEffects(mutations: MutationPort)

  abstract class MutationHandler[E <: EffectRequested[TestRefusal]](using EffectRequestedMeta[E])
      extends EffectHandler[Any, MutationEffects, E, TestRefusal]:
    val reconciliationRequirements: ConcurrentLinkedQueue[ReconciliationRequired] =
      new ConcurrentLinkedQueue()

    def onTerminalFailure(req: E, ctx: EffectCtx, failure: TerminalFailure[TestRefusal])(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

    def onNeedsManualReconciliation(req: E, ctx: EffectCtx, required: ReconciliationRequired)(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      reconciliationRequirements.add(required): Unit
      Nil

  final class AtMostTwoMutationHandler extends MutationHandler[AtMostEffectRequested]:
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)

    def callProvider(req: AtMostEffectRequested, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        ports.mutations
          .mutate_!("A")
          .flatMap(_ =>
            ports.mutations
              .mutate_!("B")
              .map(_ => List.empty[EventDraft])
          )

  final class SingleMutationHandler[E <: EffectRequested[TestRefusal]](using
      EffectRequestedMeta[E]
  ) extends MutationHandler[E]:
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)

    def callProvider(req: E, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion(ports.mutations.mutate_!("A").map(_ => List.empty[EventDraft]))

  final class NestedCallThenUnreadableThrowPort extends MutationPort derives Effect:
    private val keys = new ConcurrentLinkedQueue[Option[String]]()

    def read_!(name: String)(using ReadEffect): String = s"value-$name"

    def lookup_!(name: String)(using ReadEffect): Either[PortFailure[Nothing], String] =
      Right(s"value-$name")

    final def observedKeys: List[Option[String]] = keys.toArray(Array.empty[Option[String]]).toList

    def mutate_!(payload: String)(using
        write: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], String] =
      keys.add(write.idempotencyKey): Unit
      try EffectCall.unsafeProviderOperation("nested", "mutate")(Right("nested")): Unit
      catch case _: IllegalStateException => ()
      throw new RuntimeException:
        override def getMessage: String = throw new IllegalStateException("unreadable")

  final class NestedRejectionPropagatesPort extends MutationPort derives Effect:
    val mutationCount = new AtomicInteger(0)

    def read_!(name: String)(using ReadEffect): String = s"value-$name"

    def lookup_!(name: String)(using ReadEffect): Either[PortFailure[Nothing], String] =
      Right(s"value-$name")

    def mutate_!(payload: String)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], String] =
      mutationCount.incrementAndGet(): Unit
      EffectCall.unsafeProviderOperation("nested", "mutate")(Right("nested"))

  final class ProviderTwoMutationHandler extends MutationHandler[TestEffectRequested]:
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)

    def callProvider(req: TestEffectRequested, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        try
          ports.mutations
            .mutate_!("payload-A")
            .flatMap(_ =>
              ports.mutations
                .mutate_!("payload-B")
                .map(_ => List.empty[EventDraft])
            )
        catch
          // The attempt keeps its violation if app code swallows the guard.
          case _: IllegalStateException => Right(Nil)

  final class NotSentThenSecondHandler extends MutationHandler[AtMostEffectRequested]:
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)

    def callProvider(req: AtMostEffectRequested, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        val _ = ports.mutations.mutate_!("A")
        ports.mutations
          .mutate_!("B")
          .map(_ => Nil)

  final class OneMutationHandler extends MutationHandler[TestEffectRequested]:
    def callProvider(req: TestEffectRequested, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        val _ = ports.mutations.read_!("before")
        val _ = ports.mutations.read_!("again")
        ports.mutations
          .mutate_!("only")
          .map(_ => List.empty[EventDraft])

  final class UnsupportedRawPortHandler(raw: MutationPort)
      extends MutationHandler[TestEffectRequested]:
    def callProvider(req: TestEffectRequested, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        raw
          .mutate_!("raw-outside-boundary")
          .flatMap(_ =>
            ports.mutations
              .mutate_!("registered-inside-boundary")
              .map(_ => Nil)
          )

  final class UnsupportedFutureHopHandler extends MutationHandler[TestEffectRequested]:
    def callProvider(req: TestEffectRequested, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        import scala.concurrent.{Await, ExecutionContext, Future}
        given ExecutionContext = ExecutionContext.global

        Await
          .result(Future(ports.mutations.mutate_!("future-hop-A")), 5.seconds)
          .flatMap(_ =>
            Await
              .result(Future(ports.mutations.mutate_!("future-hop-B")), 5.seconds)
              .map(_ => Nil)
          )

  final class MisclassifyingAtMostHandler(payload: String)
      extends MutationHandler[AtMostEffectRequested]:
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)

    def callProvider(req: AtMostEffectRequested, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        val _ = ports.mutations.mutate_!(payload)
        Left(PortFailure.NotSent("handler collapsed the provider outcome to retryable"))

  final class MisclassifyingProviderHandler(payload: String)
      extends MutationHandler[TestEffectRequested]:
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 10000L)

    def callProvider(req: TestEffectRequested, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        val _ = ports.mutations.mutate_!(payload)
        Left(PortFailure.NotSent("handler collapsed the provider outcome to retryable"))

  final class FalseSuccessHandler(payload: String) extends MutationHandler[AtMostEffectRequested]:
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 10000L)

    def callProvider(req: AtMostEffectRequested, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        val _ = ports.mutations.mutate_!(payload)
        Right(Nil)

  final class ThrowAfterSuccessHandler(
      payload: String,
      thrown: Throwable = new IllegalStateException(
        "local handler crash after known provider success"
      )
  ) extends MutationHandler[AtMostEffectRequested]:
    val terminalFailures = new ConcurrentLinkedQueue[TerminalFailure[TestRefusal]]()

    def callProvider(req: AtMostEffectRequested, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        val _ = ports.mutations.mutate_!(payload)
        throw thrown

    override def onTerminalFailure(
        req: AtMostEffectRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      terminalFailures.add(failure): Unit
      Nil
  final class SucceedingMutationHandler[E <: EffectRequested[TestRefusal]](payload: String)(using
      EffectRequestedMeta[E]
  ) extends MutationHandler[E]:
    def callProvider(req: E, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        ports.mutations.mutate_!(payload).map(_ => Nil)

  final class LookupThenMutateHandler[E <: EffectRequested[TestRefusal]](using
      EffectRequestedMeta[E]
  ) extends MutationHandler[E]:
    val terminalFailures =
      new ConcurrentLinkedQueue[TerminalFailure[TestRefusal]]()
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 2, delayMs = 0L)

    def callProvider(req: E, ctx: EffectCtx, ports: MutationEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        ports.mutations
          .lookup_!("customer")
          .flatMap(ports.mutations.mutate_!)
          .map(_ => Nil)

    override def onTerminalFailure(req: E, ctx: EffectCtx, failure: TerminalFailure[TestRefusal])(
        using db: TypedDb[Any]
    ): List[EventDraft] =
      terminalFailures.add(failure): Unit
      Nil

  trait ReadSetProvider:
    def send_!(label: String)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], Unit]

  final class RecordingReadSetProvider extends ReadSetProvider derives Effect:
    private val labels = new ConcurrentLinkedQueue[String]()

    def send_!(label: String)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], Unit] =
      labels.add(label): Unit
      Right(())

    final def sentLabels: List[String] = labels.toArray(Array.empty[String]).toList

  case class ReadSetEffects(provider: ReadSetProvider)

  case class TestEffectCompleted(account: RefTo[TestAccount], note: String) extends AppEvent
      derives MarcelCodec
  given AppEventMeta[TestEffectCompleted] = AppEvent.derived[TestEffectCompleted]

  case class TestEffectRejected(account: RefTo[TestAccount], reason: String) extends AppEvent
      derives MarcelCodec
  given AppEventMeta[TestEffectRejected] = AppEvent.derived[TestEffectRejected]

  case class DeactivateCausalActorCommand(userId: RefTo[User]) derives MarcelCodec

  object DeactivateCausalActorCommand
      extends CommandSpec[Any, Any, DeactivateCausalActorCommand, Unit]:
    override val name = CommandName("__test.DeactivateCausalActor")
    def access: AccessRule[Any, Any, DeactivateCausalActorCommand, Unit] =
      AccessRule.public[Any, DeactivateCausalActorCommand]
    def validate(
        args: DeactivateCausalActorCommand,
        db: TypedDb[Any],
        clock: Clock
    ): List[OperationError] = Nil
    def optimisticHint(args: DeactivateCausalActorCommand, db: TypedDb[Any]): List[EventDraft] = Nil

  object DeactivateCausalActorHandler
      extends CommandHandler[Any, Any, Any, DeactivateCausalActorCommand, Unit](
        DeactivateCausalActorCommand
      ),
        SystemHandlerMarker:
    def handle(args: DeactivateCausalActorCommand, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Users.find(args.userId) match
        case Some(user) => Right(List(user.update(_.copy(isActive = false)).draft))
        case None =>
          Left(
            OperationError.Form(
              "MISSING_USER",
              TestMessages.text(s"user/${args.userId.value} does not exist")
            )
          )

  /** Programmable handler — a function decides each attempt's outcome, another decides the
    * terminal-failure compensation. Lets the same test fixture drive happy / retry / permanent /
    * throw / compensation scenarios.
    */
  class ProgrammableHandler(
      outcomes: List[Either[PortFailure[TestRefusal], List[EventDraft]]],
      override val retryPolicy: RetryPolicy = RetryPolicy.default,
      onTerminal: (TestEffectRequested, TerminalFailure[TestRefusal]) => List[EventDraft] =
        (_, _) => Nil,
      onReconciliation: (TestEffectRequested, ReconciliationRequired) => List[EventDraft] =
        (_, _) => Nil,
      attemptsWithoutProviderCall: Set[Int] = Set.empty
  ) extends EffectHandler[Any, Unit, TestEffectRequested, TestRefusal]:
    val callCount: AtomicInteger = new AtomicInteger(0)
    val captured: ConcurrentLinkedQueue[TestEffectRequested] =
      new ConcurrentLinkedQueue()
    val terminalFailures: ConcurrentLinkedQueue[TerminalFailure[TestRefusal]] =
      new ConcurrentLinkedQueue()
    val terminalContexts: ConcurrentLinkedQueue[EffectCtx] = new ConcurrentLinkedQueue()
    def callProvider(req: TestEffectRequested, ctx: EffectCtx, ports: Unit)(using
        cap: marcel.effects.NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        val i = callCount.getAndIncrement()
        captured.add(req)
        val outcome = if i < outcomes.size then outcomes(i) else outcomes.last
        if attemptsWithoutProviderCall.contains(i + 1) then outcome else registeredAnswer(outcome)
    def onTerminalFailure(
        req: TestEffectRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      terminalFailures.add(failure)
      terminalContexts.add(ctx)
      onTerminal(req, failure)
    val reconciliationRequirements: ConcurrentLinkedQueue[ReconciliationRequired] =
      new ConcurrentLinkedQueue()
    def onNeedsManualReconciliation(
        req: TestEffectRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] =
      reconciliationRequirements.add(required)
      onReconciliation(req, required)

  case class MaterializedStampRequested(account: RefTo[TestAccount])
      extends EffectRequested[TestRefusal] derives MarcelCodec
  case class PreparedStamp(account: RefTo[TestAccount]) derives MarcelCodec
  given EffectRequestedMeta[MaterializedStampRequested] =
    EffectRequested.materialized[MaterializedStampRequested, PreparedStamp](
      EffectDeliveryMode.ProviderIdempotent
    )

  final class MaterializedStampingHandler
      extends MaterializedEffectHandler[
        Any,
        ReadSetEffects,
        MaterializedStampRequested,
        TestRefusal,
        PreparedStamp,
        Unit
      ]:
    val executions = new AtomicInteger(0)
    val localRuns = new AtomicInteger(0)

    def prepare(req: MaterializedStampRequested)(using
        db: TypedDb[Any]
    ): Preparation[PreparedStamp, TestRefusal] = Preparation.Ready(PreparedStamp(req.account))

    def execute(prepared: PreparedStamp, ctx: EffectCtx, ports: ReadSetEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], Unit] =
      executions.incrementAndGet(): Unit
      ports.provider.send_!(prepared.account.value)

    def onSucceeded(
        req: MaterializedStampRequested,
        ctx: EffectCtx,
        prepared: PreparedStamp,
        result: Unit
    )(using db: TypedDb[Any]): List[EventDraft] =
      localRuns.incrementAndGet(): Unit
      db.view[TestAccount]
        .find(prepared.account)
        .toList
        .map(found => found.update(current => current.copy(label = s"${current.label}|sent")).draft)

    def onSkipped(req: MaterializedStampRequested, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

    def onTerminalFailure(
        req: MaterializedStampRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

    def onNeedsManualReconciliation(
        req: MaterializedStampRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  enum StampedCompletion:
    case Stamps, Throws, RejectedOnRecompute

  final class StampingHandler[E <: EffectRequested[TestRefusal]](
      account: E => RefTo[TestAccount],
      providerFailure: Option[PortFailure[TestRefusal]] = None,
      completion: StampedCompletion = StampedCompletion.Stamps,
      override val retryPolicy: RetryPolicy = RetryPolicy.none
  )(using EffectRequestedMeta[E])
      extends CapturedEffectHandler[Any, ReadSetEffects, E, TestRefusal, Unit]:
    val executions = new AtomicInteger(0)
    val localRuns = new AtomicInteger(0)

    def execute(req: E, ctx: EffectCtx, ports: ReadSetEffects)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], Unit] =
      executions.incrementAndGet(): Unit
      providerFailure match
        case Some(failure) => registeredAnswer(Left(failure))
        case None => ports.provider.send_!(account(req).value)

    def onSucceeded(req: E, ctx: EffectCtx, result: Unit)(using
        db: TypedDb[Any]
    ): List[EventDraft] = completion match
      case StampedCompletion.Stamps => stamp(account(req), "sent")
      case StampedCompletion.Throws =>
        localRuns.incrementAndGet(): Unit
        throw new IllegalStateException("completion crashed")
      case StampedCompletion.RejectedOnRecompute =>
        val stamped = stamp(account(req), "sent")
        if localRuns.get() == 1 then stamped
        else stamped :+ TestEffectCompleted(account(req), "unhandled").produced

    def onSkipped(req: E, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

    def onTerminalFailure(req: E, ctx: EffectCtx, failure: TerminalFailure[TestRefusal])(using
        db: TypedDb[Any]
    ): List[EventDraft] = stamp(account(req), "refunded")

    def onNeedsManualReconciliation(req: E, ctx: EffectCtx, required: ReconciliationRequired)(using
        db: TypedDb[Any]
    ): List[EventDraft] = stamp(account(req), "reconciling")

    private def stamp(ref: RefTo[TestAccount], mark: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      localRuns.incrementAndGet(): Unit
      db.view[TestAccount]
        .find(ref)
        .toList
        .map(found =>
          found.update(current => current.copy(label = s"${current.label}|$mark")).draft
        )

  class NilReadTerminalHandler extends EffectHandler[Any, Unit, TestEffectRequested, TestRefusal]:
    val callCount = new AtomicInteger(0)
    val terminalCalls = new AtomicInteger(0)
    def callProvider(req: TestEffectRequested, ctx: EffectCtx, ports: Unit)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        callCount.incrementAndGet(): Unit
        Left(PortFailure.Known(TestRefusal.Refused("provider rejected")))
    def onTerminalFailure(
        req: TestEffectRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      terminalCalls.incrementAndGet(): Unit
      if req.account.resolve.isDefined then () else ()
      Nil
    def onNeedsManualReconciliation(
        req: TestEffectRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  /** Result events emitted by effect handlers must have a subscriber (unhandled app events are
    * rejected at append) — tests that emit them register this no-op consumer.
    */
  class NoopEventHandler[E <: AppEvent](key: String)(using AppEventMeta[E])
      extends marcel.events.EventHandler[Any, Unit, E](key):
    def handle(event: E, ctx: marcel.events.EventCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] = Right(Nil)

  class ThrowingHandler[E <: EffectRequested[TestRefusal]](
      registeredAnswerBeforeThrow: Option[PortFailure[TestRefusal]] = None,
      thrown: () => Throwable = () => new IllegalStateException("boom")
  )(using EffectRequestedMeta[E])
      extends EffectHandler[Any, Unit, E, TestRefusal]:
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 2, delayMs = 0L)
    val callCount = new AtomicInteger(0)
    val terminalFailures =
      new ConcurrentLinkedQueue[TerminalFailure[TestRefusal]]()
    val reconciliationRequirements =
      new ConcurrentLinkedQueue[ReconciliationRequired]()
    def callProvider(req: E, ctx: EffectCtx, ports: Unit)(using
        cap: marcel.effects.NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        callCount.incrementAndGet(): Unit
        registeredAnswerBeforeThrow.foreach(failure => registeredAnswer(Left(failure)): Unit)
        throw thrown()
    def onTerminalFailure(req: E, ctx: EffectCtx, failure: TerminalFailure[TestRefusal])(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      terminalFailures.add(failure): Unit
      Nil
    def onNeedsManualReconciliation(req: E, ctx: EffectCtx, required: ReconciliationRequired)(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      reconciliationRequirements.add(required): Unit
      Nil

  class RegisteredAnswersHandler[E <: EffectRequested[TestRefusal]](
      answers: List[PortFailure[TestRefusal]]
  )(using EffectRequestedMeta[E])
      extends EffectHandler[Any, Unit, E, TestRefusal]:
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 2, delayMs = 0L)
    private val callCount = new AtomicInteger(0)
    val terminalFailures = new ConcurrentLinkedQueue[TerminalFailure[TestRefusal]]()
    val reconciliationRequirements = new ConcurrentLinkedQueue[ReconciliationRequired]()
    def callProvider(req: E, ctx: EffectCtx, ports: Unit)(using
        cap: marcel.effects.NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        registeredAnswer(Left(answers(callCount.getAndIncrement().min(answers.size - 1))))
    def onTerminalFailure(req: E, ctx: EffectCtx, failure: TerminalFailure[TestRefusal])(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      terminalFailures.add(failure): Unit
      Nil
    def onNeedsManualReconciliation(req: E, ctx: EffectCtx, required: ReconciliationRequired)(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      reconciliationRequirements.add(required): Unit
      Nil

  final class SkipsOnSecondGuardHandler
      extends CapturedEffectHandler[Any, Unit, AtMostEffectRequested, TestRefusal, Unit]:
    private val guardCount = new AtomicInteger(0)
    val executeCount = new AtomicInteger(0)

    override def currentGuard(req: AtMostEffectRequested)(using db: TypedDb[Any]): CurrentGuard =
      if guardCount.getAndIncrement() == 0 then CurrentGuard.Proceed
      else CurrentGuard.Skip("order cancelled")

    def execute(req: AtMostEffectRequested, ctx: EffectCtx, ports: Unit)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], Unit] =
      executeCount.incrementAndGet(): Unit
      registeredAnswer(Left(PortFailure.OutcomeUnknown("timeout")))

    def onSucceeded(req: AtMostEffectRequested, ctx: EffectCtx, result: Unit)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onSkipped(req: AtMostEffectRequested, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onTerminalFailure(
        req: AtMostEffectRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: AtMostEffectRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  class AtMostAmbiguousHandler extends EffectHandler[Any, Unit, AtMostEffectRequested, TestRefusal]:
    val callCount = new AtomicInteger(0)
    val capabilityKeys = new ConcurrentLinkedQueue[Option[String]]()
    val contextKeys = new ConcurrentLinkedQueue[Option[String]]()
    val reconciliationRequirements: ConcurrentLinkedQueue[ReconciliationRequired] =
      new ConcurrentLinkedQueue()
    val reconciliationContexts: ConcurrentLinkedQueue[EffectCtx] = new ConcurrentLinkedQueue()
    override def retryPolicy: RetryPolicy = RetryPolicy.exponential(maxAttempts = 5)
    def callProvider(req: AtMostEffectRequested, ctx: EffectCtx, ports: Unit)(using
        cap: marcel.effects.NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        callCount.incrementAndGet(): Unit
        capabilityKeys.add(cap.idempotencyKey): Unit
        contextKeys.add(ctx.providerIdempotencyKey): Unit
        registeredAnswer(Left(PortFailure.OutcomeUnknown("response timeout after send")))
    def onTerminalFailure(
        req: AtMostEffectRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: AtMostEffectRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      reconciliationRequirements.add(required)
      reconciliationContexts.add(ctx)
      Nil

  class BlockingAtMostSuccessHandler(started: CountDownLatch, release: CountDownLatch)
      extends EffectHandler[Any, Unit, AtMostEffectRequested, TestRefusal]:
    val callCount = new AtomicInteger(0)
    def callProvider(req: AtMostEffectRequested, ctx: EffectCtx, ports: Unit)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        callCount.incrementAndGet(): Unit
        started.countDown()
        if release.await(5L, TimeUnit.SECONDS) then Right(Nil)
        else throw new IllegalStateException("timed out waiting to release effect handler")
    def onTerminalFailure(
        req: AtMostEffectRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: AtMostEffectRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  private val registryProviderHandler = new ProgrammableHandler(List(Right(Nil)))
  private val registryAtMostHandler =
    new EffectHandler[Any, Unit, AtMostEffectRequested, TestRefusal]:
      def callProvider(req: AtMostEffectRequested, ctx: EffectCtx, ports: Unit)(using
          cap: marcel.effects.NonIdempotentWriteEffect
      ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
        withConstantCompletion(Right(Nil))
      def onTerminalFailure(
          req: AtMostEffectRequested,
          ctx: EffectCtx,
          failure: TerminalFailure[TestRefusal]
      )(using
          db: TypedDb[Any]
      ): List[EventDraft] = Nil
      def onNeedsManualReconciliation(
          req: AtMostEffectRequested,
          ctx: EffectCtx,
          required: ReconciliationRequired
      )(using
          db: TypedDb[Any]
      ): List[EventDraft] = Nil

  private def freshOpts: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("effect-worker-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(MarcelEntity.of[TestAccount]),
        ports = (),
        handlers = Nil,
        effectHandlers = List(registryProviderHandler, registryAtMostHandler),
        startJobWorker = false
      )
    }

  /** A clock the test controls: starts at 1000 and advances explicitly. */
  private def fakeClock: IO[(AtomicLong, IO[Instant])] = IO.realTime.map { now =>
    val ref = new AtomicLong(now.toMillis)
    (ref, IO.realTime.map(realNow => Instant.ofEpochMilli(math.max(ref.get(), realNow.toMillis))))
  }

  private def contextsOf(
      captured: ConcurrentLinkedQueue[EffectCtx]
  ): List[(RefTo[TrackedEffect], Int, Instant)] =
    captured
      .toArray(Array.empty[EffectCtx])
      .toList
      .map(ctx => (ctx.trackedEffectId, ctx.attemptNumber, ctx.startedAt))

  private def soleEmittedEffectId(events: List[Event]): RefTo[TrackedEffect] =
    events.collect { case requested: Event.EffectRequested => requested.trackedEffectId } match
      case List(effectId) => effectId
      case other => fail(s"expected one emitted effect, got $other")

  private def soleCarrierStartedAt(events: List[Event]): Instant =
    events.collect { case attempted: Event.JobAttempted => attempted.startedAt } match
      case List(startedAt) => startedAt
      case other => fail(s"expected one carrier attempt, got $other")

  /** Find the TrackedEffect row for the only emitted effect in state. Asserts exactly one row
    * exists for clarity in failure messages.
    */
  private def assertNothingSettled(state: RawDb, events: List[Event]): Unit =
    val effect = soleTrackedEffect(state)
    assertEquals(effect.status, EffectStatus.Attempting)
    assertEquals(effect.localCompletionFailure, None)
    val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
    assert(carrier.status.isAttempting, carrier.status.toString)
    assertEquals(carrierClosings(events), 0)
    assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 0)

  private def staleLeaseOf(state: RawDb): Instant =
    state.trackedJobs.all
      .find(_.jobType == EffectExecution.jobType)
      .flatMap(_.attempts.lastOption.flatMap(_.leaseUntil))
      .get

  private def carrierClosings(events: List[Event]): Int =
    events.count(Carrier.closedBy(_).isDefined)

  private def soleTrackedEffect(state: RawDb): TrackedEffect =
    val rows = state
      .getOrElse(EntityName("trackedEffect"), Map.empty)
      .values
      .toList
      .flatMap(inst => TrackedEffectCodec.decodeFromMap(inst).toOption)
    assertEquals(rows.size, 1, s"expected one TrackedEffect row, got ${rows.size}")
    rows.head

  private def effectJobWorker(
      runtime: Runtime[IO, ?, ?, Unit],
      effectHandlers: Map[String, EffectHandler[?, Unit, ?, ?]],
      clock: IO[Instant],
      hooks: JobWorker.Hooks = JobWorker.Hooks.noop
  ): JobWorker[Unit] =
    val jobHandlers =
      if effectHandlers.isEmpty then Map.empty[String, JobHandler[?, Unit, ?]]
      else
        Map(
          BuiltInJobTypes.EffectExecution ->
            new EffectExecutionJobHandler[Unit](
              EffectHandlerRegistry(effectHandlers.values.toList, FrameworkEffects.none),
              marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
            )
        )
    new JobWorker[Unit](runtime, jobHandlers, ports = (), clock = clock, hooks = hooks)

  private def effectJobWorkerWithEffects[Ports](
      runtime: Runtime[IO, ?, ?, Ports],
      effectHandlers: Map[String, EffectHandler[?, Ports, ?, ?]],
      ports: Ports,
      operationGuard: EffectOperationGuard[Ports],
      clock: IO[Instant],
      hooks: JobWorker.Hooks = JobWorker.Hooks.noop
  ): JobWorker[Ports] =
    val jobHandlers = Map(
      BuiltInJobTypes.EffectExecution -> new EffectExecutionJobHandler[Ports](
        EffectHandlerRegistry(effectHandlers.values.toList, FrameworkEffects.none),
        marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
      )
    )
    new JobWorker[Ports](
      runtime,
      jobHandlers,
      ports = operationGuard.guard(ports),
      clock = clock,
      hooks = hooks
    )

  private def mutationOpts(
      ports: MutationEffects,
      handler: EffectHandler[?, MutationEffects, ?, ?]
  ): IO[RuntimeOptions[Unit, Unit, MutationEffects]] =
    IO(JFiles.createTempFile("effect-provider-operation-spec-", ".db")).map { path =>
      RuntimeOptions[Unit, Unit, MutationEffects](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = path,
        entities = List(MarcelEntity.of[TestAccount]),
        ports = ports,
        handlers = Nil,
        effectHandlers = List(handler),
        effectOperationGuard = summon[EffectOperationGuard[MutationEffects]],
        startJobWorker = false
      )
    }

  private def registeredReadSetOpts(
      ports: ReadSetEffects,
      handler: EffectHandler[?, ReadSetEffects, ?, ?]
  ): IO[RuntimeOptions[Unit, Unit, ReadSetEffects]] =
    IO(JFiles.createTempFile("effect-read-set-provider-spec-", ".db")).map { path =>
      RuntimeOptions[Unit, Unit, ReadSetEffects](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = Encoder.encodeUnit,
        dbPath = path,
        entities = List(MarcelEntity.of[TestAccount]),
        ports = ports,
        handlers = Nil,
        effectHandlers = List(handler),
        effectOperationGuard = summon[EffectOperationGuard[ReadSetEffects]],
        startJobWorker = false
      )
    }

  private def registeredReadSetWorker(
      runtime: Runtime[IO, ?, ?, ReadSetEffects],
      ports: ReadSetEffects,
      handler: EffectHandler[?, ReadSetEffects, ?, ?],
      clock: IO[Instant],
      hooks: JobWorker.Hooks = JobWorker.Hooks.noop
  ): JobWorker[ReadSetEffects] =
    new JobWorker[ReadSetEffects](
      runtime,
      Map(
        BuiltInJobTypes.EffectExecution ->
          new EffectExecutionJobHandler[ReadSetEffects](
            EffectHandlerRegistry(List(handler), FrameworkEffects.none),
            marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
          )
      ),
      summon[EffectOperationGuard[ReadSetEffects]].guard(ports),
      clock = clock,
      hooks = hooks
    )

  private def appendPublicEffect[E <: EffectRequested[TestRefusal]](
      runtime: Runtime[IO, ?, ?, ?],
      request: E
  )(using EffectRequestedMeta[E]): IO[Unit] =
    runtime
      .appendInternalWithDrafts(
        Nil,
        List(EffectRequested.toDraft(request)),
        principal = JobPrincipal.anonymous
      )
      .void

  private def createAccount(
      runtime: Runtime[IO, ?, ?, ?],
      label: String
  ): IO[RefTo[TestAccount]] =
    runtime
      .append(
        EventDraft.EntityCreated(
          EntityName("testAccount"),
          Map("label" -> label.asJson)
        )
      )
      .map {
        case event: Event.EntityCreated => RefTo[TestAccount](event.ref.value)
        case other => throw new IllegalStateException(s"expected EntityCreated, got $other")
      }

  private def relabelAccount(
      runtime: Runtime[IO, ?, ?, ?],
      accountId: RefTo[TestAccount],
      label: String
  ): IO[Unit] =
    runtime.state.flatMap { state =>
      TypedDb.detached[Any](state).view[TestAccount].find(accountId) match
        case Some(account) => runtime.append(account.update(_.copy(label = label)).draft).void
        case None => IO.raiseError(new IllegalStateException(s"missing account ${accountId.value}"))
    }

  private val causalActor = RefTo[User]("019e2188-aaaa-7000-8000-effectactor")

  private def causalUser: User =
    User(
      id = causalActor,
      createdAt = Instant.ofEpochMilli(1L),
      updatedAt = Instant.ofEpochMilli(1L),
      email = Email.unsafe("effect-actor@example.com"),
      isActive = true,
      scopes = PermissionScopes(Set.empty)
    )

  private def rawEnvelope(id: String, at: Long): EventEnvelope =
    EventEnvelope(EventId(id), Instant.ofEpochMilli(at), TxnId(s"txn-$id"))

  private def appendActorStateChange(path: java.nio.file.Path, event: Event): IO[Unit] =
    EventStore.open(path).use(_.append(List(event)).void)

  private def enqueueActorEffect(
      runtime: Runtime[IO, ?, ?, ?]
  ): IO[(RefTo[TrackedEffect], RefTo[TrackedJob])] =
    runtime
      .appendInternalWithDrafts(
        builders = Nil,
        drafts = List(
          EffectRequested.toDraft(
            TestEffectRequested(RefTo[TestAccount]("actor-effect-account"), "actor-owned")
          )
        ),
        principal = JobPrincipal.Actor(Some(causalActor))
      )
      .flatMap { events =>
        val effectId = events.collectFirst { case e: Event.EffectRequested =>
          e.trackedEffectId
        }.get
        val jobId = events.collectFirst { case e: Event.JobRequested => e.trackedJobId }.get
        IO.pure((effectId, jobId))
      }

  private def actorEffectHandler: ProgrammableHandler =
    new ProgrammableHandler(List(Right(Nil)))

  test("effect-job boot reconstruction preserves actor and bounded-system principals"):
    def reconstructed(principal: JobPrincipal): IO[JobPrincipal] =
      for
        opts <- freshOpts
        handler = new ProgrammableHandler(List(Right(Nil)))
        request = TestEffectRequested(RefTo[TestAccount]("acc-repair"), "repair")
        event = Event.EffectRequested(
          EventEnvelope(
            EventId(s"effect-${principal.hashCode}"),
            t = Instant.ofEpochMilli(100L),
            txn = TxnId(s"txn-${principal.hashCode}")
          ),
          trackedEffectId = RefTo[TrackedEffect](s"te-${principal.hashCode}"),
          effectType = summon[EffectRequestedMeta[TestEffectRequested]].effectType,
          deliveryMode = EffectDeliveryMode.ProviderIdempotent,
          providerIdempotencyKey = Some(s"te-${principal.hashCode}"),
          payload = summon[EffectRequestedMeta[TestEffectRequested]].encoder(request),
          context = summon[EffectRequestedMeta[TestEffectRequested]].extractContext(request),
          principal = principal
        )
        _ <- EventStore.open(opts.dbPath).use(_.append(List(event)).void)
        repaired <- Runtime
          .create(opts.copy(effectHandlers = List(handler)))
          .use(_.state.map(_.trackedJobs.all.head.principal))
      yield repaired

    val actor = JobPrincipal.Actor(Some(RefTo[User]("actor-repair")))
    val system = JobPrincipal.System(
      AsyncWriteScope(
        entities = Set(EntityName("testAccount")),
        effects = Set("TestEffectRequested")
      )
    )
    for
      repairedActor <- reconstructed(actor)
      repairedSystem <- reconstructed(system)
    yield
      assertEquals(repairedActor, actor)
      assertEquals(repairedSystem, system)

  test("materialized effect persists prepared input before its sole provider attempt"):
    for
      base <- freshOpts
      handler = new MaterializedTestHandler(() =>
        Preparation.Ready(PreparedTestEffect("prepared-once"))
      )
      opts = base.copy(effectHandlers = List(handler))
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(
            runtime,
            Map("MaterializedTestEffectRequested" -> handler),
            clockIo
          )
          _ <- appendPublicEffect(runtime, MaterializedTestEffectRequested("request"))
          dispatched <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          assert(dispatched.isDefined)
          assertEquals(handler.prepareCount.get(), 1)
          assertEquals(handler.executeCount.get(), 1)
          val effect = soleTrackedEffect(state)
          assert(effect.preparedPayload.nonEmpty)
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          val materialized = events.collectFirst { case event: Event.EffectMaterialized =>
            event
          }.get
          val claimEvents = events.filter(_.envelope.txn == materialized.envelope.txn)
          assert(claimEvents.exists(_.isInstanceOf[Event.JobAttempted]))
          assert(claimEvents.exists(_.isInstanceOf[Event.EffectAttempted]))
      }
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(
            runtime,
            Map("MaterializedTestEffectRequested" -> handler),
            clockIo
          )
          afterRestart <- worker.tick
        yield
          assertEquals(afterRestart, None)
          assertEquals(handler.prepareCount.get(), 1)
          assertEquals(handler.executeCount.get(), 1)
      }
    yield ()

  test("preparation skip, failure, and throw settle effect and carrier atomically"):
    val invalidDraft = EventDraft.EntityCreated(EntityName("ghost"), Map.empty)

    def runScenario(
        preparation: () => Preparation[PreparedTestEffect, TestRefusal],
        skippedDrafts: List[EventDraft],
        failureDrafts: List[EventDraft],
        expectedEffectEvent: Event => Boolean,
        expectedJobEvent: Event => Boolean
    ): IO[Unit] =
      for
        base <- freshOpts
        handler = new MaterializedTestHandler(preparation, skippedDrafts, failureDrafts)
        opts = base.copy(effectHandlers = List(handler))
        _ <- Runtime.create(opts).use { runtime =>
          for
            (_, clockIo) <- fakeClock
            worker = effectJobWorker(
              runtime,
              Map("MaterializedTestEffectRequested" -> handler),
              clockIo
            )
            _ <- appendPublicEffect(runtime, MaterializedTestEffectRequested("request"))
            dispatched <- worker.tick
            events <- EventStore.readAll(opts.dbPath)
            state <- runtime.state
          yield
            assert(dispatched.isDefined)
            assertEquals(handler.executeCount.get(), 0)
            assert(!state.contains(EntityName("ghost")))
            val effectTerminal = events.find(expectedEffectEvent).get
            val transaction = events.filter(_.envelope.txn == effectTerminal.envelope.txn)
            assert(transaction.exists(expectedJobEvent))
        }
      yield ()

    runScenario(
      () => Preparation.Skip("obsolete"),
      skippedDrafts = List(invalidDraft),
      failureDrafts = Nil,
      expectedEffectEvent = _.isInstanceOf[Event.EffectSkipped],
      expectedJobEvent = _.isInstanceOf[Event.JobSucceeded]
    ) *> runScenario(
      () => Preparation.Fail(TestRefusal.Refused("cannot prepare")),
      skippedDrafts = Nil,
      failureDrafts = List(invalidDraft),
      expectedEffectEvent = _.isInstanceOf[Event.EffectDispatchFailed],
      expectedJobEvent = _.isInstanceOf[Event.JobFailed]
    ) *> runScenario(
      () => throw new IllegalStateException("prepare exploded"),
      skippedDrafts = Nil,
      failureDrafts = Nil,
      expectedEffectEvent = _.isInstanceOf[Event.EffectDispatchFailed],
      expectedJobEvent = _.isInstanceOf[Event.JobFailed]
    )

  test("provider-idempotent recovery never lets a current guard skip an ambiguous call"):
    for
      base <- freshOpts
      handler = new GuardedHandler(_ => CurrentGuard.Skip("current state changed"))
      opts = base.copy(effectHandlers = List(handler))
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          emitted <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-guard"), "sent"))
          )
          effectId = emitted.asInstanceOf[Event.EffectRequested].trackedEffectId
          state0 <- runtime.state
          carrier = state0.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          expiredAt = clockRef.get()
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(
                carrier.id,
                1,
                Some("crashed-worker"),
                Instant.ofEpochMilli(expiredAt - 1L),
                Some(Instant.ofEpochMilli(expiredAt))
              ),
              EventDraft.EffectAttempted(
                effectId,
                1,
                carrier.id,
                1,
                Instant.ofEpochMilli(expiredAt - 1L)
              )
            ),
            principal = carrier.principal
          )
          worker = effectJobWorker(
            runtime,
            Map("TestEffectRequested" -> handler),
            clockIo
          )
          dispatched <- worker.tick
          state <- runtime.state
        yield
          assertEquals(dispatched, Some(carrier.id))
          assertEquals(handler.guardCount.get(), 0)
          assertEquals(handler.executeCount.get(), 1)
          val effect = soleTrackedEffect(state)
          assert(effect.attempts.head.outcome.exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown]))
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
      }
    yield ()

  test("materialized recovery reuses persisted JSON without running prepare again"):
    for
      base <- freshOpts
      handler = new MaterializedTestHandler(() =>
        Preparation.Ready(PreparedTestEffect("must-not-reprepare"))
      )
      opts = base.copy(effectHandlers = List(handler))
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          emitted <- runtime.append(
            EffectRequested.toDraft(MaterializedTestEffectRequested("request"))
          )
          effectId = emitted.asInstanceOf[Event.EffectRequested].trackedEffectId
          state0 <- runtime.state
          carrier = state0.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          codec = summon[EffectRequestedMeta[MaterializedTestEffectRequested]].preparedCodec.get
          prepared = PreparedTestEffect("persisted-authoritative")
          preparedJson = codec.encode(prepared)
          expiredAt = clockRef.get()
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(
                carrier.id,
                1,
                Some("crashed-worker"),
                Instant.ofEpochMilli(expiredAt - 1L),
                Some(Instant.ofEpochMilli(expiredAt))
              ),
              EventDraft.EffectMaterialized(
                effectId,
                preparedJson,
                codec.version,
                codec.schemaFingerprint,
                AsyncPayloadFingerprint(preparedJson),
                Instant.ofEpochMilli(expiredAt - 1L)
              ),
              EventDraft.EffectAttempted(
                effectId,
                1,
                carrier.id,
                1,
                Instant.ofEpochMilli(expiredAt - 1L)
              )
            ),
            principal = carrier.principal
          )
          worker = effectJobWorker(
            runtime,
            Map("MaterializedTestEffectRequested" -> handler),
            clockIo
          )
          dispatched <- worker.tick
          state <- runtime.state
        yield
          assertEquals(dispatched, Some(carrier.id))
          assertEquals(handler.prepareCount.get(), 0)
          assertEquals(handler.executeCount.get(), 1)
          assertEquals(handler.executedPrepared.peek(), prepared)
          val effect = soleTrackedEffect(state)
          assertEquals(effect.preparedPayload, Some(preparedJson))
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
      }
    yield ()

  test("writer rejects skipping an effect after any unknown provider outcome"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          emitted <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-unknown"), "sent"))
          )
          effectId = emitted.asInstanceOf[Event.EffectRequested].trackedEffectId
          state0 <- runtime.state
          carrier = state0.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(
                carrier.id,
                1,
                Some("worker"),
                Instant.ofEpochMilli(10L),
                Some(Instant.ofEpochMilli(20L))
              ),
              EventDraft.EffectAttempted(effectId, 1, carrier.id, 1, Instant.ofEpochMilli(10L))
            ),
            principal = carrier.principal
          )
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobFailed(
                carrier.id,
                1,
                "unknown",
                Instant.ofEpochMilli(15L),
                Some(Instant.ofEpochMilli(30L))
              ),
              EventDraft.EffectAttemptFailed(
                effectId,
                1,
                "unknown",
                Instant.ofEpochMilli(15L),
                Some(Instant.ofEpochMilli(30L)),
                outcomeUnknown = true
              )
            ),
            principal = JobPrincipal.unprivilegedSystem
          )
          rejected <- interceptIO[CommandRejectedError](
            runtime.appendInternalWithDrafts(
              builders = Nil,
              drafts = List(
                EventDraft.EffectSkipped(effectId, "state changed", Instant.ofEpochMilli(16L))
              ),
              principal = JobPrincipal.unprivilegedSystem
            )
          )
        yield assert(rejected.getMessage.contains("unknown outcome"), rejected.getMessage)
      }
    yield ()

  test("writer rejects a materialized effect attempt before prepared JSON exists"):
    for
      base <- freshOpts
      handler = new MaterializedTestHandler(() => Preparation.Ready(PreparedTestEffect("prepared")))
      opts = base.copy(effectHandlers = List(handler))
      _ <- Runtime.create(opts).use { runtime =>
        for
          emitted <- runtime.append(
            EffectRequested.toDraft(MaterializedTestEffectRequested("request"))
          )
          effectId = emitted.asInstanceOf[Event.EffectRequested].trackedEffectId
          state0 <- runtime.state
          carrier = state0.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          rejected <- interceptIO[CommandRejectedError](
            runtime.appendInternalWithDrafts(
              builders = Nil,
              drafts = List(
                EventDraft.JobAttempted(
                  carrier.id,
                  1,
                  Some("worker"),
                  Instant.ofEpochMilli(10L),
                  Some(Instant.ofEpochMilli(20L))
                ),
                EventDraft.EffectAttempted(effectId, 1, carrier.id, 1, Instant.ofEpochMilli(10L))
              ),
              principal = carrier.principal
            )
          )
        yield assert(rejected.getMessage.contains("before its payload is persisted"))
      }
    yield ()

  test("deleted causal actor settles a queued effect once and boot never recreates carriers"):
    for
      base <- freshOpts
      handler = actorEffectHandler
      opts = base.copy(effectHandlers = List(handler))
      _ <- seedMember(opts.dbPath, causalUser)
      ids <- Runtime.create(opts).use(enqueueActorEffect)
      (effectId, jobId) = ids
      membership <- EventStore.readAll(opts.dbPath).map { events =>
        val definitions =
          SystemEntities.merged(opts.entities).map(entity => entity.name -> entity).toMap
        given TypedDb[Any] = TypedDb.detached[Any](Projection.projectAll(events, definitions))
        AppMembership.of(causalActor).getOrElse(fail("missing actor membership"))
      }
      _ <- appendActorStateChange(
        opts.dbPath,
        Event.EntityDeleted(
          rawEnvelope("delete-effect-actor-membership", 2L),
          MarcelEntity.of[AppMembership].name,
          membership.id.toRef,
          Version(1)
        )
      )
      _ <- appendActorStateChange(
        opts.dbPath,
        Event.EntityDeleted(
          rawEnvelope("delete-effect-actor", 2L),
          User.marcelEntity.entityDef.name,
          causalActor.toRef,
          Version(1)
        )
      )
      _ <- Runtime.create(opts).use { runtime =>
        val worker = effectJobWorker(
          runtime,
          Map("TestEffectRequested" -> handler),
          IO.pure(Instant.ofEpochMilli(Long.MaxValue / 2L))
        )
        for
          dispatched <- worker.tick
          state <- runtime.state
        yield
          assertEquals(dispatched, Some(jobId))
          val effect = soleTrackedEffect(state)
          assertEquals(effect.id, effectId)
          effect.status match
            case EffectStatus.Failed(reason, _, _) => assert(reason.contains("ASYNC_ACTOR_DELETED"))
            case other => fail(s"expected Failed, got $other")
          assertEquals(effect.attempts, Nil, "pre-provider rejection must not invent an attempt")
          assertEquals(handler.callCount.get(), 0)
          assertEquals(
            handler.terminalFailures.size(),
            0,
            "authority failure cannot run app compensation"
          )
          assert(
            state.trackedJobs.all
              .find(_.id == jobId)
              .exists(_.status.isInstanceOf[JobStatus.Failed])
          )
      }
      settlementEvents <- EventStore.readAll(opts.dbPath)
      dispatchFailure = settlementEvents
        .collectFirst { case event: Event.EffectDispatchFailed =>
          event
        }
        .getOrElse(fail("missing EffectDispatchFailed"))
      _ = assert(
        settlementEvents.exists {
          case event: Event.JobFailed => event.envelope.txn == dispatchFailure.envelope.txn
          case _ => false
        },
        "job and effect must settle in the same transaction"
      )
      jobCountAfterSettlement <- EventStore
        .readAll(opts.dbPath)
        .map(_.count(_.isInstanceOf[Event.JobRequested]))
      _ <- Runtime.create(opts).use { runtime =>
        runtime.state.map { state =>
          assert(soleTrackedEffect(state).status.isInstanceOf[EffectStatus.Failed])
          assertEquals(state.trackedJobs.all.size, jobCountAfterSettlement)
        }
      }
      _ <- Runtime.create(opts).use { runtime =>
        runtime.state.map { state =>
          assert(soleTrackedEffect(state).status.isInstanceOf[EffectStatus.Failed])
          assertEquals(state.trackedJobs.all.size, jobCountAfterSettlement)
        }
      }
      finalJobCount <- EventStore
        .readAll(opts.dbPath)
        .map(_.count(_.isInstanceOf[Event.JobRequested]))
    yield assertEquals(finalJobCount, jobCountAfterSettlement)

  test("inactive causal actor settles a queued effect before provider invocation"):
    for
      base <- freshOpts
      handler = actorEffectHandler
      opts = base.copy(effectHandlers = List(handler))
      _ <- seedMember(opts.dbPath, causalUser)
      ids <- Runtime.create(opts).use(enqueueActorEffect)
      (effectId, jobId) = ids
      _ <- appendActorStateChange(
        opts.dbPath,
        Event.FieldUpdated(
          rawEnvelope("disable-effect-actor", 2L),
          User.marcelEntity.entityDef.name,
          causalActor.toRef,
          Map("isActive" -> false.asJson),
          Version(1)
        )
      )
      _ <- Runtime.create(opts).use { runtime =>
        val worker = effectJobWorker(
          runtime,
          Map("TestEffectRequested" -> handler),
          IO.pure(Instant.ofEpochMilli(Long.MaxValue / 2L))
        )
        worker.tick *> runtime.state.map { state =>
          val effect = soleTrackedEffect(state)
          assertEquals(effect.id, effectId)
          effect.status match
            case EffectStatus.Failed(reason, _, _) =>
              assert(reason.contains("ASYNC_ACTOR_INACTIVE"))
            case other => fail(s"expected Failed, got $other")
          assertEquals(effect.attempts, Nil)
          assertEquals(handler.callCount.get(), 0)
          assert(
            state.trackedJobs.all
              .find(_.id == jobId)
              .exists(_.status.isInstanceOf[JobStatus.Failed])
          )
        }
      }
    yield ()

  test("actor deactivated after precheck is fenced before tracked-effect provider invocation"):
    for
      base <- freshOpts
      handler = actorEffectHandler
      opts = base.copy(effectHandlers = List(handler))
      _ <- seedMember(opts.dbPath, causalUser)
      ids <- Runtime.create(opts).use { runtime =>
        for
          ids <- enqueueActorEffect(runtime)
          hooks = JobWorker.Hooks.noop.copy(
            afterActorPrecheck = runtime
              .invoke(
                DeactivateCausalActorHandler,
                DeactivateCausalActorCommand(causalActor),
                clientReqId = ClientReqId("deactivate-at-effect-claim")
              )
              .void
          )
          worker = effectJobWorker(
            runtime,
            Map("TestEffectRequested" -> handler),
            IO.pure(Instant.ofEpochMilli(Long.MaxValue / 2L)),
            hooks
          )
          dispatched <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
          (effectId, jobId) = ids
          effect = soleTrackedEffect(state)
          job = state.trackedJobs.all.find(_.id == jobId).get
          dispatchFailure = events
            .collectFirst { case event: Event.EffectDispatchFailed => event }
            .getOrElse(fail("missing EffectDispatchFailed"))
        yield
          assertEquals(dispatched, Some(jobId))
          assertEquals(effect.id, effectId)
          effect.status match
            case EffectStatus.Failed(reason, _, _) =>
              assert(reason.contains("ASYNC_ACTOR_INACTIVE"))
            case other => fail(s"expected Failed, got $other")
          assertEquals(effect.attempts, Nil, "the provider boundary must remain unopened")
          assertEquals(handler.callCount.get(), 0, "the effect handler/provider must not run")
          job.status match
            case JobStatus.Failed(message, _) => assert(message.contains("ASYNC_ACTOR_INACTIVE"))
            case other => fail(s"expected job Failed, got $other")
          assert(
            events.exists {
              case event: Event.JobFailed => event.envelope.txn == dispatchFailure.envelope.txn
              case _ => false
            },
            "job and tracked effect must settle in the same transaction"
          )
          ids
      }
      (effectId, jobId) = ids
      requestedJobs <- EventStore
        .readAll(opts.dbPath)
        .map(_.count(_.isInstanceOf[Event.JobRequested]))
      _ <- Runtime.create(opts).use { runtime =>
        runtime.state.map { state =>
          assertEquals(soleTrackedEffect(state).id, effectId)
          assert(soleTrackedEffect(state).status.isInstanceOf[EffectStatus.Failed])
          assert(
            state.trackedJobs.all
              .find(_.id == jobId)
              .exists(_.status.isInstanceOf[JobStatus.Failed])
          )
          assertEquals(state.trackedJobs.all.size, requestedJobs)
          assertEquals(handler.callCount.get(), 0, "replay must not invoke the provider")
        }
      }
    yield ()

  test("invalid causal actor parks a prior open provider attempt for reconciliation"):
    for
      base <- freshOpts
      handler = actorEffectHandler
      opts = base.copy(effectHandlers = List(handler))
      _ <- seedMember(opts.dbPath, causalUser)
      opened <- Runtime.create(opts).use { runtime =>
        for
          ids <- enqueueActorEffect(runtime)
          (effectId, jobId) = ids
          now <- IO.realTime.map(_.toMillis)
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(
                jobId,
                1,
                Some("crashed-worker"),
                Instant.ofEpochMilli(now),
                Some(Instant.ofEpochMilli(now + 1L))
              ),
              EventDraft.EffectAttempted(effectId, 1, jobId, 1, Instant.ofEpochMilli(now))
            ),
            principal = JobPrincipal.Actor(Some(causalActor))
          )
        yield (effectId, jobId, now)
      }
      (effectId, jobId, openedAt) = opened
      _ <- appendActorStateChange(
        opts.dbPath,
        Event.FieldUpdated(
          rawEnvelope("disable-effect-actor-open", openedAt + 2L),
          User.marcelEntity.entityDef.name,
          causalActor.toRef,
          Map("isActive" -> false.asJson),
          Version(1)
        )
      )
      _ <- Runtime.create(opts).use { runtime =>
        val worker = effectJobWorker(
          runtime,
          Map("TestEffectRequested" -> handler),
          IO.pure(Instant.ofEpochMilli(openedAt + 1000L))
        )
        for
          dispatched <- worker.tick
          state <- runtime.state
        yield
          assertEquals(dispatched, Some(jobId))
          val effect = soleTrackedEffect(state)
          assertEquals(effect.id, effectId)
          effect.status match
            case EffectStatus.NeedsManualReconciliation(parkReason, reason, _) =>
              assertEquals(
                parkReason,
                ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer)
              )
              assert(reason.contains("ASYNC_ACTOR_INACTIVE"))
            case other => fail(s"expected NeedsManualReconciliation, got $other")
          assertEquals(effect.attempts.size, 1)
          assert(
            effect.attempts.head.outcome.exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown])
          )
          assertEquals(handler.callCount.get(), 0)
      }
      jobsAfter <- EventStore.readAll(opts.dbPath).map(_.count(_.isInstanceOf[Event.JobRequested]))
      _ <- Runtime
        .create(opts)
        .use(_.state.map(state => assertEquals(state.trackedJobs.all.size, jobsAfter)))
      _ <- Runtime
        .create(opts)
        .use(_.state.map(state => assertEquals(state.trackedJobs.all.size, jobsAfter)))
    yield ()

  test("invalid causal actor parks an effect whose last provider outcome is unknown"):
    for
      base <- freshOpts
      handler = actorEffectHandler
      opts = base.copy(effectHandlers = List(handler))
      _ <- seedMember(opts.dbPath, causalUser)
      retrying <- Runtime.create(opts).use { runtime =>
        for
          ids <- enqueueActorEffect(runtime)
          (effectId, jobId) = ids
          now <- IO.realTime.map(_.toMillis)
          at = Instant.ofEpochMilli(now)
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(jobId, 1, Some("worker-1"), at, Some(at.plusMillis(1L))),
              EventDraft.EffectAttempted(effectId, 1, jobId, 1, at),
              EventDraft.EffectAttemptFailed(effectId, 1, "no answer", at, Some(at), true),
              EventDraft.JobFailed(jobId, 1, "no answer", at, Some(at))
            ),
            principal = JobPrincipal.Actor(Some(causalActor))
          )
        yield (effectId, jobId, now)
      }
      (effectId, jobId, retriedAt) = retrying
      _ <- appendActorStateChange(
        opts.dbPath,
        Event.FieldUpdated(
          rawEnvelope("disable-effect-actor-unknown", retriedAt + 2L),
          User.marcelEntity.entityDef.name,
          causalActor.toRef,
          Map("isActive" -> false.asJson),
          Version(1)
        )
      )
      _ <- Runtime.create(opts).use { runtime =>
        val worker = effectJobWorker(
          runtime,
          Map("TestEffectRequested" -> handler),
          IO.pure(Instant.ofEpochMilli(retriedAt + 1000L))
        )
        for
          dispatched <- worker.tick
          state <- runtime.state
        yield
          assertEquals(dispatched, Some(jobId))
          val effect = soleTrackedEffect(state)
          assertEquals(effect.id, effectId)
          effect.status match
            case EffectStatus.NeedsManualReconciliation(parkReason, reason, _) =>
              assertEquals(
                parkReason,
                ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer)
              )
              assert(reason.contains("ASYNC_ACTOR_INACTIVE"), reason)
            case other => fail(s"expected NeedsManualReconciliation, got $other")
          assertEquals(effect.execution, ExecutionLink.Idle)
          assertEquals(effect.attempts.size, 1)
          assertEquals(handler.callCount.get(), 0)
          assert(
            state.trackedJobs.all.find(_.id == jobId).exists(_.status.isTerminal),
            state.trackedJobs.all.toString
          )
      }
    yield ()

  test(
    "append rejects a raw effect draft whose mode disagrees with registered metadata atomically"
  ):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val bad = EventDraft.EffectRequested(
          effectType = "TestEffectRequested",
          payload = io.circe.Json.obj(),
          context = Nil,
          deliveryMode = EffectDeliveryMode.AtMostOnce
        )
        for
          error <- interceptIO[CommandRejectedError](runtime.append(bad))
          state <- runtime.state
        yield
          assert(error.errors.exists(OperationError.code(_) == "EFFECT_DELIVERY_MODE_MISMATCH"))
          assertEquals(state.getOrElse(EntityName("trackedEffect"), Map.empty).size, 0)
      }
    yield ()

  test("append scans nested scheduled effect drafts against the registered mode"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val bad = EventDraft.DelayedEmissionAfter(
          drafts = List(
            EventDraft.EffectRequested(
              effectType = "AtMostEffectRequested",
              payload = io.circe.Json.obj(),
              context = Nil,
              deliveryMode = EffectDeliveryMode.ProviderIdempotent
            )
          ),
          delayMs = 1000L
        )
        for
          error <- interceptIO[CommandRejectedError](runtime.append(bad))
          state <- runtime.state
        yield
          assert(error.errors.exists(OperationError.code(_) == "EFFECT_DELIVERY_MODE_MISMATCH"))
          assertEquals(state.getOrElse(EntityName("trackedEffect"), Map.empty).size, 0)
          assertEquals(state.getOrElse(EntityName("trackedJob"), Map.empty).size, 0)
      }
    yield ()

  test("app-cron reconciliation rejects an effect delivery-mode mismatch"):
    for
      opts <- freshOpts
      bad = EventDraft.EffectRequested(
        effectType = "AtMostEffectRequested",
        payload = io.circe.Json.obj(),
        context = Nil,
        deliveryMode = EffectDeliveryMode.ProviderIdempotent
      )
      result <- Runtime
        .create(
          opts.copy(
            crons = List(AppCron.every(1.minute, key = "bad-effect-mode")(bad))
          )
        )
        .use(_ => IO.unit)
        .attempt
    yield result match
      case Left(error) =>
        assert(error.getMessage.contains("declares AtMostOnce"), error.getMessage)
        assert(error.getMessage.contains("requested ProviderIdempotent"), error.getMessage)
      case Right(_) => fail("expected app-cron reconciliation to reject the mode mismatch")

  // Happy path

  test("happy path: queued → tick dispatches → status=Sent with 1 succeeded attempt"):
    for
      opts <- freshOpts
      result <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil)))
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          accountRef = RefTo[TestAccount]("acc-1")
          // Emit the effect request via the EventDraft path.
          req = TestEffectRequested(accountRef, "hi")
          _ <- appendPublicEffect(runtime, req)
          dispatched <- worker.tick
          state <- runtime.state
        yield
          assert(dispatched.isDefined, "worker should have dispatched")
          val te = soleTrackedEffect(state)
          assertEquals(te.effectType, "TestEffectRequested")
          te.status match
            case _: EffectStatus.Sent => ()
            case s => fail(s"expected Sent, got $s")
          assertEquals(te.attempts.size, 1)
          assertEquals(te.attempts.head.attemptNumber, 1)
          te.attempts.head.outcome match
            case Some(_: AttemptOutcome.Succeeded) => ()
            case o => fail(s"expected Succeeded outcome, got $o")
          assertEquals(handler.callCount.get(), 1)
      }
    yield result

  test("an AtMostOnce handler survives its own lease heartbeat without a false read conflict"):
    val started = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val handler = new BlockingAtMostSuccessHandler(started, release)
    def awaitRenewal(runtime: Runtime[IO, ?, ?, ?], remaining: Int): IO[Unit] =
      runtime.state.flatMap { state =>
        val renewed = state.trackedJobs.all
          .find(_.jobType == EffectExecution.jobType)
          .flatMap(_.attempts.lastOption)
          .exists(attempt => attempt.leaseUntil.exists(_ > attempt.startedAt.plusMillis(150L)))
        if renewed then IO.unit
        else if remaining <= 0 then
          IO.raiseError(new IllegalStateException("effect carrier lease was not renewed"))
        else IO.sleep(20.millis) *> awaitRenewal(runtime, remaining - 1)
      }

    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val worker = new JobWorker[Unit](
          runtime,
          Map(
            BuiltInJobTypes.EffectExecution ->
              new EffectExecutionJobHandler[Unit](
                EffectHandlerRegistry(List(handler), FrameworkEffects.none),
                marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
              )
          ),
          ports = (),
          leaseMs = 150L,
          heartbeatEveryMs = 20L
        )
        for
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(RefTo[TestAccount]("acc-heartbeat"), "slow")
            )
          )
          fiber <- worker.tick.start
          didStart <- IO.blocking(started.await(2L, TimeUnit.SECONDS))
          _ = assert(didStart, "effect handler did not start")
          _ <- awaitRenewal(runtime, remaining = 100)
          _ <- IO(release.countDown())
          _ <- fiber.joinWithNever
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          val effect = soleTrackedEffect(state)
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          assertEquals(effect.localCompletionFailure, None)
          assertEquals(handler.callCount.get(), 1)
          assert(events.exists(_.isInstanceOf[Event.JobLeaseRenewed]))
          assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 0)
      }
    yield ()

  test("an effect's guard reads a pending commit once it is confirmed, and its claim holds"):
    val handler = new GuardedHandler(db =>
      if db.view[TestAccount].all.exists(_.label == "ready") then CurrentGuard.Proceed
      else CurrentGuard.Skip("the account is not ready")
    )
    for
      shipper <- HeldShipper.create
      opts <- freshOpts
      outcome <- Runtime.create(shipper.holding(opts)).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          account <- createAccount(runtime, "new")
          _ <- appendPublicEffect(runtime, TestEffectRequested(account, "welcome"))
          _ <- shipper.pend(relabelAccount(runtime, account, "ready"))
          ticking <- worker.tickOutcome.start
          _ <- shipper.awaitQueued
          _ <- shipper.release
          outcome <- ticking.joinWithNever
        yield outcome
      }
    yield
      assert(outcome.isInstanceOf[JobWorker.TickOutcome.Ran], outcome.toString)
      assertEquals(handler.guardCount.get(), 1)
      assertEquals(handler.executeCount.get(), 1)

  test("an at-most-once effect whose lease ends while it waits is still sent, once"):
    val handler = new BlockingAtMostSuccessHandler(new CountDownLatch(0), new CountDownLatch(0))
    for
      shipper <- HeldShipper.create
      opts <- freshOpts
      _ <- Runtime.create(shipper.holding(opts)).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorker(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            clockIo,
            JobWorker.Hooks.noop
              .copy(beforeHandlerSnapshot = shipper.pend(createAccount(runtime, "pending")).void)
          )
          _ <- appendPublicEffect(runtime, AtMostEffectRequested(RefTo("acc-1"), "once"))
          ticking <- worker.tick.start
          _ <- shipper.awaitQueued
          _ <- IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L))
          _ <- shipper.release
          _ <- ticking.joinWithNever
          effect <- runtime.state.map(soleTrackedEffect)
          next <- worker.tick
        yield
          assert(effect.status.isSent, effect.status.toString)
          assertEquals(next, None)
          assertEquals(handler.callCount.get(), 1)
      }
    yield ()

  test("success events: handler-emitted AppEvent is committed with effect/job success"):
    for
      base <- freshOpts
      opts = base.copy(eventHandlers =
        List(new NoopEventHandler[TestEffectCompleted]("noop_completed"))
      )
      _ <- Runtime.create(opts).use { runtime =>
        val accountRef = RefTo[TestAccount]("acc-success-event")
        val handler = new ProgrammableHandler(
          List(Right(List(TestEffectCompleted(accountRef, "sent").produced)))
        )
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- appendPublicEffect(runtime, TestEffectRequested(accountRef, "x"))
          _ <- worker.tick
          events <- EventStore.readAll(opts.dbPath)
        yield
          val produced = events.collect { case event: Event.AppEventProduced => event }
          assertEquals(produced.map(_.eventType), List("TestEffectCompleted"))
          val resultTxn = produced.head.envelope.txn
          val resultTxnEvents = events.filter(_.envelope.txn == resultTxn)
          assertEquals(carrierClosings(resultTxnEvents), 1)
          assert(resultTxnEvents.exists(_.isInstanceOf[Event.EffectAttemptSucceeded]))
      }
    yield ()

  test(
    "provider success survives rejected local completion without retry or failure compensation"
  ):
    for
      opts <- freshOpts
      handler = new ProgrammableHandler(
        List(
          Right(
            List(
              TestEffectCompleted(RefTo[TestAccount]("acc-local-reject"), "provider-sent").produced
            )
          )
        ),
        retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L),
        onTerminal = (req, failure) =>
          List(TestEffectRejected(req.account, TestRefusal.describe(failure)).produced)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- appendPublicEffect(
            runtime,
            TestEffectRequested(RefTo[TestAccount]("acc-local-reject"), "send")
          )
          dispatched <- worker.tick
          again <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
          incidents = runtime.incidents.since(0L)._2
        yield
          assert(dispatched.isDefined)
          assertEquals(again, None)
          assertEquals(handler.callCount.get(), 1)
          assertEquals(handler.terminalFailures.size(), 0)
          val effect = soleTrackedEffect(state)
          val sentAt = effect.status match
            case EffectStatus.Sent(at) => at
            case other => fail(s"expected Sent, got $other")
          assertEquals(
            effect.attempts.map(_.outcome),
            List(Some(AttemptOutcome.Succeeded(sentAt)))
          )
          assert(
            effect.localCompletionFailure.exists(_.reason.contains("APP_EVENT_UNHANDLED")),
            effect.localCompletionFailure.toString
          )
          val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          assert(carrier.status.isInstanceOf[JobStatus.Succeeded], carrier.status.toString)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.AppEventProduced]), 0)
          val rejection = events.collectFirst { case event: Event.EffectLocalCompletionRejected =>
            event
          }.get
          val settlement = events.filter(_.envelope.txn == rejection.envelope.txn)
          assertEquals(settlement.size, 2)
          assertEquals(carrierClosings(settlement), 1)
          assert(settlement.exists(_.isInstanceOf[Event.EffectAttemptSucceeded]))
          assert(settlement.exists(_.isInstanceOf[Event.EffectLocalCompletionRejected]))
          assertEquals(incidents.map(_.kind), List("defect", "effect-local-completion"))
      }
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          afterRestart <- worker.tick
          state <- runtime.state
        yield
          assertEquals(afterRestart, None)
          assertEquals(handler.callCount.get(), 1)
          assert(soleTrackedEffect(state).status.isInstanceOf[EffectStatus.Sent])
      }
    yield ()

  private def accountLabel(state: RawDb, accountId: RefTo[TestAccount]): Option[String] =
    TypedDb.detached[Any](state).view[TestAccount].find(accountId).map(_.label)

  private def stampingScenario[E <: EffectRequested[TestRefusal]](
      handler: EffectHandler[?, ReadSetEffects, ?, ?],
      request: RefTo[TestAccount] => E,
      concurrentWrite: (Runtime[IO, ?, ?, ReadSetEffects], RefTo[TestAccount], Int) => IO[Unit]
  )(using EffectRequestedMeta[E]): IO[(RefTo[TestAccount], RawDb, List[Event], List[String])] =
    val provider = new RecordingReadSetProvider
    val ports = ReadSetEffects(provider)
    for
      opts <- registeredReadSetOpts(ports, handler)
      settled <- Runtime.create(opts).use { runtime =>
        for
          accountId <- createAccount(runtime, "before")
          hookCalls = new AtomicInteger(0)
          (_, clockIo) <- fakeClock
          hooks = JobWorker.Hooks.noop.copy(
            beforeOutcomeAppend =
              IO.defer(concurrentWrite(runtime, accountId, hookCalls.incrementAndGet()))
          )
          worker = registeredReadSetWorker(runtime, ports, handler, clockIo, hooks)
          _ <- appendPublicEffect(runtime, request(accountId))
          dispatched <- worker.tick
          again <- worker.tick
          state <- runtime.state.map(rowsInMemory)
          events <- EventStore.readAll(opts.dbPath)
        yield
          assert(dispatched.isDefined)
          assertEquals(again, None)
          (accountId, state, events)
      }
      afterRestart <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          dispatched <- registeredReadSetWorker(runtime, ports, handler, clockIo).tick
        yield dispatched
      }
    yield
      assertEquals(afterRestart, None)
      (settled._1, settled._2, settled._3, provider.sentLabels)

  private def relabelOnce(
      runtime: Runtime[IO, ?, ?, ReadSetEffects],
      accountId: RefTo[TestAccount],
      call: Int
  ): IO[Unit] =
    if call == 1 then relabelAccount(runtime, accountId, "after") else IO.unit

  private def assertSettledCleanly(state: RawDb, events: List[Event]): EffectStatus =
    val effect = soleTrackedEffect(state)
    assertEquals(effect.localCompletionFailure, None)
    assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 0)
    effect.status

  test("a provider-idempotent completion that conflicts is recomputed without refiring"):
    val handler = new StampingHandler[TestEffectRequested](_.account)
    stampingScenario(handler, TestEffectRequested(_, "send"), relabelOnce).map {
      case (accountId, state, events, sent) =>
        assertEquals(sent, List(accountId.value), "the provider must run exactly once")
        assertEquals(handler.executions.get(), 1)
        assertEquals(handler.localRuns.get(), 2)
        assertEquals(accountLabel(state, accountId), Some("after|sent"))
        assert(assertSettledCleanly(state, events).isInstanceOf[EffectStatus.Sent])
        assertEquals(carrierClosings(events), 1)
        assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
    }

  test("a materialized completion that conflicts is recomputed without refiring"):
    val handler = new MaterializedStampingHandler
    stampingScenario(handler, MaterializedStampRequested(_), relabelOnce).map {
      case (accountId, state, events, sent) =>
        assertEquals(sent, List(accountId.value), "the provider must run exactly once")
        assertEquals(handler.executions.get(), 1)
        assertEquals(handler.localRuns.get(), 2)
        assertEquals(accountLabel(state, accountId), Some("after|sent"))
        assert(assertSettledCleanly(state, events).isInstanceOf[EffectStatus.Sent])
        assertEquals(carrierClosings(events), 1)
    }

  test("an at-most-once completion that conflicts is recomputed without refiring"):
    val handler = new StampingHandler[AtMostEffectRequested](_.account)
    stampingScenario(handler, AtMostEffectRequested(_, "send"), relabelOnce).map {
      case (accountId, state, events, sent) =>
        assertEquals(sent, List(accountId.value), "the provider must run exactly once")
        assertEquals(handler.executions.get(), 1)
        assertEquals(handler.localRuns.get(), 2)
        assertEquals(accountLabel(state, accountId), Some("after|sent"))
        assert(assertSettledCleanly(state, events).isInstanceOf[EffectStatus.Sent])
    }

  test("a completion that conflicts every optimistic round commits in the locked round"):
    val handler = new StampingHandler[TestEffectRequested](_.account)
    stampingScenario(
      handler,
      TestEffectRequested(_, "send"),
      (runtime, accountId, call) => relabelAccount(runtime, accountId, s"after-$call")
    ).map { case (accountId, state, events, sent) =>
      val lockedRound = Runtime.MaxOptimisticRounds + 1
      assertEquals(sent, List(accountId.value))
      assertEquals(handler.executions.get(), 1)
      assertEquals(handler.localRuns.get(), lockedRound)
      assertEquals(accountLabel(state, accountId), Some(s"after-$lockedRound|sent"))
      assert(assertSettledCleanly(state, events).isInstanceOf[EffectStatus.Sent])
    }

  test("terminal-failure compensation that conflicts is recomputed and applied"):
    val handler = new StampingHandler[TestEffectRequested](
      _.account,
      providerFailure = Some(PortFailure.Known(TestRefusal.Refused("provider refused")))
    )
    stampingScenario(handler, TestEffectRequested(_, "refuse"), relabelOnce).map {
      case (accountId, state, events, sent) =>
        assertEquals(sent, Nil)
        assertEquals(handler.executions.get(), 1)
        assertEquals(handler.localRuns.get(), 2)
        assertEquals(accountLabel(state, accountId), Some("after|refunded"))
        assert(assertSettledCleanly(state, events).isInstanceOf[EffectStatus.Failed])
        assertEquals(carrierClosings(events), 1)
        assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 1)
    }

  test("reconciliation compensation that conflicts is recomputed and applied"):
    val handler = new StampingHandler[AtMostEffectRequested](
      _.account,
      providerFailure = Some(PortFailure.OutcomeUnknown("provider timed out"))
    )
    stampingScenario(handler, AtMostEffectRequested(_, "ambiguous"), relabelOnce).map {
      case (accountId, state, events, sent) =>
        assertEquals(sent, Nil)
        assertEquals(handler.executions.get(), 1)
        assertEquals(handler.localRuns.get(), 2)
        assertEquals(accountLabel(state, accountId), Some("after|reconciling"))
        val status = assertSettledCleanly(state, events)
        assert(status.isInstanceOf[EffectStatus.NeedsManualReconciliation], status.toString)
        assertEquals(events.count(_.isInstanceOf[Event.EffectNeedsManualReconciliation]), 1)
    }

  test("a retryable failure beside a concurrent write schedules its retry cleanly"):
    val handler = new StampingHandler[TestEffectRequested](
      _.account,
      providerFailure = Some(PortFailure.NotSent("provider busy")),
      retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 300_000L)
    )
    stampingScenario(handler, TestEffectRequested(_, "busy"), relabelOnce).map {
      case (accountId, state, events, sent) =>
        assertEquals(sent, Nil)
        assertEquals(handler.executions.get(), 1)
        assertEquals(handler.localRuns.get(), 0)
        assertEquals(accountLabel(state, accountId), Some("after"))
        val status = assertSettledCleanly(state, events)
        assert(status.isInstanceOf[EffectStatus.Retrying], status.toString)
        val retried = events.collect { case failed: Event.JobFailed => failed.retryAt.isDefined }
        assertEquals(retried, List(true))
    }

  test("a writer rejection of a recomputed completion keeps Sent with a repair marker"):
    val handler = new StampingHandler[TestEffectRequested](
      _.account,
      completion = StampedCompletion.RejectedOnRecompute
    )
    stampingScenario(handler, TestEffectRequested(_, "send"), relabelOnce).map {
      case (accountId, state, events, sent) =>
        assertEquals(sent, List(accountId.value))
        assertEquals(handler.executions.get(), 1)
        assertEquals(handler.localRuns.get(), 2)
        assertEquals(accountLabel(state, accountId), Some("after"))
        val effect = soleTrackedEffect(state)
        assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
        assertEquals(
          effect.localCompletionFailure.map(_.reason),
          Some(
            "APP_EVENT_UNHANDLED: app event 'TestEffectCompleted' has no registered " +
              "EventHandler \u2014 it would be persisted and dispatched to nobody; register a " +
              "handler in eventHandlers (no app event handlers are registered)"
          )
        )
        assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 1)
        assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
    }

  private def throwingCompletionSettlesSent[E <: EffectRequested[TestRefusal]](
      request: RefTo[TestAccount] => E,
      account: E => RefTo[TestAccount]
  )(using EffectRequestedMeta[E]): IO[Unit] =
    val handler = new StampingHandler[E](account, completion = StampedCompletion.Throws)
    stampingScenario(handler, request, (_, _, _) => IO.unit).map {
      case (accountId, state, events, sent) =>
        assertEquals(sent, List(accountId.value))
        assertEquals(handler.executions.get(), 1)
        assertEquals(handler.localRuns.get(), 1)
        assertEquals(accountLabel(state, accountId), Some("before"))
        val effect = soleTrackedEffect(state)
        assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
        assertEquals(
          effect.localCompletionFailure.map(_.reason),
          Some(
            "provider succeeded, but its local completion threw: " +
              "IllegalStateException: completion crashed"
          )
        )
        assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 1)
        assertEquals(carrierClosings(events), 1)
        assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
    }

  test("a provider-idempotent completion that throws keeps Sent and never refires"):
    throwingCompletionSettlesSent[TestEffectRequested](TestEffectRequested(_, "send"), _.account)

  test("an at-most-once completion that throws keeps Sent and never refires"):
    throwingCompletionSettlesSent[AtMostEffectRequested](
      AtMostEffectRequested(_, "send"),
      _.account
    )

  test("lease turnover before the locked round settles the late success with its hook"):
    val provider = new RecordingReadSetProvider
    val ports = ReadSetEffects(provider)
    val handler = new StampingHandler[AtMostEffectRequested](_.account)
    for
      opts <- registeredReadSetOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          accountId <- createAccount(runtime, "before")
          (clockRef, clockIo) <- fakeClock
          recoveryWorker = registeredReadSetWorker(runtime, ports, handler, clockIo)
          hookCalls = new AtomicInteger(0)
          worker = registeredReadSetWorker(
            runtime,
            ports,
            handler,
            clockIo,
            JobWorker.Hooks.noop.copy(beforeOutcomeAppend = IO.defer {
              val call = hookCalls.incrementAndGet()
              if call <= Runtime.MaxOptimisticRounds then
                relabelAccount(runtime, accountId, s"after-$call")
              else
                IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L + 1000L)) *>
                  recoveryWorker.tick.void
            })
          )
          _ <- appendPublicEffect(runtime, AtMostEffectRequested(accountId, "send"))
          dispatched <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          assert(dispatched.isDefined)
          assertEquals(hookCalls.get(), Runtime.MaxOptimisticRounds + 2)
          assertEquals(provider.sentLabels, List(accountId.value))
          assertEquals(handler.executions.get(), 1)
          val lastRelabel = s"after-${Runtime.MaxOptimisticRounds}"
          assertEquals(accountLabel(state, accountId), Some(s"$lastRelabel|reconciling|sent"))
          val effect = soleTrackedEffect(state)
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          assertEquals(effect.localCompletionFailure, None)
          val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          val parked = events.collect { case event: Event.EffectNeedsManualReconciliation => event }
          val succeeded = events.collect { case event: Event.EffectAttemptSucceeded => event }
          assertEquals(succeeded.map(_.attemptNumber), List(1))
          assertEquals(
            parked.map(_.carrierClose),
            List(Some(CarrierClose.ProducedBy(CarrierAttempt(carrier.id, 2))))
          )
          assertEquals(
            succeeded.map(_.carrierClose),
            List(Some(CarrierClose.ProducedAfterCarrierEnd(CarrierAttempt(carrier.id, 1))))
          )
          assertEquals(effect.attempts.map(_.carrierAttempt), List(CarrierAttempt(carrier.id, 1)))
      }
      afterRestart <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          dispatched <- registeredReadSetWorker(runtime, ports, handler, clockIo).tick
        yield dispatched
      }
    yield
      assertEquals(afterRestart, None)
      assertEquals(provider.sentLabels.size, 1)

  test("a write to another tracked effect does not conflict with a local completion"):
    val provider = new RecordingReadSetProvider
    val ports = ReadSetEffects(provider)
    val handler = new StampingHandler[TestEffectRequested](_.account)
    val other = RefTo[TestAccount]("other")
    for
      opts <- registeredReadSetOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          accountId <- createAccount(runtime, "before")
          wrote = new java.util.concurrent.atomic.AtomicBoolean(false)
          (_, clockIo) <- fakeClock
          hooks = JobWorker.Hooks.noop.copy(
            beforeOutcomeAppend = IO.defer {
              if wrote.compareAndSet(false, true) then
                appendPublicEffect(runtime, TestEffectRequested(other, "other"))
              else IO.unit
            }
          )
          worker = registeredReadSetWorker(runtime, ports, handler, clockIo, hooks)
          _ <- appendPublicEffect(runtime, TestEffectRequested(accountId, "send"))
          dispatched <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          assert(dispatched.isDefined)
          assert(wrote.get(), "the concurrent tracked-effect write must have happened")
          assertEquals(handler.localRuns.get(), 1, "no conflict round may run")
          assertEquals(accountLabel(state, accountId), Some("before|sent"))
          val stamped = state
            .trackedEffects[TestEffectRequested]
            .all
            .find(_.value.account == accountId)
            .get
          assert(stamped.status.isInstanceOf[EffectStatus.Sent], stamped.status.toString)
          assertEquals(stamped.localCompletionFailure, None)
          assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 0)
      }
    yield ()

  test("a conflicting terminal hook returning no drafts settles without a repair marker"):
    for
      opts <- freshOpts
      handler = new NilReadTerminalHandler
      _ <- Runtime.create(opts).use { runtime =>
        for
          accountId <- createAccount(runtime, "before")
          mutated = new java.util.concurrent.atomic.AtomicBoolean(false)
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(
            runtime,
            Map("TestEffectRequested" -> handler),
            clockIo,
            JobWorker.Hooks.noop.copy(
              beforeOutcomeAppend = IO.defer {
                if mutated.compareAndSet(false, true) then
                  relabelAccount(runtime, accountId, "after")
                else IO.unit
              }
            )
          )
          _ <- appendPublicEffect(runtime, TestEffectRequested(accountId, "reject"))
          _ <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          assert(assertSettledCleanly(state, events).isInstanceOf[EffectStatus.Failed])
          assertEquals(handler.callCount.get(), 1)
          assertEquals(handler.terminalCalls.get(), 2)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 1)
      }
    yield ()

  private def preAppendFailureSettlesFrameworkOnly(
      failingHook: IO[Unit] => JobWorker.Hooks
  ): IO[Unit] =
    for
      opts <- freshOpts
      handler = new ProgrammableHandler(
        List(Right(Nil)),
        retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L),
        onTerminal = (req, failure) =>
          List(TestEffectRejected(req.account, TestRefusal.describe(failure)).produced)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          hooks = failingHook(IO.raiseError(new java.io.IOException("fsync acknowledgement lost")))
          worker = effectJobWorker(
            runtime,
            Map("TestEffectRequested" -> handler),
            clockIo,
            hooks
          )
          _ <- appendPublicEffect(
            runtime,
            TestEffectRequested(RefTo[TestAccount]("acc-unacknowledged"), "send")
          )
          dispatched <- worker.tick
          again <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
          incidents = runtime.incidents.since(0L)._2
        yield
          assert(dispatched.isDefined)
          assertEquals(again, None)
          assertEquals(handler.callCount.get(), 1)
          assertEquals(handler.terminalFailures.size(), 0)

          val effect = soleTrackedEffect(state)
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          assertEquals(effect.localCompletionFailure.map(_.reason), Some(preparationFailed))
          val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          assert(carrier.status.isInstanceOf[JobStatus.Succeeded], carrier.status.toString)

          assertEquals(carrierClosings(events), 1)
          assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptSucceeded]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.AppEventProduced]), 0)
          assertEquals(incidents.map(_.kind), List("effect-local-completion"))
          assertEquals(incidents.map(_.message), List(preparationFailed))
      }
    yield ()

  private val preparationFailed =
    "provider succeeded but local completion preparation failed: " +
      "IOException: fsync acknowledgement lost"

  test("provider success settles framework-only when local preparation fails before append"):
    preAppendFailureSettlesFrameworkOnly(failure =>
      JobWorker.Hooks.noop.copy(beforeKnownProviderSuccessAppend = failure)
    )

  test("provider success settles framework-only when the pre-append hook fails"):
    preAppendFailureSettlesFrameworkOnly(failure =>
      JobWorker.Hooks.noop.copy(beforeOutcomeAppend = failure)
    )

  test("provider success bookkeeping failures settle the correlated effect and never refire"):
    def runScenario(hooks: JobWorker.Hooks, expectedReason: String): IO[Unit] =
      for
        opts <- freshOpts
        handler = new ProgrammableHandler(
          List(Right(Nil)),
          retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L),
          onTerminal = (req, failure) =>
            List(TestEffectRejected(req.account, TestRefusal.describe(failure)).produced)
        )
        _ <- Runtime.create(opts).use { runtime =>
          for
            (_, clockIo) <- fakeClock
            worker = effectJobWorker(
              runtime,
              Map("TestEffectRequested" -> handler),
              clockIo,
              hooks
            )
            _ <- appendPublicEffect(
              runtime,
              TestEffectRequested(RefTo[TestAccount]("acc-bookkeeping"), "send")
            )
            dispatched <- worker.tick
            again <- worker.tick
            state <- runtime.state
            events <- EventStore.readAll(opts.dbPath)
            incidents = runtime.incidents.since(0L)._2
          yield
            assert(dispatched.isDefined)
            assertEquals(again, None)
            assertEquals(handler.callCount.get(), 1)

            val effect = soleTrackedEffect(state)
            assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
            assert(effect.localCompletionFailure.exists(_.reason.contains(expectedReason)))
            val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
            assert(carrier.status.isInstanceOf[JobStatus.Succeeded], carrier.status.toString)

            assertEquals(carrierClosings(events), 1)
            assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
            assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptSucceeded]), 1)
            assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 1)
            assertEquals(events.count(_.isInstanceOf[Event.AppEventProduced]), 0)
            assertEquals(incidents.map(_.kind), List("effect-local-completion"))
            assert(incidents.head.message.contains(expectedReason), incidents.head.message)
        }
        callsBeforeRestart = handler.callCount.get()
        _ <- Runtime.create(opts).use { runtime =>
          for
            (_, clockIo) <- fakeClock
            worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
            afterRestart <- worker.tick
          yield
            assertEquals(afterRestart, None)
            assertEquals(handler.callCount.get(), callsBeforeRestart)
        }
      yield ()

    runScenario(
      JobWorker.Hooks.noop.copy(
        successBookkeepingOverride = Some(
          Left(JobError.Permanent("injected bookkeeping rejection"))
        )
      ),
      "injected bookkeeping rejection"
    ) *> runScenario(
      JobWorker.Hooks.noop.copy(
        beforeSuccessBookkeeping = IO.raiseError(
          new IllegalStateException("injected bookkeeping exception")
        )
      ),
      "injected bookkeeping exception"
    )

  test("lost acknowledgement after durable provider success replays without duplicate"):
    for
      opts <- freshOpts
      handler = new ProgrammableHandler(
        List(Right(Nil)),
        retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L),
        onTerminal = (req, failure) =>
          List(TestEffectRejected(req.account, TestRefusal.describe(failure)).produced)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          hooks = JobWorker.Hooks.noop.copy(
            afterKnownProviderSuccessAppend = IO.raiseError(
              new java.io.IOException("success acknowledgement lost after fsync")
            )
          )
          worker = effectJobWorker(
            runtime,
            Map("TestEffectRequested" -> handler),
            clockIo,
            hooks
          )
          _ <- appendPublicEffect(
            runtime,
            TestEffectRequested(RefTo[TestAccount]("acc-lost-success-ack"), "send")
          )
          dispatched <- worker.tick
          again <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
          incidents = runtime.incidents.since(0L)._2
        yield
          assert(dispatched.isDefined)
          assertEquals(again, None)
          assertEquals(handler.callCount.get(), 1)
          assertEquals(handler.terminalFailures.size(), 0)
          val effect = soleTrackedEffect(state)
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          assert(effect.attempts.head.outcome.exists(_.isInstanceOf[AttemptOutcome.Succeeded]))
          val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          assert(carrier.status.isInstanceOf[JobStatus.Succeeded], carrier.status.toString)
          assertEquals(carrierClosings(events), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptSucceeded]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.AppEventProduced]), 0)
          assertEquals(incidents.map(_.kind), List("effect-local-completion"))
          assert(
            incidents.head.message.contains("post-append acknowledgement hook failed"),
            incidents.head.message
          )
      }
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          afterRestart <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          assertEquals(afterRestart, None)
          assertEquals(handler.callCount.get(), 1)
          assert(soleTrackedEffect(state).status.isInstanceOf[EffectStatus.Sent])
          assertEquals(carrierClosings(events), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptSucceeded]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 0)
      }
    yield ()

  test("actor invalidated after provider success degrades to framework-only settlement"):
    for
      base <- freshOpts
      handler = new ProgrammableHandler(
        List(
          Right(
            List(
              EventDraft.EntityCreated(
                EntityName("testAccount"),
                Map("label" -> "must-not-commit".asJson)
              )
            )
          )
        ),
        retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L),
        onTerminal = (req, failure) =>
          List(TestEffectRejected(req.account, TestRefusal.describe(failure)).produced)
      )
      opts = base.copy(effectHandlers = List(handler))
      _ <- seedMember(opts.dbPath, causalUser)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          hooks = JobWorker.Hooks.noop.copy(
            beforeKnownProviderSuccessAppend = runtime
              .invoke(
                DeactivateCausalActorHandler,
                DeactivateCausalActorCommand(causalActor),
                clientReqId = ClientReqId("deactivate-after-provider-success")
              )
              .void
          )
          worker = effectJobWorker(
            runtime,
            Map("TestEffectRequested" -> handler),
            clockIo,
            hooks
          )
          (effectId, jobId) <- enqueueActorEffect(runtime)
          dispatched <- worker.tick
          again <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          assertEquals(dispatched, Some(jobId))
          assertEquals(again, None)
          assertEquals(handler.callCount.get(), 1)
          assertEquals(handler.terminalFailures.size(), 0)
          assertEquals(
            Users.find(causalActor)(using TypedDb.detached[Any](state)).map(_.isActive),
            Some(false)
          )
          val effect = soleTrackedEffect(state)
          assertEquals(effect.id, effectId)
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          assert(
            effect.localCompletionFailure.exists(_.reason.contains("ASYNC_ACTOR_INACTIVE")),
            effect.localCompletionFailure.toString
          )
          val carrier = state.trackedJobs.all.find(_.id == jobId).get
          assert(carrier.status.isInstanceOf[JobStatus.Succeeded], carrier.status.toString)
          assertEquals(
            state.getOrElse(EntityName("testAccount"), Map.empty).size,
            0,
            "the actor-rejected app completion draft must not commit"
          )
          assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.AppEventProduced]), 0)
          val rejection = events
            .collectFirst { case event: Event.EffectLocalCompletionRejected =>
              event
            }
            .getOrElse(fail("missing EffectLocalCompletionRejected"))
          val settlement = events.filter(_.envelope.txn == rejection.envelope.txn)
          assertEquals(settlement.size, 2)
          assertEquals(carrierClosings(settlement), 1)
          assert(settlement.exists(_.isInstanceOf[Event.EffectAttemptSucceeded]))
      }
    yield ()

  test("expired carrier settles known provider success effect-only and restart never refires"):
    for
      opts <- freshOpts
      fallbackReached <- Deferred[IO, Unit]
      releaseFallback <- Deferred[IO, Unit]
      handler = new ProgrammableHandler(
        List(
          Right(
            List(
              TestEffectCompleted(RefTo[TestAccount]("acc-fenced"), "provider-sent").produced
            )
          )
        )
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          hooks = JobWorker.Hooks.noop.copy(
            beforeKnownProviderSuccessFallback =
              fallbackReached.complete(()).void *> releaseFallback.get
          )
          worker = effectJobWorker(
            runtime,
            Map("TestEffectRequested" -> handler),
            clockIo,
            hooks
          )
          _ <- appendPublicEffect(
            runtime,
            TestEffectRequested(RefTo[TestAccount]("acc-fenced"), "send")
          )
          fiber <- worker.tick.start
          _ <- fallbackReached.get
          carrier <- runtime.state.map(
            _.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          )
          _ <- IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L + 1000L))
          _ <- releaseFallback.complete(())
          _ <- fiber.joinWithNever
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          val settledCarrier = state.trackedJobs.all.find(_.id == carrier.id).get
          assert(settledCarrier.status.isInstanceOf[JobStatus.Succeeded])
          assertEquals(handler.callCount.get(), 1)
          assertEquals(handler.terminalFailures.size(), 0)
          val effect = soleTrackedEffect(state)
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          assert(effect.localCompletionFailure.nonEmpty)
          assertEquals(events.count(_.isInstanceOf[Event.JobSucceeded]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptSucceeded]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 1)
      }
      _ <- Runtime.create(opts).use { runtime =>
        for
          beforeCleanup <- runtime.state
          staleLease = beforeCleanup.trackedJobs.all
            .find(_.jobType == EffectExecution.jobType)
            .flatMap(_.attempts.lastOption.flatMap(_.leaseUntil))
            .get
          (clockRef, clockIo) <- fakeClock
          _ <- IO(clockRef.set(staleLease.toEpochMilli + 1L))
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          afterRestart <- worker.tick
          state <- runtime.state
        yield
          assertEquals(afterRestart, None)
          assertEquals(
            handler.callCount.get(),
            1,
            "known provider success must not be called again"
          )
          assert(soleTrackedEffect(state).status.isInstanceOf[EffectStatus.Sent])
          val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          assert(carrier.status.isInstanceOf[JobStatus.Succeeded], carrier.status.toString)
      }
    yield ()

  test("admin cancellation cannot fence a provider success before settlement"):
    for
      opts <- freshOpts
      providerReturned <- Deferred[IO, Unit]
      releaseSettlement <- Deferred[IO, Unit]
      handler = new ProgrammableHandler(List(Right(Nil)))
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          hooks = JobWorker.Hooks.noop.copy(
            beforeKnownProviderSuccessAppend =
              providerReturned.complete(()).void *> releaseSettlement.get
          )
          worker = effectJobWorker(
            runtime,
            Map("TestEffectRequested" -> handler),
            clockIo,
            hooks
          )
          _ <- appendPublicEffect(
            runtime,
            TestEffectRequested(RefTo[TestAccount]("acc-admin-fenced"), "send")
          )
          fiber <- worker.tick.start
          _ <- providerReturned.get
          carrier <- runtime.state.map(
            _.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          )
          cancelResult <- MarcelServer.cancelAdminJob(
            runtime,
            carrier.id.value,
            RefTo[User]("studio"),
            carrier.updatedAt.plusMillis(1L)
          )
          _ <- releaseSettlement.complete(())
          _ <- fiber.joinWithNever
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          assertEquals(
            cancelResult,
            MarcelServer.AdminJobCancellation.EffectJobProtected
          )
          val effect = soleTrackedEffect(state)
          val settledCarrier = state.trackedJobs.all.find(_.id == carrier.id).get
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          assert(settledCarrier.status.isInstanceOf[JobStatus.Succeeded])
          assertEquals(handler.callCount.get(), 1)
          assertEquals(events.count(_.isInstanceOf[Event.JobCancelled]), 0)
          assertEquals(carrierClosings(events), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptSucceeded]), 1)
      }
    yield ()

  test("forbidden local completion preserves known provider success"):
    for
      base <- freshOpts
      opts = base.copy(writePolicy = WriteRules.unsafe[Any, Unit]())
      handler = new ProgrammableHandler(
        List(
          Right(
            List(
              EventDraft.EntityCreated(
                EntityName("testAccount"),
                Map("label" -> io.circe.Json.fromString("must-be-authorized"))
              )
            )
          )
        ),
        onTerminal = (req, failure) =>
          List(TestEffectRejected(req.account, TestRefusal.describe(failure)).produced)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- appendPublicEffect(
            runtime,
            TestEffectRequested(RefTo[TestAccount]("acc-forbidden"), "send")
          )
          _ <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          val effect = soleTrackedEffect(state)
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          assert(
            effect.localCompletionFailure.exists(_.reason.contains("WRITE_RULE_MISSING")),
            effect.localCompletionFailure.toString
          )
          assertEquals(handler.callCount.get(), 1)
          assertEquals(handler.terminalFailures.size(), 0)
          assertEquals(events.count(_.isInstanceOf[Event.EntityCreated]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 0)
      }
    yield ()

  // Permanent failure

  test("permanent error: tick dispatches → status=Failed (terminal), retryPolicy ignored"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(
          List(Left(PortFailure.Known(TestRefusal.Refused("user does not exist")))),
          retryPolicy = RetryPolicy.exponential(maxAttempts = 5) // would normally retry
        )
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-1"), "x"))
          )
          _ <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          te.status match
            case EffectStatus.Failed(reason, _, knownError) =>
              assertEquals(reason, "Refused(user does not exist)")
              val refusal: TestRefusal = TestRefusal.Refused("user does not exist")
              assertEquals(knownError, Some(refusal.asJson))
            case s => fail(s"expected Failed, got $s")
          assertEquals(te.attempts.size, 1)
      }
    yield ()

  test("permanent failure: onTerminalFailure events are committed with the failure outcome"):
    for
      base <- freshOpts
      opts = base.copy(eventHandlers =
        List(new NoopEventHandler[TestEffectRejected]("noop_rejected"))
      )
      _ <- Runtime.create(opts).use { runtime =>
        val accountRef = RefTo[TestAccount]("acc-failure-event")
        val handler = new ProgrammableHandler(
          List(Left(PortFailure.Known(TestRefusal.Refused("stripe rejected cancellation")))),
          retryPolicy = RetryPolicy.exponential(maxAttempts = 5),
          onTerminal = (req, failure) =>
            List(TestEffectRejected(req.account, TestRefusal.describe(failure)).produced)
        )
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- appendPublicEffect(runtime, TestEffectRequested(accountRef, "x"))
          _ <- worker.tick
          events <- EventStore.readAll(opts.dbPath)
        yield
          val produced = events.collect { case event: Event.AppEventProduced => event }
          assertEquals(produced.map(_.eventType), List("TestEffectRejected"))
          val resultTxn = produced.head.envelope.txn
          val resultTxnEvents = events.filter(_.envelope.txn == resultTxn)
          assertEquals(carrierClosings(resultTxnEvents), 1)
          assert(resultTxnEvents.exists(_.isInstanceOf[Event.EffectAttemptFailed]))
          val failure = handler.terminalFailures.peek()
          assert(failure != null, "onTerminalFailure should have been called")
          assertEquals(
            failure,
            TerminalFailure.Known(TestRefusal.Refused("stripe rejected cancellation"))(1)
          )
      }
    yield ()

  test("a known provider error is final, persisted, and read back typed after replay"):
    val declined = TestRefusal.Refused("card declined")
    val handler = new ProgrammableHandler(
      List(Left(PortFailure.Known(declined))),
      retryPolicy = RetryPolicy.exponential(maxAttempts = 5)
    )
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-1"), "x"))
          )
          _ <- worker.tick
        yield ()
      }
      events <- EventStore.readAll(opts.dbPath)
      replayed <- Runtime.create(opts).use(_.state.map(rowsInMemory))
    yield
      assertEquals(handler.callCount.get(), 1, "a known error is never retried")
      assertEquals(
        handler.terminalFailures.toArray.toList,
        List(TerminalFailure.Known(declined)(1))
      )
      assertEquals(
        events.collect { case failed: Event.EffectAttemptFailed => failed.knownError },
        List(Some(declined.asJson))
      )
      val record = replayed.trackedEffects[TestEffectRequested].failed match
        case List(record) => record
        case other => fail(s"expected one failed effect, got $other")
      assertEquals(record.knownError, Some(declined))
      assertEquals(
        record.attempts.flatMap(_.outcome).collect { case failed: AttemptOutcome.FailedAttempt =>
          failed.knownError
        },
        List(Some(declined.asJson))
      )

  test("a preparation skip hands onSkipped the skipped row's context without a provider call"):
    val handler = new MaterializedTestHandler(() => Preparation.Skip("obsolete"))
    for
      base <- freshOpts
      opts = base.copy(effectHandlers = List(handler))
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(
            runtime,
            Map("MaterializedTestEffectRequested" -> handler),
            clockIo
          )
          _ <- appendPublicEffect(runtime, MaterializedTestEffectRequested("request"))
          _ <- worker.tick
        yield ()
      }
      events <- EventStore.readAll(opts.dbPath)
    yield
      val effectId = soleEmittedEffectId(events)
      assertEquals(handler.executeCount.get(), 0)
      assertEquals(
        contextsOf(handler.skippedContexts),
        List((effectId, 1, soleCarrierStartedAt(events)))
      )
      assertEquals(contextsOf(handler.terminalFailureContexts), Nil)
      assertEquals(
        events.collect { case skipped: Event.EffectSkipped =>
          (skipped.trackedEffectId, skipped.reason)
        },
        List((effectId, "obsolete"))
      )

  test("a known preparation error is persisted on the dispatch failure and read back typed"):
    val unavailable = TestRefusal.Refused("slot no longer offered")
    val handler = new MaterializedTestHandler(() => Preparation.Fail(unavailable))
    for
      base <- freshOpts
      opts = base.copy(effectHandlers = List(handler))
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(
            runtime,
            Map("MaterializedTestEffectRequested" -> handler),
            clockIo
          )
          _ <- appendPublicEffect(runtime, MaterializedTestEffectRequested("request"))
          _ <- worker.tick
        yield ()
      }
      events <- EventStore.readAll(opts.dbPath)
      replayed <- Runtime.create(opts).use(_.state.map(rowsInMemory))
    yield
      assertEquals(
        handler.terminalFailures.toArray.toList,
        List(TerminalFailure.Known(unavailable)(0))
      )
      val effectId = soleEmittedEffectId(events)
      assertEquals(
        events.collect { case failed: Event.EffectDispatchFailed =>
          (failed.trackedEffectId, failed.knownError)
        },
        List((effectId, Some(unavailable.asJson)))
      )
      assertEquals(
        contextsOf(handler.terminalFailureContexts),
        List((effectId, 1, soleCarrierStartedAt(events)))
      )
      assertEquals(contextsOf(handler.skippedContexts), Nil)
      assertEquals(
        replayed.trackedEffects[MaterializedTestEffectRequested].failed.map(_.knownError),
        List(Some(unavailable))
      )

  // Retryable failure with scheduled retry

  test("retryable failure schedules a retry (status=Retrying) when attempts remain"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(
          List(Left(PortFailure.NotSent("timeout"))),
          retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 5000L)
        )
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-1"), "x"))
          )
          now <- clockIo
          _ <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          te.status match
            case EffectStatus.Retrying(retryAt) =>
              assert(
                retryAt >= now.plusMillis(5000L),
                s"expected retryAt at least ${now.plusMillis(5000L)}, got $retryAt"
              )
            case s => fail(s"expected Retrying, got $s")
          assertEquals(te.attempts.size, 1)
          assert(
            handler.terminalFailures.isEmpty,
            "onTerminalFailure must NOT run while a retry is scheduled"
          )
      }
    yield ()

  // Retry exhaustion

  test("retry chain: N failing attempts → exhausted → status=Failed, compensation committed"):
    for
      base <- freshOpts
      opts = base.copy(eventHandlers =
        List(new NoopEventHandler[TestEffectRejected]("noop_rejected"))
      )
      _ <- Runtime.create(opts).use { runtime =>
        // 3 retryable failures, then policy with maxAttempts=3 (no successful follow-up needed).
        // Exhaustion is the path where NO app error value carries events — compensation must
        // come from onTerminalFailure or the requesting flow's in-flight state strands forever.
        val accountRef = RefTo[TestAccount]("acc-exhausted")
        val handler = new ProgrammableHandler(
          outcomes = List(
            Left(PortFailure.NotSent("fail-1")),
            Left(PortFailure.NotSent("fail-2")),
            Left(PortFailure.NotSent("fail-3"))
          ),
          retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L),
          onTerminal = (req, failure) =>
            List(TestEffectRejected(req.account, TestRefusal.describe(failure)).produced)
        )
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- appendPublicEffect(runtime, TestEffectRequested(accountRef, "x"))
          // Tick three times — each tick advances the clock so retryAt windows always open.
          _ <- worker.tick
          _ <- IO.delay(clockRef.addAndGet(10000L))
          _ <- worker.tick
          _ <- IO.delay(clockRef.addAndGet(10000L))
          _ <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          val te = soleTrackedEffect(state)
          te.status match
            case EffectStatus.Failed(reason, _, _) =>
              assertEquals(reason, "fail-3", "terminal reason is the last attempt's error")
            case s => fail(s"expected Failed (exhausted), got $s")
          assertEquals(te.attempts.size, 3)
          assertEquals(handler.callCount.get(), 3)
          // Hook ran exactly once, on the exhausting attempt, with the exhaustion shape.
          assertEquals(handler.terminalFailures.size, 1)
          val failure = handler.terminalFailures.peek()
          assertEquals(failure, TerminalFailure.RetriesExhausted("fail-3")(3))
          assertEquals(failure.attempts, 3)
          val hookCtx = handler.terminalContexts.peek()
          assertEquals((hookCtx.trackedEffectId, hookCtx.attemptNumber), (te.id, 3))
          // Compensation committed atomically with the terminal failure outcome.
          val produced = events.collect { case event: Event.AppEventProduced => event }
          assertEquals(produced.map(_.eventType), List("TestEffectRejected"))
          val resultTxn = produced.head.envelope.txn
          val resultTxnEvents = events.filter(_.envelope.txn == resultTxn)
          assert(resultTxnEvents.exists(_.isInstanceOf[Event.EffectAttemptFailed]))
      }
    yield ()

  test("effect failure bookkeeping rejection or throw still closes the provider attempt"):
    def verify(label: String, hooks: JobWorker.Hooks): IO[Unit] =
      for
        opts <- freshOpts
        _ <- Runtime.create(opts).use { runtime =>
          val handler = new ProgrammableHandler(
            List(Left(PortFailure.Known(TestRefusal.Refused(s"declined-$label"))))
          )
          for
            (_, clockIo) <- fakeClock
            worker = effectJobWorker(
              runtime,
              Map("TestEffectRequested" -> handler),
              clockIo,
              hooks
            )
            _ <- runtime.append(
              EffectRequested.toDraft(
                TestEffectRequested(RefTo[TestAccount](s"acc-$label"), label)
              )
            )
            _ <- worker.tick
            state <- runtime.state
            events <- EventStore.readAll(opts.dbPath)
            incidents = runtime.incidents.since(0L)._2
          yield
            val effect = soleTrackedEffect(state)
            assert(effect.status.isInstanceOf[EffectStatus.Failed], effect.status.toString)
            assert(
              effect.localCompletionFailure.exists(_.reason.contains("failure bookkeeping")),
              effect.localCompletionFailure.toString
            )
            assertEquals(carrierClosings(events), 1)
            assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 1)
            assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 1)
            assertEquals(incidents.map(_.kind), List("job", "effect-local-completion"))
        }
      yield ()

    verify(
      "rejected",
      JobWorker.Hooks.noop.copy(
        failureBookkeepingOverride = Some(JobError.Permanent("bookkeeping rejected"))
      )
    ) *> verify(
      "threw",
      JobWorker.Hooks.noop.copy(
        beforeFailureBookkeeping = IO.raiseError(new IllegalStateException("bookkeeping threw"))
      )
    )

  test("throwing onTerminalFailure drops compensation but still writes EffectAttemptFailed"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(
          List(Left(PortFailure.Known(TestRefusal.Refused("declined")))),
          onTerminal = (_, _) => throw new IllegalStateException("hook bug")
        )
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-1"), "x"))
          )
          _ <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
          incidents = runtime.incidents.since(0L)._2
        yield
          val te = soleTrackedEffect(state)
          te.status match
            case EffectStatus.Failed(reason, _, _) => assertEquals(reason, "Refused(declined)")
            case s => fail(s"expected Failed despite hook throw, got $s")
          assertEquals(te.attempts.size, 1)
          assert(te.localCompletionFailure.exists(_.reason.contains("hook bug")))
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 1)
          assertEquals(incidents.map(_.kind), List("job", "effect-local-completion"))
      }
    yield ()

  test("reconciliation hook rejection parks the effect and records local repair"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(
          List(Left(PortFailure.KeyConflict("manual provider check")))
        )
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(
            runtime,
            Map("TestEffectRequested" -> handler),
            clockIo,
            JobWorker.Hooks.noop.copy(
              terminalBookkeepingOverride = Some(
                Left(JobError.Permanent("reconciliation hook rejected"))
              )
            )
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              TestEffectRequested(RefTo[TestAccount]("acc-reconciliation-hook"), "check")
            )
          )
          _ <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
          incidents = runtime.incidents.since(0L)._2
        yield
          val effect = soleTrackedEffect(state)
          assert(
            effect.status.isInstanceOf[EffectStatus.NeedsManualReconciliation],
            effect.status.toString
          )
          assert(effect.localCompletionFailure.exists(_.reason.contains("hook rejected")))
          assertEquals(events.count(_.isInstanceOf[Event.EffectNeedsManualReconciliation]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 1)
          assertEquals(incidents.map(_.kind), List("job", "effect-local-completion"))
      }
    yield ()

  test("invalid compensation draft: degraded batch keeps EffectAttemptFailed → status=Failed"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        // The hook returns a draft the writer rejects at append time (unknown entity). The
        // worker must degrade to the operational batch — losing EffectAttemptFailed would
        // strand the TrackedEffect row in Attempting, the exact class of bug the hook exists
        // to prevent.
        val handler = new ProgrammableHandler(
          List(Left(PortFailure.Known(TestRefusal.Refused("declined")))),
          onTerminal = (_, _) => List(EventDraft.EntityCreated(EntityName("ghost"), Map.empty))
        )
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-1"), "x"))
          )
          _ <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
          incidents = runtime.incidents.since(0L)._2
        yield
          val te = soleTrackedEffect(state)
          te.status match
            case EffectStatus.Failed(reason, _, _) => assertEquals(reason, "Refused(declined)")
            case s => fail(s"expected Failed despite invalid compensation, got $s")
          assertEquals(te.attempts.size, 1)
          assert(te.localCompletionFailure.nonEmpty)
          assertEquals(
            TypedDb
              .detached[Any](state)
              .trackedEffects[TestEffectRequested]
              .localCompletionFailures
              .size,
            1
          )
          assert(
            !state.contains(EntityName("ghost")),
            "invalid compensation draft must not have been committed"
          )
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 1)
          assertEquals(incidents.map(_.kind), List("job"))
      }
    yield ()

  // Retry then success

  test("retryable then success: attempts grow, terminal Sent on the last"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(
          outcomes = List(Left(PortFailure.NotSent("blip")), Right(Nil)),
          retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)
        )
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-1"), "x"))
          )
          _ <- worker.tick
          _ <- IO.delay(clockRef.addAndGet(10000L))
          _ <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          te.status match
            case _: EffectStatus.Sent => ()
            case s => fail(s"expected Sent, got $s")
          assertEquals(te.attempts.size, 2)
          te.attempts.head.outcome match
            case Some(_: AttemptOutcome.FailedAttempt) => ()
            case o => fail(s"first attempt should be FailedAttempt, got $o")
          te.attempts(1).outcome match
            case Some(_: AttemptOutcome.Succeeded) => ()
            case o => fail(s"second attempt should be Succeeded, got $o")
      }
    yield ()

  // Ambiguous outcomes: the retry gate

  test("at-most-once ambiguous outcome parks in NeedsManualReconciliation without retry"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new AtMostAmbiguousHandler
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("AtMostEffectRequested" -> handler), clockIo)
          _ <- runtime.append(
            EffectRequested.toDraft(AtMostEffectRequested(RefTo[TestAccount]("acc-1"), "x"))
          )
          _ <- worker.tick
          redispatched <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          te.status match
            case EffectStatus.NeedsManualReconciliation(parkReason, reason, _) =>
              assertEquals(parkReason, ManualParkReason.Unconsultable(ParkCause.NoAnswer))
              assert(
                reason.contains("automatic retry is forbidden"),
                s"reason should explain the at-most-once park, got: $reason"
              )
              assert(
                reason.contains("response timeout after send"),
                s"reason should carry the transport message, got: $reason"
              )
            case s => fail(s"expected NeedsManualReconciliation, got $s")
          assertEquals(te.attempts.size, 1)
          assert(te.attempts.head.outcome.exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown]))
          assertEquals(redispatched, None, "parked work must not be selected again")
          assertEquals(handler.callCount.get(), 1, "must NOT have been re-dispatched")
          assertEquals(handler.capabilityKeys.peek(), None)
          assertEquals(handler.contextKeys.peek(), None)
          assertEquals(handler.reconciliationRequirements.size, 1)
          assertEquals(
            handler.reconciliationRequirements.peek().deliveryMode,
            EffectDeliveryMode.AtMostOnce
          )
          val hookCtx = handler.reconciliationContexts.peek()
          assertEquals((hookCtx.trackedEffectId, hookCtx.attemptNumber), (te.id, 1))
      }
    yield ()

  test("provider-idempotent ambiguous outcome retries with the persisted key"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(
          List(Left(PortFailure.OutcomeUnknown("response timeout after send"))),
          retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 5000L)
        )
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-1"), "x"))
          )
          _ <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          te.status match
            case _: EffectStatus.Retrying => ()
            case s => fail(s"expected Retrying (provider deduplication makes re-fire safe), got $s")
          assert(
            handler.terminalFailures.isEmpty,
            "onTerminalFailure must NOT run while a retry is scheduled"
          )
      }
    yield ()

  test("provider-idempotent ambiguous chain exhausts into NeedsManualReconciliation"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        // Every attempt is keyed-ambiguous (e.g. response timeout with the key delivered).
        // Re-firing was safe (deduped), but nothing ever CONFIRMED — on exhaustion the
        // outcome is still unknown, and compensation must not read it as a clean failure.
        val handler = new ProgrammableHandler(
          outcomes = List(
            Left(PortFailure.OutcomeUnknown("timeout-1")),
            Left(PortFailure.OutcomeUnknown("timeout-2"))
          ),
          retryPolicy = RetryPolicy.fixed(maxAttempts = 2, delayMs = 0L)
        )
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-1"), "x"))
          )
          _ <- worker.tick
          _ <- IO.delay(clockRef.addAndGet(10000L))
          _ <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          te.status match
            case _: EffectStatus.NeedsManualReconciliation => ()
            case s => fail(s"expected NeedsManualReconciliation (exhausted), got $s")
          assertEquals(handler.callCount.get(), 2)
          assertEquals(handler.terminalFailures.size, 0)
          assertEquals(handler.reconciliationRequirements.size, 1)
          assertEquals(
            handler.reconciliationRequirements.peek().deliveryMode,
            EffectDeliveryMode.ProviderIdempotent
          )
      }
    yield ()

  private final case class TwoTicks(afterFirst: TrackedEffect, afterSecond: TrackedEffect)

  private def runTwoTicks[E <: EffectRequested[TestRefusal]](
      request: E,
      handler: EffectHandler[Any, Unit, E, TestRefusal]
  )(using meta: EffectRequestedMeta[E]): IO[TwoTicks] =
    freshOpts.flatMap(opts =>
      Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map(meta.effectType -> handler), clockIo)
          _ <- runtime.append(EffectRequested.toDraft(request))
          _ <- worker.tick
          afterFirst <- runtime.state
          _ = clockRef.addAndGet(10000L)
          _ <- worker.tick
          afterSecond <- runtime.state
        yield TwoTicks(soleTrackedEffect(afterFirst), soleTrackedEffect(afterSecond))
      }
    )

  private val firstAccountRequest = TestEffectRequested(RefTo[TestAccount]("acc-1"), "x")

  private def unknownThenNotSent(
      onReconciliation: (TestEffectRequested, ReconciliationRequired) => List[EventDraft] =
        (_, _) => Nil
  ): ProgrammableHandler =
    new ProgrammableHandler(
      outcomes = List(
        Left(PortFailure.OutcomeUnknown("timeout-1")),
        Left(PortFailure.NotSent("refused-2"))
      ),
      retryPolicy = RetryPolicy.fixed(maxAttempts = 2, delayMs = 0L),
      onReconciliation = onReconciliation
    )

  private val exhaustedAfterUnknownReason =
    "an earlier attempt's provider outcome is unknown and retries ran out; last error: refused-2"

  private def assertUnknownThenFailedAttempt(effect: TrackedEffect): Unit =
    effect.attempts.map(_.outcome) match
      case List(
            Some(_: AttemptOutcome.OutcomeUnknown),
            Some(AttemptOutcome.FailedAttempt("refused-2", None, _, None))
          ) =>
        ()
      case other => fail(s"expected an unknown attempt, then a failed one, got $other")

  private def assertParkedAfterExhaustion(effect: TrackedEffect): Unit =
    effect.status match
      case EffectStatus.NeedsManualReconciliation(parkReason, `exhaustedAfterUnknownReason`, _) =>
        assertEquals(
          parkReason,
          ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer)
        )
      case other => fail(s"expected NeedsManualReconciliation, got $other")
    assertUnknownThenFailedAttempt(effect)

  test("an unknown outcome followed by not-sent attempts exhausts into NeedsManualReconciliation"):
    val handler = unknownThenNotSent()
    runTwoTicks(firstAccountRequest, handler).map { ticks =>
      assertParkedAfterExhaustion(ticks.afterSecond)
      assertEquals(ticks.afterSecond.localCompletionFailure, None)
      assertEquals(handler.callCount.get(), 2)
      assertEquals(handler.terminalFailures.size, 0)
      assertEquals(
        handler.reconciliationRequirements.toArray(Array.empty[ReconciliationRequired]).toList,
        List(
          ReconciliationRequired(
            ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer),
            exhaustedAfterUnknownReason,
            2,
            EffectDeliveryMode.ProviderIdempotent
          )
        )
      )
    }

  test("an exhausted effect parks with a repair marker when its reconciliation hook throws"):
    val handler =
      unknownThenNotSent(onReconciliation = (_, _) => throw new IllegalStateException("hook boom"))
    runTwoTicks(firstAccountRequest, handler).map { ticks =>
      assertParkedAfterExhaustion(ticks.afterSecond)
      assert(
        ticks.afterSecond.localCompletionFailure.exists(_.reason.contains("hook boom")),
        ticks.afterSecond.localCompletionFailure.toString
      )
    }

  test("an exhausted effect whose carrier lease expired parks only once a claim is live"):
    for
      opts <- freshOpts
      isSecondTick = new AtomicBoolean(false)
      outcomeReached <- Deferred[IO, Unit]
      releaseOutcome <- Deferred[IO, Unit]
      handler = unknownThenNotSent()
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorker(
            runtime,
            Map("TestEffectRequested" -> handler),
            clockIo,
            JobWorker.Hooks.noop.copy(
              beforeOutcomeAppend = IO(isSecondTick.get()).flatMap(isArmed =>
                if isArmed then outcomeReached.complete(()).void *> releaseOutcome.get
                else IO.unit
              )
            )
          )
          _ <- runtime.append(EffectRequested.toDraft(firstAccountRequest))
          _ <- worker.tick
          _ = clockRef.addAndGet(10000L)
          _ = isSecondTick.set(true)
          fiber <- worker.tick.start
          _ <- outcomeReached.get
          _ <- IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L + 1000L))
          _ <- releaseOutcome.complete(())
          _ <- fiber.joinWithNever
          expired <- runtime.state
          _ <- IO(clockRef.set(staleLeaseOf(expired).toEpochMilli + 1L))
          _ <- effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo).tick
          state <- runtime.state
        yield
          assertEquals(soleTrackedEffect(expired).status, EffectStatus.Attempting)
          val effect = soleTrackedEffect(state)
          assert(effect.status.isParkedForReconciliation, effect.status.toString)
          assertEquals(effect.localCompletionFailure, None)
      }
    yield ()

  private val declined = TestRefusal.Refused("declined")

  private def unknownThenKnown(attemptsWithoutProviderCall: Set[Int]): ProgrammableHandler =
    new ProgrammableHandler(
      outcomes = List(
        Left(PortFailure.OutcomeUnknown("timeout-1")),
        Left(PortFailure.Known(declined))
      ),
      retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L),
      attemptsWithoutProviderCall = attemptsWithoutProviderCall
    )

  private def assertUnknownThenDeclinedAttempt(effect: TrackedEffect): Unit =
    effect.attempts.map(_.outcome) match
      case List(
            Some(
              AttemptOutcome.OutcomeUnknown(
                "provider outcome unknown; retry uses the persisted idempotency key: timeout-1",
                _,
                _,
                _
              )
            ),
            Some(AttemptOutcome.FailedAttempt("Refused(declined)", None, _, Some(knownError)))
          ) =>
        assertEquals(knownError.as[TestRefusal], Right(declined))
      case other => fail(s"expected an unknown attempt, then a declined one, got $other")

  test("an unknown outcome followed by the keyed provider's known error ends Failed with it"):
    val handler = unknownThenKnown(attemptsWithoutProviderCall = Set.empty)
    runTwoTicks(firstAccountRequest, handler).map { ticks =>
      ticks.afterSecond.status match
        case EffectStatus.Failed("Refused(declined)", _, Some(knownError)) =>
          assertEquals(knownError.as[TestRefusal], Right(declined))
        case other => fail(s"expected Failed with the known error, got $other")
      assertUnknownThenDeclinedAttempt(ticks.afterSecond)
      assertEquals(
        handler.terminalFailures.toArray(Array.empty[TerminalFailure[TestRefusal]]).toList,
        List(TerminalFailure.Known(declined)(2))
      )
      assertEquals(handler.reconciliationRequirements.size, 0)
    }

  test("an unknown outcome followed by a known error without the provider call parks"):
    val handler = unknownThenKnown(attemptsWithoutProviderCall = Set(2))
    val reason = "an earlier attempt's provider outcome is unknown and the last attempt has " +
      "no Known answer from the keyed provider call; last error: Refused(declined)"
    runTwoTicks(firstAccountRequest, handler).map { ticks =>
      ticks.afterSecond.status match
        case EffectStatus.NeedsManualReconciliation(parkReason, `reason`, _) =>
          assertEquals(
            parkReason,
            ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer)
          )
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertUnknownThenDeclinedAttempt(ticks.afterSecond)
      assertEquals(ticks.afterSecond.localCompletionFailure, None)
      assertEquals(handler.terminalFailures.size, 0)
      assertEquals(
        handler.reconciliationRequirements.toArray(Array.empty[ReconciliationRequired]).toList,
        List(
          ReconciliationRequired(
            ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer),
            reason,
            2,
            EffectDeliveryMode.ProviderIdempotent
          )
        )
      )
    }

  private final case class RefiredRun(parkedState: RawDb, settledState: RawDb):
    def parked: TrackedEffect = soleTrackedEffect(parkedState)
    def settled: TrackedEffect = soleTrackedEffect(settledState)

  private def refire(
      runtime: Runtime[IO, ?, ?, Unit],
      effect: TrackedEffect,
      refiredAt: Instant
  ): IO[Unit] =
    runtime
      .appendInternalWithDrafts(
        builders = List(
          envelope =>
            Event.EffectReconciliationResolved(
              eventEnvelope = envelope,
              trackedEffectId = effect.id,
              resolution = EffectReconciliationResolution.Refire,
              explanation = "the provider confirms nothing was sent",
              resolvedBy = FrameworkPrincipal.SupervisorAdmin,
              resolvedAt = refiredAt
            ),
          envelope =>
            Event.JobRequested(
              eventEnvelope = envelope,
              trackedJobId = RefTo[TrackedJob](envelope.id.value),
              jobType = EffectExecution.jobType,
              payload = EffectExecution(effect.id).asJson,
              context = effect.context,
              runAt = refiredAt,
              groupKey = effect.context.headOption.map(_.value).getOrElse(""),
              priority = 0,
              principal = effect.principal,
              dataMode = PersistedAsyncDataMode.BuiltInJob
            )
        ),
        drafts = Nil,
        principal = effect.principal
      )
      .void

  // Assumes a two-attempt retry policy on both sides of the refire.
  private def parkRefireAndRun[E <: EffectRequested[TestRefusal]](
      request: E,
      handler: EffectHandler[Any, Unit, E, TestRefusal],
      entities: List[EntityDef[?]] = Nil,
      seed: List[EventDraft] = Nil
  )(using meta: EffectRequestedMeta[E]): IO[RefiredRun] =
    freshOpts.flatMap(options =>
      Runtime
        .create(
          options.copy(entities = options.entities ++ entities, effectHandlers = List(handler))
        )
        .use { runtime =>
          for
            (clockRef, clockIo) <- fakeClock
            worker = effectJobWorker(runtime, Map(meta.effectType -> handler), clockIo)
            _ <- runtime.appendBatch(seed :+ EffectRequested.toDraft(request))
            _ <- worker.tick
            _ = clockRef.addAndGet(10000L)
            _ <- worker.tick
            parkedState <- runtime.state.map(rowsInMemory)
            refiredAt <- clockIo
            _ <- refire(runtime, soleTrackedEffect(parkedState), refiredAt)
            _ <- worker.tick
            _ = clockRef.addAndGet(10000L)
            _ <- worker.tick
            settledState <- runtime.state.map(rowsInMemory)
          yield RefiredRun(parkedState, settledState)
        }
    )

  test("a refired effect whose new attempts end NotSent ends as retries exhausted"):
    def verify[E <: EffectRequested[TestRefusal]](request: E, attempts: Int)(using
        meta: EffectRequestedMeta[E]
    ): IO[Unit] =
      val handler = new RegisteredAnswersHandler[E](
        List(PortFailure.OutcomeUnknown("timeout-1"), PortFailure.NotSent("refused"))
      )
      parkRefireAndRun(request, handler).map { run =>
        val mode = meta.deliveryMode.toString
        assert(
          run.parked.status.isInstanceOf[EffectStatus.NeedsManualReconciliation],
          s"$mode ${run.parked.status}"
        )
        run.settled.status match
          case EffectStatus.Failed("refused", _, None) => ()
          case other => fail(s"$mode expected Failed, got $other")
        assertEquals(run.settled.attempts.size, attempts, mode)
        assertEquals(
          handler.terminalFailures.toArray(Array.empty[TerminalFailure[TestRefusal]]).toList,
          List(TerminalFailure.RetriesExhausted("refused")(attempts)),
          mode
        )
        assertEquals(handler.reconciliationRequirements.size, 1, mode)
      }
    verify(AtMostEffectRequested(RefTo[TestAccount]("acc-1"), "x"), attempts = 3) *>
      verify(firstAccountRequest, attempts = 4)

  test("a refired effect checks its current guard again before the next attempt"):
    val handler = new SkipsOnSecondGuardHandler
    parkRefireAndRun(AtMostEffectRequested(RefTo[TestAccount]("acc-1"), "x"), handler).map { run =>
      assert(
        run.parked.status.isInstanceOf[EffectStatus.NeedsManualReconciliation],
        run.parked.status.toString
      )
      run.settled.status match
        case EffectStatus.Skipped("order cancelled", _) => ()
        case other => fail(s"expected Skipped, got $other")
      assertEquals(handler.executeCount.get(), 1)
    }

  test("an unknown attempt after a refire still settles as unknown when retries run out"):
    val handler = new RegisteredAnswersHandler[TestEffectRequested](
      List(
        PortFailure.OutcomeUnknown("timeout-1"),
        PortFailure.NotSent("refused-2"),
        PortFailure.OutcomeUnknown("timeout-3"),
        PortFailure.NotSent("refused-4")
      )
    )
    parkRefireAndRun(firstAccountRequest, handler).map { run =>
      run.settled.status match
        case EffectStatus.NeedsManualReconciliation(parkReason, reason, _) =>
          assertEquals(
            parkReason,
            ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer)
          )
          assertEquals(
            reason,
            "an earlier attempt's provider outcome is unknown and retries ran out; " +
              "last error: refused-4"
          )
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertEquals(run.settled.reconciledThroughAttempt, Some(2))
      assertEquals(handler.terminalFailures.size, 0)
      assertEquals(handler.reconciliationRequirements.size, 2)
    }

  enum TestPaymentStatus derives EnumCodec:
    case Charging, NeedsReview, Paid, Declined, Failed

  case class TestPayment(
      id: RefTo[TestPayment],
      createdAt: Instant,
      updatedAt: Instant,
      status: TestPaymentStatus
  ) extends Entity[TestPayment] derives MarcelCodec, MarcelEntity

  case class TestChargeRequested(payment: RefTo[TestPayment]) extends EffectRequested[TestRefusal]
      derives MarcelCodec
  given EffectRequestedMeta[TestChargeRequested] =
    EffectRequested.captured[TestChargeRequested](EffectDeliveryMode.AtMostOnce)

  final class GuardedChargeHandler(answers: List[Either[PortFailure[TestRefusal], Unit]])
      extends CapturedEffectHandler[Any, Unit, TestChargeRequested, TestRefusal, Unit]:
    private val calls = new AtomicInteger(0)

    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 2, delayMs = 0L)

    override def currentGuard(req: TestChargeRequested)(using db: TypedDb[Any]): CurrentGuard =
      db.view[TestPayment].find(req.payment) match
        case Some(payment) if isSettleable(payment.status) => CurrentGuard.Proceed
        case _ => CurrentGuard.Skip("payment is no longer awaiting this charge")

    def execute(req: TestChargeRequested, ctx: EffectCtx, ports: Unit)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], Unit] =
      registeredAnswer(answers(calls.getAndIncrement()))

    def onSucceeded(req: TestChargeRequested, ctx: EffectCtx, result: Unit)(using
        db: TypedDb[Any]
    ): List[EventDraft] = settle(req, TestPaymentStatus.Paid)

    def onSkipped(req: TestChargeRequested, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

    def onTerminalFailure(
        req: TestChargeRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      settle(
        req,
        failure match
          case TerminalFailure.Known(`declined`) => TestPaymentStatus.Declined
          case _ => TestPaymentStatus.Failed
      )

    def onNeedsManualReconciliation(
        req: TestChargeRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      db.view[TestPayment].find(req.payment) match
        case Some(payment) if payment.status == TestPaymentStatus.Charging =>
          List(payment.update(_.copy(status = TestPaymentStatus.NeedsReview)).draft)
        case _ => Nil

    private def settle(req: TestChargeRequested, status: TestPaymentStatus)(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      db.view[TestPayment].find(req.payment) match
        case Some(payment) if isSettleable(payment.status) =>
          List(payment.update(_.copy(status = status)).draft)
        case _ => Nil

    private def isSettleable(status: TestPaymentStatus): Boolean =
      status == TestPaymentStatus.Charging || status == TestPaymentStatus.NeedsReview

  private val chargedPayment = RefTo[TestPayment]("payment-1")

  private def parkRefireAndCharge(
      afterRefire: Either[PortFailure[TestRefusal], Unit]
  ): IO[RefiredRun] =
    val handler =
      new GuardedChargeHandler(List(Left(PortFailure.OutcomeUnknown("timeout")), afterRefire))
    parkRefireAndRun(
      TestChargeRequested(chargedPayment),
      handler,
      entities = List(MarcelEntity.of[TestPayment]),
      seed = List(
        EventDraft.EntityCreated(
          EntityName("testPayment"),
          Map("status" -> TestPaymentStatus.Charging.asJson),
          refOverride = Some(RefTarget.Resolved(chargedPayment))
        )
      )
    )

  private def paymentStatus(state: RawDb): Option[TestPaymentStatus] =
    TypedDb.detached[Any](state).view[TestPayment].find(chargedPayment).map(_.status)

  test("a refired charge that succeeds pays the payment its parking hook sent to review"):
    parkRefireAndCharge(afterRefire = Right(())).map { run =>
      assertEquals(paymentStatus(run.parkedState), Some(TestPaymentStatus.NeedsReview))
      run.settled.status match
        case _: EffectStatus.Sent => ()
        case other => fail(s"expected Sent, got $other")
      assertEquals(paymentStatus(run.settledState), Some(TestPaymentStatus.Paid))
    }

  test(
    "a refired charge the provider declines settles the payment its parking hook sent to review"
  ):
    parkRefireAndCharge(afterRefire = Left(PortFailure.Known(declined))).map { run =>
      assertEquals(paymentStatus(run.parkedState), Some(TestPaymentStatus.NeedsReview))
      run.settled.status match
        case EffectStatus.Failed(_, _, Some(knownError)) =>
          assertEquals(knownError.as[TestRefusal], Right(declined))
        case other => fail(s"expected Failed with the known error, got $other")
      assertEquals(paymentStatus(run.settledState), Some(TestPaymentStatus.Declined))
    }

  private def runLookupThenMutate[E <: EffectRequested[TestRefusal]](
      request: E,
      unknownLookups: Int
  )(using
      EffectRequestedMeta[E]
  ): IO[(RecordingMutationPort, LookupThenMutateHandler[E], List[TrackedEffect])] =
    val port = new RecordingMutationPort(unknownLookups = unknownLookups)
    val ports = MutationEffects(port)
    val handler = new LookupThenMutateHandler[E]
    val guard = summon[EffectOperationGuard[MutationEffects]]
    mutationOpts(ports, handler).flatMap(opts =>
      Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map(summon[EffectRequestedMeta[E]].effectType -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(EffectRequested.toDraft(request))
          _ <- worker.tick
          afterFirst <- runtime.state
          _ = clockRef.addAndGet(10000L)
          _ <- worker.tick
          afterSecond <- runtime.state
        yield (port, handler, List(soleTrackedEffect(afterFirst), soleTrackedEffect(afterSecond)))
      }
    )

  test("an at-most-once read with an unknown outcome before the provider write is retried"):
    runLookupThenMutate(
      AtMostEffectRequested(RefTo[TestAccount]("acc-lookup"), "lookup"),
      unknownLookups = 1
    ).map { (port, handler, effects) =>
      val List(afterFirst, afterSecond) = effects: @unchecked
      assert(afterFirst.status.isInstanceOf[EffectStatus.Retrying], afterFirst.status.toString)
      assert(afterSecond.status.isInstanceOf[EffectStatus.Sent], afterSecond.status.toString)
      assertEquals(port.observedMutations, List("value-customer" -> None))
      assertEquals(handler.reconciliationRequirements.size, 0)
    }

  test("a read that keeps an unknown outcome before the provider write exhausts into Failed"):
    runLookupThenMutate(
      TestEffectRequested(RefTo[TestAccount]("acc-lookup"), "lookup"),
      unknownLookups = 2
    ).map { (port, handler, effects) =>
      val afterSecond = effects.last
      afterSecond.status match
        case EffectStatus.Failed(reason, _, None) =>
          assertEquals(reason, "lookup of customer timed out")
        case other => fail(s"expected Failed, got $other")
      assertEquals(port.observedMutations, Nil)
      assertEquals(handler.reconciliationRequirements.size, 0)
      handler.terminalFailures.toArray(Array.empty[TerminalFailure[TestRefusal]]).toList match
        case List(exhausted @ TerminalFailure.RetriesExhausted("lookup of customer timed out")) =>
          assertEquals(exhausted.attempts, 2)
        case other => fail(s"expected one RetriesExhausted, got $other")
    }

  test("crash-open provider-idempotent attempt closes unknown history and re-fires with same key"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val seenKeys = new ConcurrentLinkedQueue[Option[String]]()
        val handler = new EffectHandler[Any, Unit, TestEffectRequested, TestRefusal]:
          def callProvider(req: TestEffectRequested, ctx: EffectCtx, ports: Unit)(using
              cap: marcel.effects.NonIdempotentWriteEffect
          ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
            withConstantCompletion:
              seenKeys.add(cap.idempotencyKey): Unit
              Right(Nil)
          def onTerminalFailure(
              req: TestEffectRequested,
              ctx: EffectCtx,
              failure: TerminalFailure[TestRefusal]
          )(using
              db: TypedDb[Any]
          ): List[EventDraft] = Nil
          def onNeedsManualReconciliation(
              req: TestEffectRequested,
              ctx: EffectCtx,
              required: ReconciliationRequired
          )(using db: TypedDb[Any]): List[EventDraft] = Nil
        for
          (clockRef, clockIo) <- fakeClock
          emitted <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-1"), "x"))
          )
          effectId = emitted.asInstanceOf[Event.EffectRequested].trackedEffectId
          state0 <- runtime.state
          job = state0.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          openedAt = clockRef.get()
          startedAt = openedAt - 1L
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(
                job.id,
                1,
                Some("crashed-worker"),
                Instant.ofEpochMilli(startedAt),
                Some(Instant.ofEpochMilli(openedAt))
              ),
              EventDraft.EffectAttempted(effectId, 1, job.id, 1, Instant.ofEpochMilli(startedAt))
            ),
            principal = job.principal
          )
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          dispatched <- worker.tick
          state <- runtime.state
        yield
          assertEquals(dispatched, Some(job.id))
          val te = soleTrackedEffect(state)
          val sentAt = te.status match
            case EffectStatus.Sent(at) => at
            case other => fail(s"expected Sent, got $other")
          assert(sentAt.toEpochMilli >= openedAt)
          assertEquals(te.attempts.size, 2)
          assert(
            te.attempts.head.outcome.exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown]),
            s"recovered history should retain unknown outcome: ${te.attempts}"
          )
          assertEquals(te.attempts(1).outcome, Some(AttemptOutcome.Succeeded(sentAt)))
          assertEquals(seenKeys.peek(), Some(te.id.value))
      }
    yield ()

  test("crash-open email retry keeps its key when its rendered body changes and cannot redeliver"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val providerBodies = new java.util.concurrent.ConcurrentHashMap[String, String]()
        val wireKeys = new ConcurrentLinkedQueue[String]()
        val providerDeliveries = new AtomicInteger(0)
        val reconciliations = new AtomicInteger(0)
        val renderedBody = new java.util.concurrent.atomic.AtomicReference("")
        val handler = new EffectHandler[Any, Unit, TestEffectRequested, TestRefusal]:
          override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)
          def callProvider(req: TestEffectRequested, ctx: EffectCtx, ports: Unit)(using
              cap: marcel.effects.NonIdempotentWriteEffect
          ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
            withConstantCompletion:
              val body = renderedBody.get()
              cap.idempotencyKey match
                case None => Left(PortFailure.Known(TestRefusal.Refused("provider key missing")))
                case Some(key) =>
                  wireKeys.add(key): Unit
                  Option(providerBodies.putIfAbsent(key, body)) match
                    case None =>
                      providerDeliveries.incrementAndGet(): Unit
                      Right(Nil)
                    case Some(original) if original == body => Right(Nil)
                    case Some(original) =>
                      Left(
                        PortFailure.KeyConflict(
                          s"same provider key was accepted with '$original', retry has '$body'"
                        )
                      )
          def onTerminalFailure(
              req: TestEffectRequested,
              ctx: EffectCtx,
              failure: TerminalFailure[TestRefusal]
          )(using
              db: TypedDb[Any]
          ): List[EventDraft] = Nil
          def onNeedsManualReconciliation(
              req: TestEffectRequested,
              ctx: EffectCtx,
              required: ReconciliationRequired
          )(using db: TypedDb[Any]): List[EventDraft] =
            reconciliations.incrementAndGet(): Unit
            Nil

        for
          (clockRef, clockIo) <- fakeClock
          account = RefTo[TestAccount]("acc-mutable-email")
          originalBody = "welcome, original name"
          retriedBody = "welcome, renamed account"
          _ <- runtime.append(
            EventDraft.EntityCreated(
              EntityName("testAccount"),
              Map("label" -> originalBody.asJson),
              refOverride = Some(RefTarget.Resolved(account))
            )
          )
          emitted <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(account, "welcome"))
          )
          effectId = emitted.asInstanceOf[Event.EffectRequested].trackedEffectId
          state0 <- runtime.state
          job = state0.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          openedAt = clockRef.get()
          startedAt = openedAt - 1L
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(
                job.id,
                1,
                Some("crashed-after-provider-accept"),
                Instant.ofEpochMilli(startedAt),
                Some(Instant.ofEpochMilli(openedAt))
              ),
              EventDraft.EffectAttempted(effectId, 1, job.id, 1, Instant.ofEpochMilli(startedAt))
            ),
            principal = job.principal
          )
          originalKey = effectId.value
          _ <- IO {
            providerBodies.put(originalKey, originalBody): Unit
            wireKeys.add(originalKey): Unit
            providerDeliveries.incrementAndGet(): Unit
          }
          _ <- IO(renderedBody.set(retriedBody))
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          dispatched <- worker.tick
          redispatched <- worker.tick
          state <- runtime.state
        yield
          assertEquals(dispatched, Some(job.id))
          assertEquals(redispatched, None, "payload-conflicted work must remain parked")
          val keys = wireKeys.toArray(Array.empty[String]).toList
          assertEquals(keys, List(originalKey, originalKey))
          assertEquals(
            providerDeliveries.get(),
            1,
            "the changed body must not mint a key that permits a second provider delivery"
          )
          assertEquals(reconciliations.get(), 1)
          val te = soleTrackedEffect(state)
          te.status match
            case EffectStatus.NeedsManualReconciliation(parkReason, reason, _) =>
              assertEquals(parkReason, ManualParkReason.Unconsultable(ParkCause.KeyConflict))
              assert(reason.contains("payload conflict"), reason)
            case other => fail(s"expected NeedsManualReconciliation, got $other")
      }
    yield ()

  test("crash-open at-most-once attempt parks without invoking provider and stays unselectable"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new AtMostAmbiguousHandler
        for
          (clockRef, clockIo) <- fakeClock
          emitted <- runtime.append(
            EffectRequested.toDraft(AtMostEffectRequested(RefTo[TestAccount]("acc-1"), "x"))
          )
          effectId = emitted.asInstanceOf[Event.EffectRequested].trackedEffectId
          state0 <- runtime.state
          job = state0.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          openedAt = clockRef.get()
          startedAt = openedAt - 1L
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(
                job.id,
                1,
                Some("crashed-worker"),
                Instant.ofEpochMilli(startedAt),
                Some(Instant.ofEpochMilli(openedAt))
              ),
              EventDraft.EffectAttempted(effectId, 1, job.id, 1, Instant.ofEpochMilli(startedAt))
            ),
            principal = job.principal
          )
          worker = effectJobWorker(runtime, Map("AtMostEffectRequested" -> handler), clockIo)
          dispatched <- worker.tick
          redispatched <- worker.tick
          state <- runtime.state
        yield
          assertEquals(dispatched, Some(job.id))
          assertEquals(redispatched, None)
          assertEquals(
            handler.callCount.get(),
            0,
            "crash recovery must not cross provider boundary"
          )
          assertEquals(handler.reconciliationRequirements.size, 1)
          val hookCtx = handler.reconciliationContexts.peek()
          assertEquals(
            (hookCtx.trackedEffectId, hookCtx.attemptNumber, hookCtx.startedAt),
            (effectId, 1, Instant.ofEpochMilli(startedAt))
          )
          val te = soleTrackedEffect(state)
          te.status match
            case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
              assertEquals(parkReason, ManualParkReason.Unconsultable(ParkCause.CrashedMidAttempt))
            case other => fail(s"expected NeedsManualReconciliation, got $other")
          assertEquals(te.attempts.size, 1)
          assert(te.attempts.head.outcome.exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown]))
      }
    yield ()

  test("at-most-once A success / B blocked settles Sent and never permits re-fire"):
    val port = new RecordingMutationPort(
      Map("B" -> Left(PortFailure.NotSent("B definitely not sent")))
    )
    val ports = MutationEffects(port)
    val handler = new AtMostTwoMutationHandler
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(RefTo[TestAccount]("acc-single-op"), "two mutations")
            )
          )
          _ <- worker.tick
          redispatched <- worker.tick
          state <- runtime.state
        yield
          assertEquals(
            port.observedMutations,
            List("A" -> None),
            "the second provider delegate must not run and A must not be retried"
          )
          assertEquals(redispatched, None)
          assertEquals(handler.reconciliationRequirements.size, 0)
          val te = soleTrackedEffect(state)
          assert(te.status.isInstanceOf[EffectStatus.Sent], te.status.toString)
          assert(
            te.localCompletionFailure.exists(_.reason.contains("more than one unsafe")),
            te.localCompletionFailure.toString
          )
          assertEquals(te.attempts.size, 1)
          assert(te.attempts.head.outcome.exists(_.isInstanceOf[AttemptOutcome.Succeeded]))
      }
    yield ()

  private def attemptsAfterRejectedCallAndUnreadableThrow[E <: EffectRequested[TestRefusal]](
      request: E
  )(using
      meta: EffectRequestedMeta[E]
  ): IO[
    (NestedCallThenUnreadableThrowPort, SingleMutationHandler[E], TrackedEffect, Boolean)
  ] =
    val port = new NestedCallThenUnreadableThrowPort
    val ports = MutationEffects(port)
    val handler = new SingleMutationHandler[E]
    val guard = summon[EffectOperationGuard[MutationEffects]]
    mutationOpts(ports, handler).flatMap(opts =>
      Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map(meta.effectType -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(EffectRequested.toDraft(request))
          _ <- worker.tick
          _ = clockRef.addAndGet(3_600_000L)
          redispatched <- worker.tick
          state <- runtime.state
        yield (port, handler, soleTrackedEffect(state), redispatched.nonEmpty)
      }
    )

  test("an at-most-once attempt parks at once when a rejected call hides the first outcome"):
    val parkReason = ManualParkReason.Unconsultable(ParkCause.MultipleUnsafeCalls)
    val reason = "at-most-once provider outcome unknown; automatic retry is forbidden: " +
      "tracked effect crossed more than one unsafe registered-port boundary in one attempt: " +
      "first=mutations.mutate_!, rejected=nested.mutate; the second call was rejected before " +
      "reaching its provider; the first call recorded no outcome"
    attemptsAfterRejectedCallAndUnreadableThrow(
      AtMostEffectRequested(RefTo[TestAccount]("acc-unreadable"), "one mutation")
    ).map { (port, handler, effect, wasRedispatched) =>
      assertEquals(port.observedKeys, List(None))
      assertEquals(wasRedispatched, false)
      assertEquals(
        handler.reconciliationRequirements.toArray(Array.empty[ReconciliationRequired]).toList,
        List(ReconciliationRequired(parkReason, reason, 1, EffectDeliveryMode.AtMostOnce))
      )
      effect.status match
        case EffectStatus.NeedsManualReconciliation(`parkReason`, `reason`, _) => ()
        case other => fail(s"expected NeedsManualReconciliation, got $other")
    }

  test("a provider-idempotent attempt retries with its key when a rejected call hides the outcome"):
    attemptsAfterRejectedCallAndUnreadableThrow(
      TestEffectRequested(RefTo[TestAccount]("acc-unreadable"), "one mutation")
    ).map { (port, handler, effect, wasRedispatched) =>
      val key = Some(effect.id.value)
      assertEquals(port.observedKeys, List(key, key))
      assertEquals(wasRedispatched, true)
      assertEquals(handler.reconciliationRequirements.size, 0)
      assertEquals(
        effect.attempts.map(_.outcome.exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown])),
        List(true, true)
      )
    }

  private def attemptWithPropagatedRejection[E <: EffectRequested[TestRefusal]](
      request: E
  )(using meta: EffectRequestedMeta[E]): IO[(Int, List[ReconciliationRequired], EffectStatus)] =
    val port = new NestedRejectionPropagatesPort
    val ports = MutationEffects(port)
    val handler = new SingleMutationHandler[E]
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      observed <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map(meta.effectType -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(EffectRequested.toDraft(request))
          _ <- worker.tick
          state <- runtime.state
        yield (
          port.mutationCount.get(),
          handler.reconciliationRequirements.toArray(Array.empty[ReconciliationRequired]).toList,
          soleTrackedEffect(state).status
        )
      }
    yield observed

  test("an at-most-once attempt parks as MultipleUnsafeCalls when the rejection propagates"):
    val reason = "at-most-once provider outcome unknown; automatic retry is forbidden: " +
      "registered provider call threw: UnsafeOperationRejected: tracked effect crossed more " +
      "than one unsafe registered-port boundary in one attempt: first=mutations.mutate_!, " +
      "rejected=nested.mutate; the second call was rejected before reaching its provider"
    val parkReason = ManualParkReason.Unconsultable(ParkCause.MultipleUnsafeCalls)
    attemptWithPropagatedRejection(
      AtMostEffectRequested(RefTo[TestAccount]("acc-propagated"), "one mutation")
    ).map { case (mutations, requirements, status) =>
      assertEquals(mutations, 1)
      assertEquals(
        requirements,
        List(ReconciliationRequired(parkReason, reason, 1, EffectDeliveryMode.AtMostOnce))
      )
      status match
        case EffectStatus.NeedsManualReconciliation(`parkReason`, `reason`, _) => ()
        case other => fail(s"expected NeedsManualReconciliation, got $other")
    }

  test("a provider-idempotent attempt retries when the rejection propagates"):
    attemptWithPropagatedRejection(
      TestEffectRequested(RefTo[TestAccount]("acc-propagated"), "one mutation")
    ).map { case (mutations, requirements, status) =>
      assertEquals(mutations, 1)
      assertEquals(requirements, Nil)
      assert(status.isInstanceOf[EffectStatus.Retrying], status.toString)
    }

  test("provider-idempotent first success settles Sent when a second mutation is blocked"):
    val port = new RecordingMutationPort
    val ports = MutationEffects(port)
    val handler = new ProviderTwoMutationHandler
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("TestEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              TestEffectRequested(RefTo[TestAccount]("acc-provider-single-op"), "two payloads")
            )
          )
          _ <- worker.tick
          redispatched <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          assertEquals(
            port.observedMutations,
            List("payload-A" -> te.providerIdempotencyKey),
            "only A may reach the provider, with the tracked effect stable key"
          )
          assertEquals(te.providerIdempotencyKey, Some(te.id.value))
          assertEquals(redispatched, None)
          assertEquals(handler.reconciliationRequirements.size, 0)
          assert(te.status.isInstanceOf[EffectStatus.Sent], te.status.toString)
          assert(
            te.localCompletionFailure
              .exists(_.reason.contains("the second call was rejected before reaching")),
            te.localCompletionFailure.toString
          )
      }
    yield ()

  test("definitely-not-sent first call plus blocked second fails without retry"):
    val port = new RecordingMutationPort(
      Map("A" -> Left(PortFailure.NotSent("connect refused")))
    )
    val ports = MutationEffects(port)
    val handler = new NotSentThenSecondHandler
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(RefTo[TestAccount]("acc-not-sent-second"), "two mutations")
            )
          )
          _ <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          assertEquals(port.observedMutations, List("A" -> None))
          te.status match
            case EffectStatus.Failed(reason, _, None) =>
              assert(reason.contains("then handler threw: UnsafeOperationRejected"), reason)
            case other => fail(s"expected Failed, got $other")
          assertEquals(handler.reconciliationRequirements.size, 0)
      }
    yield ()

  test("one unsafe provider operation and unlimited read calls remain unaffected"):
    val port = new RecordingMutationPort
    val ports = MutationEffects(port)
    val handler = new OneMutationHandler
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("TestEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              TestEffectRequested(RefTo[TestAccount]("acc-normal-single-op"), "normal")
            )
          )
          _ <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          assertEquals(port.observedReads, List("before", "again"))
          assertEquals(port.observedMutations, List("only" -> te.providerIdempotencyKey))
          assert(te.status.isInstanceOf[EffectStatus.Sent])
          assertEquals(handler.reconciliationRequirements.size, 0)
      }
    yield ()

  test("provider success overrides a handler Retryable and settles Sent with local failure"):
    val port = new RecordingMutationPort
    val ports = MutationEffects(port)
    val handler = new MisclassifyingAtMostHandler("success-then-retryable")
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(RefTo[TestAccount]("acc-success-truth"), "misclassified")
            )
          )
          _ <- worker.tick
          redispatched <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          assertEquals(port.observedMutations.map(_._1), List("success-then-retryable"))
          assertEquals(redispatched, None, "known provider success must never re-fire")
          assert(te.status.isInstanceOf[EffectStatus.Sent])
          assert(te.localCompletionFailure.nonEmpty, "bad handler outcome must remain visible")
          assert(
            te.localCompletionFailure.exists(_.reason.contains("provider call succeeded")),
            te.localCompletionFailure.toString
          )
      }
    yield ()

  test("expired carrier settles ProviderSucceededLocalFailure effect-only without refire"):
    val port = new RecordingMutationPort
    val ports = MutationEffects(port)
    val handler = new MisclassifyingAtMostHandler("success-before-lease-expiry")
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      outcomeReached <- Deferred[IO, Unit]
      releaseOutcome <- Deferred[IO, Unit]
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo,
            hooks = JobWorker.Hooks.noop.copy(
              beforeOutcomeAppend = outcomeReached.complete(()).void *> releaseOutcome.get
            )
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(
                RefTo[TestAccount]("acc-local-failure-expiry"),
                "lease expiry"
              )
            )
          )
          fiber <- worker.tick.start
          _ <- outcomeReached.get
          _ <- IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L + 1000L))
          _ <- releaseOutcome.complete(())
          _ <- fiber.joinWithNever
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          val effect = soleTrackedEffect(state)
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          assert(effect.localCompletionFailure.exists(_.reason.contains("provider call succeeded")))
          val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          assert(carrier.status.isInstanceOf[JobStatus.Succeeded], carrier.status.toString)
          assertEquals(carrierClosings(events), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptSucceeded]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectLocalCompletionRejected]), 1)
      }
      _ <- Runtime.create(opts).use { runtime =>
        for
          beforeCleanup <- runtime.state
          staleLease = beforeCleanup.trackedJobs.all
            .find(_.jobType == EffectExecution.jobType)
            .flatMap(_.attempts.lastOption.flatMap(_.leaseUntil))
            .get
          (clockRef, clockIo) <- fakeClock
          _ <- IO(clockRef.set(staleLease.toEpochMilli + 1L))
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          cleaned <- worker.tick
          state <- runtime.state
        yield
          assertEquals(cleaned, None)
          assertEquals(port.observedMutations.map(_._1), List("success-before-lease-expiry"))
          assert(soleTrackedEffect(state).status.isInstanceOf[EffectStatus.Sent])
          val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          assert(carrier.status.isInstanceOf[JobStatus.Succeeded], carrier.status.toString)
      }
    yield ()

  test(
    "a definite failure after the carrier's lease expired commits nothing; the next claim settles it"
  ):
    for
      opts <- freshOpts
      outcomeReached <- Deferred[IO, Unit]
      releaseOutcome <- Deferred[IO, Unit]
      handler = new ProgrammableHandler(
        List(Left(PortFailure.Known(TestRefusal.Refused("provider rejected request"))))
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorker(
            runtime,
            Map("TestEffectRequested" -> handler),
            clockIo,
            JobWorker.Hooks.noop.copy(
              beforeOutcomeAppend = outcomeReached.complete(()).void *> releaseOutcome.get
            )
          )
          _ <- appendPublicEffect(
            runtime,
            TestEffectRequested(RefTo[TestAccount]("acc-failure-expiry"), "fail")
          )
          fiber <- worker.tick.start
          _ <- outcomeReached.get
          _ <- IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L + 1000L))
          _ <- releaseOutcome.complete(())
          _ <- fiber.joinWithNever
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield assertNothingSettled(state, events)
      }
      callsBeforeRestart = handler.callCount.get()
      _ <- Runtime.create(opts).use { runtime =>
        for
          beforeRestart <- runtime.state
          (clockRef, clockIo) <- fakeClock
          _ <- IO(clockRef.set(staleLeaseOf(beforeRestart).toEpochMilli + 1L))
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- worker.tick
          state <- runtime.state
        yield
          val effect = soleTrackedEffect(state)
          assertEquals(handler.callCount.get(), callsBeforeRestart + 1)
          assert(effect.status.isInstanceOf[EffectStatus.Failed], effect.status.toString)
          assertEquals(effect.localCompletionFailure, None)
      }
    yield ()

  test(
    "an unknown outcome after the carrier's lease expired commits nothing; the next claim parks"
  ):
    for
      opts <- freshOpts
      outcomeReached <- Deferred[IO, Unit]
      releaseOutcome <- Deferred[IO, Unit]
      handler = new AtMostAmbiguousHandler
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorker(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            clockIo,
            JobWorker.Hooks.noop.copy(
              beforeOutcomeAppend = outcomeReached.complete(()).void *> releaseOutcome.get
            )
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(RefTo[TestAccount]("acc-reconciliation-expiry"), "unknown")
            )
          )
          fiber <- worker.tick.start
          _ <- outcomeReached.get
          _ <- IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L + 1000L))
          _ <- releaseOutcome.complete(())
          _ <- fiber.joinWithNever
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield assertNothingSettled(state, events)
      }
      callsBeforeRestart = handler.callCount.get()
      _ <- Runtime.create(opts).use { runtime =>
        for
          beforeRestart <- runtime.state
          (clockRef, clockIo) <- fakeClock
          _ <- IO(clockRef.set(staleLeaseOf(beforeRestart).toEpochMilli + 1L))
          worker = effectJobWorker(runtime, Map("AtMostEffectRequested" -> handler), clockIo)
          _ <- worker.tick
          state <- runtime.state
        yield
          val effect = soleTrackedEffect(state)
          assertEquals(handler.callCount.get(), callsBeforeRestart)
          effect.status match
            case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
              assertEquals(parkReason, ManualParkReason.Unconsultable(ParkCause.CrashedMidAttempt))
            case other => fail(s"expected NeedsManualReconciliation, got $other")
          assertEquals(effect.localCompletionFailure, None)
      }
    yield ()

  test("a retry after the carrier's lease expired commits nothing; the next claim re-dispatches"):
    for
      opts <- freshOpts
      outcomeReached <- Deferred[IO, Unit]
      releaseOutcome <- Deferred[IO, Unit]
      handler = new ProgrammableHandler(
        List(Left(PortFailure.NotSent("retry later")), Right(Nil)),
        retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 300_000L)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorker(
            runtime,
            Map("TestEffectRequested" -> handler),
            clockIo,
            JobWorker.Hooks.noop.copy(
              beforeOutcomeAppend = outcomeReached.complete(()).void *> releaseOutcome.get
            )
          )
          _ <- appendPublicEffect(
            runtime,
            TestEffectRequested(RefTo[TestAccount]("acc-retry-expiry"), "retry")
          )
          fiber <- worker.tick.start
          _ <- outcomeReached.get
          _ <- IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L + 1000L))
          _ <- releaseOutcome.complete(())
          _ <- fiber.joinWithNever
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          assertNothingSettled(state, events)
          assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
      }
      _ <- Runtime.create(opts).use { runtime =>
        for
          beforeRestart <- runtime.state
          (clockRef, clockIo) <- fakeClock
          _ <- IO(clockRef.set(staleLeaseOf(beforeRestart).toEpochMilli + 1L))
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- worker.tick
          finalState <- runtime.state
        yield
          assertEquals(handler.callCount.get(), 2)
          assert(soleTrackedEffect(finalState).status.isInstanceOf[EffectStatus.Sent])
      }
    yield ()

  private def providerIdempotentLateSuccessRace(
      releaseOldBeforeRetryReturns: Boolean,
      handler: MutationHandler[TestEffectRequested] = new MisclassifyingProviderHandler(
        "stable-key-recovery"
      ),
      pauseOld: IO[Unit] => JobWorker.Hooks = pause =>
        JobWorker.Hooks.noop.copy(beforeOutcomeAppend = pause)
  ): IO[Unit] =
    val port = new ProviderIdempotentRecoveryRacePort
    val ports = MutationEffects(port)
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      oldOutcomeReached <- Deferred[IO, Unit]
      releaseOldOutcome <- Deferred[IO, Unit]
      retryOutcomeReached <- Deferred[IO, Unit]
      releaseRetryOutcome <- Deferred[IO, Unit]
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          oldWorker = effectJobWorkerWithEffects(
            runtime,
            Map("TestEffectRequested" -> handler),
            ports,
            guard,
            clockIo,
            hooks = pauseOld(oldOutcomeReached.complete(()).void *> releaseOldOutcome.get)
          )
          retryWorker = effectJobWorkerWithEffects(
            runtime,
            Map("TestEffectRequested" -> handler),
            ports,
            guard,
            clockIo,
            hooks = JobWorker.Hooks.noop.copy(
              beforeOutcomeAppend = retryOutcomeReached.complete(()).void *> releaseRetryOutcome.get
            )
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              TestEffectRequested(
                RefTo[TestAccount]("acc-provider-recovery-race"),
                "late stable-key success"
              )
            )
          )
          oldFiber <- oldWorker.tick.start
          _ <- oldOutcomeReached.get
          _ <- IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L + 1000L))
          retryFiber <- retryWorker.tick.start
          _ <- IO.blocking(
            assert(port.awaitSecondCall(), "recovery must enter the second provider call")
          )
          // The settled success breaks the retry's claim before it reaches its outcome.
          _ <-
            if releaseOldBeforeRetryReturns then
              releaseOldOutcome.complete(()).void *> oldFiber.joinWithNever *>
                releaseRetryOutcome.complete(()).void *> IO(port.releaseSecondCall())
            else
              IO(port.releaseSecondCall()) *> retryOutcomeReached.get *>
                releaseOldOutcome.complete(()).void *> oldFiber.joinWithNever *>
                releaseRetryOutcome.complete(()).void
          _ <- retryFiber.joinWithNever
          again <- retryWorker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          val effect = soleTrackedEffect(state)
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          assertEquals(effect.attempts.size, 2)
          assert(
            effect.attempts.head.outcome.exists(
              _.isInstanceOf[AttemptOutcome.OutcomeUnknown]
            ),
            effect.attempts.head.toString
          )
          assert(
            effect.attempts.last.outcome.exists(_.isInstanceOf[AttemptOutcome.Succeeded]),
            effect.attempts.last.toString
          )
          assertEquals(again, None, "late success must prevent a third dispatch")
          assertEquals(
            port.observedMutations,
            List.fill(2)("stable-key-recovery" -> effect.providerIdempotencyKey)
          )
          assertEquals(effect.providerIdempotencyKey, Some(effect.id.value))
          val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          assert(carrier.status.isInstanceOf[JobStatus.Succeeded], carrier.status.toString)
          val recovered = events
            .collectFirst { case event: Event.EffectAttemptSucceeded =>
              event
            }
            .getOrElse(fail("missing recovered provider-idempotent success"))
          assertEquals(recovered.attemptNumber, 2)
          assertEquals(
            recovered.carrierClose,
            Some(CarrierClose.ProducedBy(CarrierAttempt(carrier.id, 1)))
          )
          assertEquals(
            carrier.attempts.map(_.outcome.map(_.getClass.getSimpleName)),
            List(Some("Succeeded"), Some("Superseded"))
          )
          assertEquals(
            effect.attempts.map(_.carrierAttempt),
            List(CarrierAttempt(carrier.id, 1), CarrierAttempt(carrier.id, 2))
          )
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptSucceeded]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptFailed]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectNeedsManualReconciliation]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
      }
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("TestEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          replayDispatch <- worker.tick
          state <- runtime.state
        yield
          assertEquals(replayDispatch, None)
          assertEquals(port.observedMutations.size, 2)
          assert(soleTrackedEffect(state).status.isInstanceOf[EffectStatus.Sent])
      }
    yield ()

  test("older provider-idempotent success settles before retry provider return"):
    providerIdempotentLateSuccessRace(releaseOldBeforeRetryReturns = true)

  test("older provider-idempotent success settles after retry provider return"):
    providerIdempotentLateSuccessRace(releaseOldBeforeRetryReturns = false)

  test("a returned provider-idempotent success after recovery settles the open attempt"):
    providerIdempotentLateSuccessRace(
      releaseOldBeforeRetryReturns = true,
      handler = new SucceedingMutationHandler[TestEffectRequested]("stable-key-recovery"),
      pauseOld = pause => JobWorker.Hooks.noop.copy(afterHandlerReturned = pause)
    )

  test("a recovery claim accepts exact older AtMostOnce provider success without refire"):
    val port = new RecordingMutationPort
    val ports = MutationEffects(port)
    val handler = new MisclassifyingAtMostHandler("success-before-recovery-claim")
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      oldOutcomeReached <- Deferred[IO, Unit]
      releaseOldOutcome <- Deferred[IO, Unit]
      recoveryClaimed <- Deferred[IO, Unit]
      releaseRecovery <- Deferred[IO, Unit]
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          oldWorker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo,
            hooks = JobWorker.Hooks.noop.copy(
              beforeOutcomeAppend = oldOutcomeReached.complete(()).void *> releaseOldOutcome.get
            )
          )
          recoveryWorker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo,
            hooks = JobWorker.Hooks.noop.copy(
              afterClaimPersisted = recoveryClaimed.complete(()).void *> releaseRecovery.get
            )
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(
                RefTo[TestAccount]("acc-recovery-race"),
                "recovery race"
              )
            )
          )
          oldFiber <- oldWorker.tick.start
          _ <- oldOutcomeReached.get
          _ <- IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L + 1000L))
          recoveryFiber <- recoveryWorker.tick.start
          _ <- recoveryClaimed.get
          _ <- releaseOldOutcome.complete(())
          _ <- oldFiber.joinWithNever
          _ <- releaseRecovery.complete(())
          _ <- recoveryFiber.joinWithNever
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          assertEquals(port.observedMutations.map(_._1), List("success-before-recovery-claim"))
          val effect = soleTrackedEffect(state)
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          assertEquals(events.count(_.isInstanceOf[Event.EffectAttemptSucceeded]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectNeedsManualReconciliation]), 0)
          val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          assert(carrier.status.isInstanceOf[JobStatus.Succeeded], carrier.status.toString)
      }
    yield ()

  test("an AtMostOnce recovery that snapshots after the older success never calls the provider"):
    val port = new RecordingMutationPort
    val ports = MutationEffects(port)
    val handler = new MisclassifyingAtMostHandler("success-before-recovery-snapshot")
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      oldOutcomeReached <- Deferred[IO, Unit]
      releaseOldOutcome <- Deferred[IO, Unit]
      recoveryAtSnapshot <- Deferred[IO, Unit]
      releaseRecovery <- Deferred[IO, Unit]
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          oldWorker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo,
            hooks = JobWorker.Hooks.noop.copy(
              beforeOutcomeAppend = oldOutcomeReached.complete(()).void *> releaseOldOutcome.get
            )
          )
          recoveryWorker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo,
            hooks = JobWorker.Hooks.noop.copy(
              beforeHandlerSnapshot = recoveryAtSnapshot.complete(()).void *> releaseRecovery.get
            )
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(RefTo[TestAccount]("acc-snapshot-race"), "snapshot race")
            )
          )
          oldFiber <- oldWorker.tick.start
          _ <- oldOutcomeReached.get
          _ <- IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L + 1000L))
          recoveryFiber <- recoveryWorker.tick.start
          _ <- recoveryAtSnapshot.get
          _ <- releaseOldOutcome.complete(())
          _ <- oldFiber.joinWithNever
          _ <- releaseRecovery.complete(())
          _ <- recoveryFiber.joinWithNever
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          assertEquals(port.observedMutations.map(_._1), List("success-before-recovery-snapshot"))
          assert(soleTrackedEffect(state).status.isSent, soleTrackedEffect(state).status.toString)
          val succeeded = events.collect { case event: Event.EffectAttemptSucceeded => event }
          assertEquals(succeeded.size, 1)
          assertEquals(events.count(_.isInstanceOf[Event.EffectNeedsManualReconciliation]), 0)
          val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          assertEquals(
            carrier.attempts.map(_.outcome),
            List(
              Some(JobAttemptOutcome.Succeeded(succeeded.head.finishedAt)),
              Some(JobAttemptOutcome.Superseded(succeeded.head.envelope.t))
            )
          )
      }
    yield ()

  private def lateAtMostOnceSuccessAfterPark(
      handler: MutationHandler[AtMostEffectRequested],
      payload: String,
      pauseUntilRecoveryParks: IO[Unit] => JobWorker.Hooks,
      isMarkedForRepair: Boolean
  ): IO[Unit] =
    val port = new RecordingMutationPort
    val ports = MutationEffects(port)
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      oldOutcomeReached <- Deferred[IO, Unit]
      releaseOldOutcome <- Deferred[IO, Unit]
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          oldWorker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo,
            hooks =
              pauseUntilRecoveryParks(oldOutcomeReached.complete(()).void *> releaseOldOutcome.get)
          )
          recoveryWorker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(
                RefTo[TestAccount]("acc-recovery-after-park"),
                "recovery after park"
              )
            )
          )
          oldFiber <- oldWorker.tick.start
          _ <- oldOutcomeReached.get
          _ <- IO(clockRef.addAndGet(JobWorker.DefaultLeaseMs * 2L + 1000L))
          recoveryResult <- recoveryWorker.tick
          parked <- runtime.state.map(soleTrackedEffect)
          _ = assert(recoveryResult.isDefined)
          _ = assert(
            parked.status.isInstanceOf[EffectStatus.NeedsManualReconciliation],
            parked.status.toString
          )
          _ = assertEquals(parked.attempts.map(_.carrierAttempt.attemptNumber), List(1))
          _ = assert(
            parked.attempts.last.outcome.exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown]),
            parked.attempts.toString
          )
          _ <- releaseOldOutcome.complete(())
          _ <- oldFiber.joinWithNever
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          assertEquals(port.observedMutations.map(_._1), List(payload))
          val effect = soleTrackedEffect(state)
          assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
          assertEquals(effect.localCompletionFailure.nonEmpty, isMarkedForRepair)
          assertEquals(events.count(_.isInstanceOf[Event.EffectNeedsManualReconciliation]), 1)
          val succeeded = events.collect { case event: Event.EffectAttemptSucceeded => event }
          assertEquals(succeeded.map(_.attemptNumber), List(1))
          val carrier = state.trackedJobs.all.find(_.jobType == EffectExecution.jobType).get
          assertEquals(
            succeeded.map(_.carrierClose),
            List(Some(CarrierClose.ProducedAfterCarrierEnd(CarrierAttempt(carrier.id, 1))))
          )
          assertEquals(
            events.collect { case event: Event.EffectNeedsManualReconciliation =>
              event.carrierClose
            },
            List(Some(CarrierClose.ProducedBy(CarrierAttempt(carrier.id, 2))))
          )
          assert(carrier.status.isInstanceOf[JobStatus.Failed], carrier.status.toString)
      }
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          afterRestart <- worker.tick
          state <- runtime.state
        yield
          assertEquals(afterRestart, None)
          assertEquals(port.observedMutations.map(_._1), List(payload))
          assert(soleTrackedEffect(state).status.isInstanceOf[EffectStatus.Sent])
      }
    yield ()

  test("late AtMostOnce success corrects the exact recovery park without refire"):
    lateAtMostOnceSuccessAfterPark(
      new MisclassifyingAtMostHandler("success-before-recovery-park"),
      "success-before-recovery-park",
      pause => JobWorker.Hooks.noop.copy(beforeOutcomeAppend = pause),
      isMarkedForRepair = true
    )

  test("a returned AtMostOnce success after a recovery park settles its attempt with its hook"):
    lateAtMostOnceSuccessAfterPark(
      new SucceedingMutationHandler[AtMostEffectRequested]("returned-before-recovery-park"),
      "returned-before-recovery-park",
      pause => JobWorker.Hooks.noop.copy(afterHandlerReturned = pause),
      isMarkedForRepair = false
    )

  test("ambiguous transport overrides a handler Retryable and parks at-most-once delivery"):
    val port = new RecordingMutationPort(
      Map(
        "ambiguous-then-retryable" -> Left(
          PortFailure.OutcomeUnknown("response lost after send")
        )
      )
    )
    val ports = MutationEffects(port)
    val handler = new MisclassifyingAtMostHandler("ambiguous-then-retryable")
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(RefTo[TestAccount]("acc-ambiguous-truth"), "misclassified")
            )
          )
          _ <- worker.tick
          redispatched <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          assertEquals(port.observedMutations.map(_._1), List("ambiguous-then-retryable"))
          assertEquals(redispatched, None)
          assert(te.status.isInstanceOf[EffectStatus.NeedsManualReconciliation])
          assertEquals(handler.reconciliationRequirements.size, 1)
          te.status match
            case EffectStatus.NeedsManualReconciliation(parkReason, reason, _) =>
              assertEquals(parkReason, ManualParkReason.Unconsultable(ParkCause.NoAnswer))
              assert(reason.contains("response lost after send"), reason)
            case other => fail(s"expected NeedsManualReconciliation, got $other")
      }
    yield ()

  test("provider-idempotent ambiguity overrides Retryable but keeps stable-key retry semantics"):
    val port = new RecordingMutationPort(
      Map(
        "keyed-ambiguous" -> Left(
          PortFailure.OutcomeUnknown("keyed response lost")
        )
      )
    )
    val ports = MutationEffects(port)
    val handler = new MisclassifyingProviderHandler("keyed-ambiguous")
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("TestEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              TestEffectRequested(RefTo[TestAccount]("acc-keyed-ambiguous"), "misclassified")
            )
          )
          _ <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          assert(te.status.isInstanceOf[EffectStatus.Retrying])
          assertEquals(port.observedMutations, List("keyed-ambiguous" -> te.providerIdempotencyKey))
          assertEquals(handler.reconciliationRequirements.size, 0)
      }
    yield ()

  test("definitely-not-sent overrides handler Right and cannot append provider success"):
    val port = new RecordingMutationPort(
      Map("not-sent-but-right" -> Left(PortFailure.NotSent("connect refused")))
    )
    val ports = MutationEffects(port)
    val handler = new FalseSuccessHandler("not-sent-but-right")
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(RefTo[TestAccount]("acc-not-sent-truth"), "false success")
            )
          )
          _ <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          assert(te.status.isInstanceOf[EffectStatus.Retrying])
          assert(!te.status.isInstanceOf[EffectStatus.Sent])
          assertEquals(te.attempts.size, 1)
          assertEquals(port.observedMutations.map(_._1), List("not-sent-but-right"))
      }
    yield ()

  private def tickAcrossRetryWindow(
      port: RecordingMutationPort,
      handler: MutationHandler[AtMostEffectRequested]
  ): IO[(TrackedEffect, Option[RefTo[TrackedJob]], RawDb)] =
    val ports = MutationEffects(port)
    val guard = summon[EffectOperationGuard[MutationEffects]]
    mutationOpts(ports, handler).flatMap(opts =>
      Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("AtMostEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(RefTo[TestAccount]("acc-at-most-once"), "at-most-once request")
            )
          )
          _ <- worker.tick
          _ = clockRef.addAndGet(60_000L)
          redispatched <- worker.tick
          state <- runtime.state.map(rowsInMemory)
        yield (soleTrackedEffect(state), redispatched, state)
      }
    )

  private def settleKnownAnswer(
      payload: String,
      handler: MutationHandler[AtMostEffectRequested]
  ): IO[(RecordingMutationPort, TrackedEffect, Option[RefTo[TrackedJob]], RawDb)] =
    val declined = TestRefusal.Refused("amount too small")
    val port = new RecordingMutationPort(Map(payload -> Left(PortFailure.Known(declined))))
    tickAcrossRetryWindow(port, handler).map((effect, redispatched, state) =>
      (port, effect, redispatched, state)
    )

  test("a port's known error ends the effect without another provider call however relabeled"):
    List[(String, MutationHandler[AtMostEffectRequested])](
      "known-then-not-sent" -> new MisclassifyingAtMostHandler("known-then-not-sent"),
      "known-then-success" -> new FalseSuccessHandler("known-then-success"),
      "known-then-throw" -> new ThrowAfterSuccessHandler("known-then-throw")
    ).foldLeft(IO.unit) { case (previous, (payload, handler)) =>
      previous *> settleKnownAnswer(payload, handler).map { (port, effect, redispatched, _) =>
        assertEquals(port.observedMutations.map(_._1), List(payload), payload)
        assertEquals(redispatched, None, payload)
        assertEquals(effect.attempts.size, 1, payload)
        effect.status match
          case EffectStatus.Failed(reason, _, None) =>
            assert(reason.contains("answered with a known error"), reason)
          case other => fail(s"$payload: expected Failed without a known error, got $other")
      }
    }

  test("a port's known error the handler passes on is final and read back typed"):
    val handler = new SucceedingMutationHandler[AtMostEffectRequested]("known-passed-on")
    settleKnownAnswer("known-passed-on", handler).map { (port, effect, redispatched, state) =>
      assertEquals(port.observedMutations.map(_._1), List("known-passed-on"))
      assertEquals(redispatched, None)
      assertEquals(effect.attempts.size, 1)
      assertEquals(
        state.trackedEffects[AtMostEffectRequested].failed.map(_.knownError),
        List(Some(TestRefusal.Refused("amount too small")))
      )
    }

  test("provider success followed by a handler throw settles Sent with local failure"):
    val port = new RecordingMutationPort
    val handler = new ThrowAfterSuccessHandler("success-then-throw")
    tickAcrossRetryWindow(port, handler).map { (effect, redispatched, _) =>
      assert(effect.status.isInstanceOf[EffectStatus.Sent])
      assert(effect.localCompletionFailure.exists(_.reason.contains("handler threw")))
      assertEquals(redispatched, None)
      assertEquals(port.observedMutations.map(_._1), List("success-then-throw"))
    }

  test("a fatal error after at-most-once provider success settles Sent without another call"):
    val port = new RecordingMutationPort
    val handler = new ThrowAfterSuccessHandler(
      "success-then-fatal",
      new StackOverflowError("handler overflowed after provider success")
    )
    tickAcrossRetryWindow(port, handler).map { (effect, redispatched, _) =>
      assertEquals(port.observedMutations.map(_._1), List("success-then-fatal"))
      val sentAt = effect.status match
        case EffectStatus.Sent(at) => at
        case other => fail(s"expected Sent, got $other")
      assertEquals(effect.attempts.map(_.outcome), List(Some(AttemptOutcome.Succeeded(sentAt))))
      assertEquals(
        effect.localCompletionFailure.map(_.reason),
        Some(
          "registered provider call succeeded, but handler threw: " +
            "StackOverflowError: handler overflowed after provider success"
        )
      )
      assertEquals(redispatched, None)
      assertEquals(handler.reconciliationRequirements.size, 0)
    }

  test("provider success then a throw with an unreadable message settles Sent"):
    final class UnreadableCrash extends RuntimeException:
      override def getMessage: String = throw new IllegalStateException("message unavailable")
    val port = new RecordingMutationPort
    val handler = new ThrowAfterSuccessHandler("success-then-unreadable", new UnreadableCrash)
    tickAcrossRetryWindow(port, handler).map { (effect, redispatched, _) =>
      assertEquals(port.observedMutations.map(_._1), List("success-then-unreadable"))
      assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status)
      assertEquals(
        effect.localCompletionFailure.map(_.reason),
        Some("registered provider call succeeded, but handler threw: UnreadableCrash")
      )
      assertEquals(redispatched, None)
      assertEquals(handler.terminalFailures.size(), 0)
    }

  test("a fatal error inside an at-most-once provider call parks it without another call"):
    val port = new RecordingMutationPort(
      thrownByPayload = Map("fatal-inside-call" -> new LinkageError("provider SDK failed to link"))
    )
    val handler = new SucceedingMutationHandler[AtMostEffectRequested]("fatal-inside-call")
    val parkedReason =
      "at-most-once provider outcome unknown; automatic retry is forbidden: " +
        "registered provider call threw: LinkageError: provider SDK failed to link"
    tickAcrossRetryWindow(port, handler).map { (effect, redispatched, _) =>
      assertEquals(port.observedMutations.map(_._1), List("fatal-inside-call"))
      effect.status match
        case EffectStatus.NeedsManualReconciliation(parkReason, reason, _) =>
          assertEquals(
            (parkReason, reason),
            (ManualParkReason.Unconsultable(ParkCause.NoAnswer), parkedReason)
          )
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertEquals(effect.attempts.size, 1)
      assertEquals(redispatched, None)
      assertEquals(
        handler.reconciliationRequirements.toArray(Array.empty[ReconciliationRequired]).toList,
        List(
          ReconciliationRequired(
            ManualParkReason.Unconsultable(ParkCause.NoAnswer),
            parkedReason,
            1,
            EffectDeliveryMode.AtMostOnce
          )
        )
      )
    }

  test("a provider call that throws an unreadable exception keeps the outcome unknown"):
    final class UnreadableFailure extends RuntimeException:
      override def getMessage: String = throw new IllegalStateException("message unavailable")
    def settle[E <: EffectRequested[TestRefusal]](request: E)(using
        meta: EffectRequestedMeta[E]
    ): IO[(RecordingMutationPort, MutationHandler[E], TrackedEffect, Option[RefTo[TrackedJob]])] =
      val port =
        new RecordingMutationPort(thrownByPayload = Map("unreadable" -> UnreadableFailure()))
      val ports = MutationEffects(port)
      val handler = new SucceedingMutationHandler[E]("unreadable")
      mutationOpts(ports, handler).flatMap(opts =>
        Runtime.create(opts).use { runtime =>
          for
            (clockRef, clockIo) <- fakeClock
            worker = effectJobWorkerWithEffects(
              runtime,
              Map(meta.effectType -> handler),
              ports,
              summon[EffectOperationGuard[MutationEffects]],
              clockIo
            )
            _ <- runtime.append(EffectRequested.toDraft(request))
            _ <- worker.tick
            _ = clockRef.addAndGet(3_600_000L)
            redispatched <- worker.tick
            state <- runtime.state
          yield (port, handler, soleTrackedEffect(state), redispatched)
        }
      )
    for
      (atMostPort, atMostHandler, parked, atMostRedispatched) <- settle(
        AtMostEffectRequested(RefTo[TestAccount]("acc-1"), "x")
      )
      (keyedPort, _, retried, keyedRedispatched) <- settle(firstAccountRequest)
    yield
      assertEquals(atMostPort.observedMutations, List("unreadable" -> None))
      parked.status match
        case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
          assertEquals(parkReason, ManualParkReason.Unconsultable(ParkCause.NoAnswer))
        case other => fail(s"expected NeedsManualReconciliation, got $other")
      assertEquals(atMostRedispatched, None)
      assertEquals(atMostHandler.reconciliationRequirements.size, 1)
      val key = Some(retried.id.value)
      assertEquals(keyedPort.observedMutations, List("unreadable" -> key, "unreadable" -> key))
      assert(keyedRedispatched.nonEmpty)
      assertEquals(
        retried.attempts.map(_.outcome.exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown])),
        List(true, true)
      )

  test("idempotency conflict overrides handler Retryable and parks every delivery mode"):
    val port = new RecordingMutationPort(
      Map(
        "idempotency-conflict" -> Left(
          PortFailure.KeyConflict("stable key was used with another payload")
        )
      )
    )
    val ports = MutationEffects(port)
    val handler = new MisclassifyingProviderHandler("idempotency-conflict")
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("TestEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              TestEffectRequested(RefTo[TestAccount]("acc-key-conflict"), "misclassified")
            )
          )
          _ <- worker.tick
          redispatched <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          assert(te.status.isInstanceOf[EffectStatus.NeedsManualReconciliation])
          assertEquals(redispatched, None)
          assertEquals(handler.reconciliationRequirements.size, 1)
      }
    yield ()

  test("adversarial: a separately captured raw port is outside the registered-registry fence"):
    val port = new RecordingMutationPort
    val ports = MutationEffects(port)
    val handler = new UnsupportedRawPortHandler(port)
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("TestEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              TestEffectRequested(RefTo[TestAccount]("acc-raw-trust-boundary"), "adversarial")
            )
          )
          _ <- worker.tick
          state <- runtime.state
        yield
          // Arbitrary Scala can retain raw objects or call SDKs directly; Marcel is not a JVM
          // sandbox. Only the supplied registry value is wrapped, so this unsupported handler can
          // perform one unobserved mutation plus its one permitted registered mutation. This test
          // fixes the residual trust boundary in place and keeps the public contract honest.
          val te = soleTrackedEffect(state)
          assertEquals(
            port.observedMutations,
            List(
              "raw-outside-boundary" -> te.providerIdempotencyKey,
              "registered-inside-boundary" -> te.providerIdempotencyKey
            )
          )
          assert(te.status.isInstanceOf[EffectStatus.Sent])
          assertEquals(handler.reconciliationRequirements.size, 0)
      }
    yield ()

  test("adversarial: moving wrapped calls to a Future thread loses the attempt scope"):
    val port = new RecordingMutationPort
    val ports = MutationEffects(port)
    val handler = new UnsupportedFutureHopHandler
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("TestEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              TestEffectRequested(RefTo[TestAccount]("acc-future-hop-boundary"), "adversarial")
            )
          )
          _ <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          assertEquals(
            port.observedMutations,
            List("future-hop-A" -> Some(te.id.value), "future-hop-B" -> Some(te.id.value))
          )
          assert(te.status.isInstanceOf[EffectStatus.Sent])
      }
    yield ()

  test("adversarial: one guarded port call cannot count multiple mutations inside its Live body"):
    val raw = new RecordingMutationPort
    val ports = MutationEffects(new CompositeMutationPort(raw))
    val handler = new OneMutationHandler
    val guard = summon[EffectOperationGuard[MutationEffects]]
    for
      opts <- mutationOpts(ports, handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("TestEffectRequested" -> handler),
            ports,
            guard,
            clockIo
          )
          _ <- runtime.append(
            EffectRequested.toDraft(
              TestEffectRequested(RefTo[TestAccount]("acc-composite-live-boundary"), "adversarial")
            )
          )
          _ <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          assertEquals(
            raw.observedMutations,
            List(
              "only-inner-A" -> te.providerIdempotencyKey,
              "only-inner-B" -> te.providerIdempotencyKey
            ),
            "the wrapper counts one public API call, not arbitrary mutations inside the Live body"
          )
          assert(te.status.isInstanceOf[EffectStatus.Sent])
          assertEquals(handler.reconciliationRequirements.size, 0)
      }
    yield ()

  test(
    "handler runs with its capability's idempotencyKey = TrackedEffect id (stable across retries)"
  ):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val seenKeys = new ConcurrentLinkedQueue[Option[String]]()
        val handler = new EffectHandler[Any, Unit, TestEffectRequested, TestRefusal]:
          override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)
          def callProvider(req: TestEffectRequested, ctx: EffectCtx, ports: Unit)(using
              cap: marcel.effects.NonIdempotentWriteEffect
          ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
            withConstantCompletion:
              seenKeys.add(cap.idempotencyKey): Unit
              if seenKeys.size < 2 then Left(PortFailure.NotSent("blip")) else Right(Nil)
          def onTerminalFailure(
              req: TestEffectRequested,
              ctx: EffectCtx,
              failure: TerminalFailure[TestRefusal]
          )(using
              db: TypedDb[Any]
          ): List[EventDraft] = Nil
          def onNeedsManualReconciliation(
              req: TestEffectRequested,
              ctx: EffectCtx,
              required: ReconciliationRequired
          )(using db: TypedDb[Any]): List[EventDraft] = Nil
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- runtime.append(
            EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-1"), "x"))
          )
          _ <- worker.tick
          _ <- IO.delay(clockRef.addAndGet(10000L))
          _ <- worker.tick
          state <- runtime.state
        yield
          val te = soleTrackedEffect(state)
          val keys = seenKeys.toArray(Array.empty[Option[String]]).toList
          assertEquals(keys.size, 2)
          assertEquals(keys(0), Some(te.id.value), "key must be the TrackedEffect id")
          assertEquals(keys(1), Some(te.id.value), "key must be STABLE across retries")
      }
    yield ()

  test("a handler that throws while nothing reached the provider fails at once, without retry"):
    def verify[E <: EffectRequested[TestRefusal]](
        request: E,
        registeredAnswerBeforeThrow: Option[PortFailure[TestRefusal]]
    )(using meta: EffectRequestedMeta[E]): IO[Unit] =
      val handler = new ThrowingHandler[E](registeredAnswerBeforeThrow)
      val label = s"${meta.deliveryMode} after $registeredAnswerBeforeThrow"
      val detail = registeredAnswerBeforeThrow match
        case None => "IllegalStateException: boom"
        case Some(_) =>
          "registered provider call took no effect, then handler threw: " +
            "IllegalStateException: boom"
      runTwoTicks(request, handler).map { ticks =>
        assertEquals(ticks.afterSecond, ticks.afterFirst, label)
        ticks.afterFirst.status match
          case EffectStatus.Failed(reason, _, None) => assertEquals(reason, detail, label)
          case other => fail(s"$label expected Failed, got $other")
        ticks.afterFirst.attempts.map(_.outcome) match
          case List(Some(AttemptOutcome.FailedAttempt(error, None, _, None))) =>
            assertEquals(error, detail, label)
          case other => fail(s"$label expected one failed attempt, got $other")
        assertEquals(handler.callCount.get(), 1, label)
        assertEquals(
          handler.terminalFailures.toArray(Array.empty[TerminalFailure[TestRefusal]]).toList,
          List(TerminalFailure.Unrunnable(detail)(1)),
          label
        )
        assertEquals(handler.reconciliationRequirements.size, 0, label)
      }
    val notSent = Some(PortFailure.NotSent("connect refused"))
    verify(firstAccountRequest, None) *>
      verify(AtMostEffectRequested(RefTo[TestAccount]("acc-1"), "x"), None) *>
      verify(firstAccountRequest, notSent) *>
      verify(AtMostEffectRequested(RefTo[TestAccount]("acc-1"), "x"), notSent)

  test("an effect handler interrupted before any provider call retries; a stack overflow fails"):
    val interrupted =
      new ThrowingHandler[TestEffectRequested](thrown = () => new InterruptedException("stop"))
    val overflowed =
      new ThrowingHandler[TestEffectRequested](thrown = () => new StackOverflowError("deep"))
    for
      afterInterrupt <- runTwoTicks(firstAccountRequest, interrupted)
      afterOverflow <- runTwoTicks(firstAccountRequest, overflowed)
    yield
      assert(
        afterInterrupt.afterFirst.status.isInstanceOf[EffectStatus.Retrying],
        afterInterrupt.afterFirst.status.toString
      )
      assertEquals(interrupted.callCount.get(), 2)
      afterOverflow.afterFirst.status match
        case EffectStatus.Failed("StackOverflowError: deep", _, None) => ()
        case other => fail(s"expected Failed, got $other")
      assertEquals(overflowed.callCount.get(), 1)

  test("a handler that throws after an unknown registered call keeps the outcome unknown"):
    val unknownAnswer = Some(PortFailure.OutcomeUnknown("response timeout after send"))
    val atMostOnceHandler = new ThrowingHandler[AtMostEffectRequested](unknownAnswer)
    for
      atMostOnce <- runTwoTicks(
        AtMostEffectRequested(RefTo[TestAccount]("acc-1"), "x"),
        atMostOnceHandler
      )
      providerIdempotent <- runTwoTicks(
        firstAccountRequest,
        new ThrowingHandler[TestEffectRequested](unknownAnswer)
      )
    yield
      val parked = atMostOnce.afterFirst
      assert(
        parked.status.isInstanceOf[EffectStatus.NeedsManualReconciliation],
        parked.status.toString
      )
      assertEquals(atMostOnce.afterSecond.status, parked.status)
      assertEquals(atMostOnceHandler.callCount.get(), 1)
      val retrying = providerIdempotent.afterFirst
      assert(retrying.status.isInstanceOf[EffectStatus.Retrying], retrying.status.toString)
      assert(
        retrying.attempts.head.outcome.exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown]),
        retrying.attempts.toString
      )

  test("a provider-idempotent throw after an earlier unknown outcome parks without failing"):
    final class UnknownThenThrowHandler extends MutationHandler[TestEffectRequested]:
      private val calls = new AtomicInteger(0)
      val terminalFailures = new ConcurrentLinkedQueue[TerminalFailure[TestRefusal]]()
      override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)

      def callProvider(req: TestEffectRequested, ctx: EffectCtx, ports: MutationEffects)(using
          cap: NonIdempotentWriteEffect
      ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
        withConstantCompletion:
          if calls.incrementAndGet() == 1 then ports.mutations.mutate_!("unknown").map(_ => Nil)
          else throw new IllegalStateException("handler crashed before calling")

      override def onTerminalFailure(
          req: TestEffectRequested,
          ctx: EffectCtx,
          failure: TerminalFailure[TestRefusal]
      )(using
          db: TypedDb[Any]
      ): List[EventDraft] =
        terminalFailures.add(failure): Unit
        Nil
    val port = new RecordingMutationPort(
      Map("unknown" -> Left(PortFailure.OutcomeUnknown("response timeout after send")))
    )
    val ports = MutationEffects(port)
    val handler = new UnknownThenThrowHandler
    mutationOpts(ports, handler).flatMap(opts =>
      Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = effectJobWorkerWithEffects(
            runtime,
            Map("TestEffectRequested" -> handler),
            ports,
            summon[EffectOperationGuard[MutationEffects]],
            clockIo
          )
          _ <- runtime.append(EffectRequested.toDraft(firstAccountRequest))
          _ <- worker.tick
          _ = clockRef.addAndGet(3_600_000L)
          _ <- worker.tick
          state <- runtime.state
        yield
          val effect = soleTrackedEffect(state)
          assertEquals(port.observedMutations, List("unknown" -> Some(effect.id.value)))
          effect.status match
            case EffectStatus.NeedsManualReconciliation(parkReason, reason, _) =>
              assertEquals(parkReason, ManualParkReason.Unconsultable(ParkCause.CannotRunHandler))
              assert(reason.contains("handler crashed before calling"), reason)
            case other => fail(s"expected NeedsManualReconciliation, got $other")
          assertEquals(handler.terminalFailures.size(), 0)
          assertEquals(handler.reconciliationRequirements.size, 1)
      }
    )

  // tick is a no-op when no work

  test("tick returns None when there's no ready work"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil)))
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          // No effect emitted, so nothing to dispatch
          dispatched <- worker.tick
        yield assertEquals(dispatched, None)
      }
    yield ()

  test("a duplicate execution for a terminal effect is rejected at write time"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil)))
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("TestEffectRequested" -> handler), clockIo)
          _ <- runtime.append(
            EffectRequested.toDraft(
              TestEffectRequested(RefTo[TestAccount]("acc-terminal-duplicate"), "once")
            )
          )
          _ <- worker.tick
          terminal <- runtime.state.map(soleTrackedEffect)
          duplicateId = RefTo[TrackedJob]("stale-duplicate-effect-job")
          requested <- runtime
            .appendInternal(
              List(envelope =>
                Event.JobRequested(
                  envelope,
                  duplicateId,
                  BuiltInJobTypes.EffectExecution,
                  EffectExecution(terminal.id).asJson,
                  terminal.context,
                  envelope.t,
                  "",
                  0,
                  principal = terminal.principal
                )
              ),
              principal = terminal.principal
            )
            .attempt
          state <- runtime.state
        yield
          requested match
            case Left(rejected: CommandRejectedError) =>
              assert(
                JobError.rejectionReason(rejected).contains("references terminal TrackedEffect"),
                JobError.rejectionReason(rejected)
              )
            case other => fail(s"expected the duplicate carrier to be rejected, got $other")
          assertEquals(handler.callCount.get(), 1)
          assertEquals(state.trackedJobs.all.find(_.id == duplicateId), None)
          assert(soleTrackedEffect(state).status.isInstanceOf[EffectStatus.Sent])
      }
    yield ()

  test("a duplicate execution for a parked effect is rejected at write time"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new AtMostAmbiguousHandler
        for
          (_, clockIo) <- fakeClock
          worker = effectJobWorker(runtime, Map("AtMostEffectRequested" -> handler), clockIo)
          _ <- runtime.append(
            EffectRequested.toDraft(
              AtMostEffectRequested(RefTo[TestAccount]("acc-parked-duplicate"), "once")
            )
          )
          _ <- worker.tick
          parked <- runtime.state.map(soleTrackedEffect)
          duplicateId = RefTo[TrackedJob]("stale-duplicate-parked-effect-job")
          requested <- runtime
            .appendInternal(
              List(envelope =>
                Event.JobRequested(
                  envelope,
                  duplicateId,
                  BuiltInJobTypes.EffectExecution,
                  EffectExecution(parked.id).asJson,
                  parked.context,
                  envelope.t,
                  "",
                  0,
                  principal = parked.principal
                )
              ),
              principal = parked.principal
            )
            .attempt
          state <- runtime.state
        yield
          requested match
            case Left(rejected: CommandRejectedError) =>
              assert(
                JobError.rejectionReason(rejected).contains("references terminal TrackedEffect"),
                JobError.rejectionReason(rejected)
              )
            case other => fail(s"expected the duplicate carrier to be rejected, got $other")
          assertEquals(handler.callCount.get(), 1)
          assertEquals(state.trackedJobs.all.find(_.id == duplicateId), None)
          assert(
            soleTrackedEffect(state).status.isInstanceOf[EffectStatus.NeedsManualReconciliation]
          )
      }
    yield ()

  // Unknown effectType

  test("unknown effect type is rejected before it can be left queued"):
    for
      base <- freshOpts
      opts = base.copy(effectHandlers = Nil)
      _ <- Runtime.create(opts).use { runtime =>
        for
          result <- runtime
            .append(EffectRequested.toDraft(TestEffectRequested(RefTo[TestAccount]("acc-1"), "x")))
            .attempt
          state <- runtime.state
        yield result match
          case Left(error: CommandRejectedError) =>
            assertEquals(
              error.errors.map(OperationError.code),
              List("EFFECT_HANDLER_UNREGISTERED")
            )
            assertEquals(
              state.getOrElse(EntityName("trackedEffect"), Map.empty).size,
              0,
              "rejected work must not create a tracked row"
            )
          case Left(other) => fail(s"unexpected error: $other")
          case Right(_) => fail("expected an unregistered effect to be rejected")
      }
    yield ()
