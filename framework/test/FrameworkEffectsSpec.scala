package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.Json
import marcel.auth.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.schema.*
import marcel.server.*
import marcel.effects.*
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.nio.file.Path
import java.time.LocalDate
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

final class RecordingProbeSender(failuresBeforeSuccess: Int = 0) extends ProbeSender derives Effect:
  private val callCount = new AtomicInteger(0)
  private val delivered = new ConcurrentLinkedQueue[String]()

  def send_!(
      message: String
  )(using NonIdempotentWriteEffect): Either[PortFailure[Nothing], String] =
    if callCount.incrementAndGet() <= failuresBeforeSuccess then
      Left(PortFailure.NotSent("probe unavailable"))
    else
      delivered.add(message): Unit
      Right(s"probe-$message")

  final def deliveredMessages: List[String] = delivered.asScala.toList
  final def calls: Int = callCount.get()

final case class MarcelProbeRequested(message: String) extends EffectRequested[TestRefusal]
    derives MarcelCodec

object MarcelProbeRequested:
  given EffectRequestedMeta[MarcelProbeRequested] =
    EffectRequested.captured[MarcelProbeRequested](EffectDeliveryMode.ProviderIdempotent)

final class MarcelProbeHandler(shouldSendTwice: Boolean = false)
    extends CapturedEffectHandler[Any, ProbePorts, MarcelProbeRequested, TestRefusal, String]:
  override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)

  def execute(req: MarcelProbeRequested, ctx: EffectCtx, ports: ProbePorts)(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[TestRefusal], String] =
    val first = ports.probeSender.send_!(req.message)
    if shouldSendTwice then
      val _ = ports.probeSender.send_!(s"${req.message}-again")
      first
    else first

  def onSucceeded(req: MarcelProbeRequested, ctx: EffectCtx, result: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
  def onSkipped(req: MarcelProbeRequested, ctx: EffectCtx, reason: String)(using db: TypedDb[Any]) =
    Nil
  def onTerminalFailure(
      req: MarcelProbeRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[TestRefusal]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
  def onNeedsManualReconciliation(
      req: MarcelProbeRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

final case class RequestProbeCommand(message: String) derives MarcelCodec

object RequestProbeCommand extends CommandSpec[Any, Any, RequestProbeCommand, Unit]:
  override val name = CommandName("__test.RequestProbe")
  def access: AccessRule[Any, Any, RequestProbeCommand, Unit] =
    AccessRule.public[Any, RequestProbeCommand]
  def validate(args: RequestProbeCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: RequestProbeCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object RequestProbeSystemHandler
    extends CommandHandler[Any, Any, Any, RequestProbeCommand, Unit](RequestProbeCommand),
      SystemHandlerMarker:
  def handle(args: RequestProbeCommand, proof: Unit, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(EffectRequested.toDraft(MarcelProbeRequested(args.message))))

object RequestProbeAppHandler
    extends CommandHandler[Any, Any, Any, RequestProbeCommand, Unit](RequestProbeCommand):
  def handle(args: RequestProbeCommand, proof: Unit, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(EffectRequested.toDraft(MarcelProbeRequested(args.message))))

object ScheduleProbeSystemHandler
    extends CommandHandler[Any, Any, Any, RequestProbeCommand, Unit](RequestProbeCommand),
      SystemHandlerMarker:
  def handle(args: RequestProbeCommand, proof: Unit, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(
      List(
        EventDraft.DelayedEmissionAfter(
          drafts = List(EffectRequested.toDraft(MarcelProbeRequested(args.message))),
          delayMs = 60_000L
        )
      )
    )

object RequestProbeMigration extends Migration[Any]:
  val date = LocalDate.of(2026, 10, 1)
  val slug = "request_probe"
  override def run(using
      db: TypedDb[Any],
      clock: Clock,
      random: Random,
      cap: ReadEffect
  ): List[EventDraft] =
    List(EffectRequested.toDraft(MarcelProbeRequested("from-migration")))

trait AppSender:
  def send_!(message: String)(using NonIdempotentWriteEffect): Either[PortFailure[Nothing], String]

final class RecordingAppSender extends AppSender derives Effect:
  private val delivered = new ConcurrentLinkedQueue[String]()

  def send_!(message: String)(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[Nothing], String] =
    delivered.add(message): Unit
    Right(s"app-$message")

  final def deliveredMessages: List[String] = delivered.asScala.toList

final case class AppPorts(appSender: AppSender)

final case class AppProbeRequested(message: String) extends EffectRequested[TestRefusal]
    derives MarcelCodec

object AppProbeRequested:
  given EffectRequestedMeta[AppProbeRequested] =
    EffectRequested.captured[AppProbeRequested](EffectDeliveryMode.ProviderIdempotent)

final class AppProbeHandler
    extends CapturedEffectHandler[Any, AppPorts, AppProbeRequested, TestRefusal, String]:
  def execute(req: AppProbeRequested, ctx: EffectCtx, ports: AppPorts)(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[TestRefusal], String] =
    ports.appSender.send_!(req.message)

  def onSucceeded(req: AppProbeRequested, ctx: EffectCtx, result: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
  def onSkipped(req: AppProbeRequested, ctx: EffectCtx, reason: String)(using db: TypedDb[Any]) =
    Nil
  def onTerminalFailure(
      req: AppProbeRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[TestRefusal]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
  def onNeedsManualReconciliation(
      req: AppProbeRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

final case class NamedProbeRequested(message: String) extends EffectRequested[TestRefusal]
    derives MarcelCodec

object NamedProbeRequested:
  given EffectRequestedMeta[NamedProbeRequested] =
    EffectRequested.captured[NamedProbeRequested](EffectDeliveryMode.ProviderIdempotent)

  def metaNamed(effectType: String): EffectRequestedMeta[NamedProbeRequested] =
    val derived = summon[EffectRequestedMeta[NamedProbeRequested]]
    new EffectRequestedMeta[NamedProbeRequested](
      effectType = effectType,
      deliveryMode = derived.deliveryMode,
      dataMode = derived.dataMode,
      preparedCodec = None,
      extractContext = derived.extractContext,
      encoder = derived.encoder,
      decoder = derived.decoder,
      knownErrorEncoder = derived.knownErrorEncoder,
      knownErrorDecoder = derived.knownErrorDecoder
    )

final class NamedProbeHandler(effectType: String)
    extends CapturedEffectHandler[Any, Any, NamedProbeRequested, TestRefusal, Unit](using
      NamedProbeRequested.metaNamed(effectType)
    ):
  def execute(req: NamedProbeRequested, ctx: EffectCtx, ports: Any)(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[TestRefusal], Unit] = Right(())
  def onSucceeded(req: NamedProbeRequested, ctx: EffectCtx, result: Unit)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
  def onSkipped(req: NamedProbeRequested, ctx: EffectCtx, reason: String)(using db: TypedDb[Any]) =
    Nil
  def onTerminalFailure(
      req: NamedProbeRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[TestRefusal]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
  def onNeedsManualReconciliation(
      req: NamedProbeRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

class FrameworkEffectsSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  private def freshDbPath: IO[Path] =
    IO(JFiles.createTempFile("framework-effects-spec-", ".db"))

  private def frameworkOnlyOptions(
      dbPath: Path,
      sender: ProbeSender,
      handler: MarcelProbeHandler = new MarcelProbeHandler
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      dbPath = dbPath,
      entities = Nil,
      commandPorts = CommandPortRegistry(()),
      ports = (),
      frameworkEffects = FrameworkEffects.of(List(handler), ProbePorts(sender)),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      startJobWorker = false
    )

  private def invokeProbe(
      runtime: Runtime[IO, Unit, Unit, ?],
      handler: CommandHandler[Any, Any, Any, RequestProbeCommand, Unit],
      message: String
  ): IO[List[Event]] =
    runtime.invoke(
      handler,
      RequestProbeCommand(message),
      clientReqId = ClientReqId(s"probe-$message")
    )

  private def rejectionCodes(io: IO[?]): IO[List[String]] =
    io.attempt.flatMap {
      case Left(error: CommandRejectedError) => IO.pure(error.errors.map(OperationError.code))
      case Left(other) => IO.raiseError(new AssertionError(s"unexpected error: $other", other))
      case Right(_) => IO.raiseError(new AssertionError("expected the write to be rejected"))
    }

  private def trackedEffects(state: RawDb): List[TrackedEffect] =
    state
      .getOrElse(EntityName("trackedEffect"), Map.empty)
      .values
      .toList
      .flatMap(row => TrackedEffectCodec.decodeFromMap(row).toOption)

  private def tickUntilIdle(
      workers: Runtime.HandDrivenWorkers[?],
      remainingTicks: Int = 10
  ): IO[Int] =
    if remainingTicks == 0 then IO.pure(0)
    else
      workers.effectsOnly.tick.flatMap {
        case None => IO.pure(0)
        case Some(_) => tickUntilIdle(workers, remainingTicks - 1).map(_ + 1)
      }

  private def realClock: IO[Instant] = WallClock.now

  private def requestAndDrain(
      opts: RuntimeOptions[Unit, Unit, Unit],
      message: String
  ): IO[(Int, List[TrackedEffect])] =
    Runtime.create(opts).use { runtime =>
      for
        _ <- invokeProbe(runtime, RequestProbeSystemHandler, message)
        dispatched <- tickUntilIdle(Runtime.handDrivenWorkers(runtime, opts, realClock))
        state <- runtime.state
      yield (dispatched, trackedEffects(state))
    }

  test("a system command's framework effect runs through the framework ports and records Sent"):
    val sender = new RecordingProbeSender
    for
      dbPath <- freshDbPath
      (dispatched, effects) <- requestAndDrain(frameworkOnlyOptions(dbPath, sender), "hello")
    yield
      assertEquals(dispatched, 1)
      assertEquals(sender.deliveredMessages, List("hello"))
      assertEquals(effects.map(_.effectType), List("MarcelProbeRequested"))
      assert(effects.head.status.isInstanceOf[EffectStatus.Sent], effects.head.status.toString)

  test("a retryable failure retries and the outcome history records both attempts"):
    val sender = new RecordingProbeSender(failuresBeforeSuccess = 1)
    for
      dbPath <- freshDbPath
      (_, effects) <- requestAndDrain(frameworkOnlyOptions(dbPath, sender), "retry-me")
    yield
      assertEquals(sender.calls, 2)
      assertEquals(sender.deliveredMessages, List("retry-me"))
      assertEquals(effects.head.attempts.size, 2)
      assert(effects.head.status.isInstanceOf[EffectStatus.Sent], effects.head.status.toString)

  test("replay after restart never re-executes a settled framework effect"):
    val sender = new RecordingProbeSender
    for
      dbPath <- freshDbPath
      opts = frameworkOnlyOptions(dbPath, sender)
      _ <- requestAndDrain(opts, "once")
      dispatchedAfterRestart <- Runtime.create(opts).use { runtime =>
        tickUntilIdle(Runtime.handDrivenWorkers(runtime, opts, realClock))
      }
    yield
      assertEquals(dispatchedAfterRestart, 0)
      assertEquals(sender.deliveredMessages, List("once"))
      assertEquals(sender.calls, 1)

  test("a framework effect pending across a restart passes boot, then runs once"):
    val sender = new RecordingProbeSender
    for
      dbPath <- freshDbPath
      opts = frameworkOnlyOptions(dbPath, sender)
      _ <- Runtime
        .create(opts)
        .use(runtime => invokeProbe(runtime, RequestProbeSystemHandler, "later"))
      dispatchedAfterRestart <- Runtime.create(opts).use { runtime =>
        tickUntilIdle(Runtime.handDrivenWorkers(runtime, opts, realClock))
      }
    yield
      assertEquals(dispatchedAfterRestart, 1)
      assertEquals(sender.deliveredMessages, List("later"))

  test("boot refuses a pending framework effect whose framework handler is gone"):
    for
      dbPath <- freshDbPath
      opts = frameworkOnlyOptions(dbPath, new RecordingProbeSender)
      _ <- Runtime.create(opts).use(runtime => invokeProbe(runtime, RequestProbeSystemHandler, "x"))
      attempt <- Runtime
        .create(opts.copy(frameworkEffects = FrameworkEffects.none))
        .use(_ => IO.unit)
        .attempt
    yield
      val failure = attempt.left.getOrElse(fail("expected boot to fail"))
      assert(
        clue(failure.getMessage).contains("requires missing effect handler 'MarcelProbeRequested'")
      )

  test("a second unsafe port call in one framework attempt is refused and the effect settles Sent"):
    val sender = new RecordingProbeSender
    for
      dbPath <- freshDbPath
      opts = frameworkOnlyOptions(dbPath, sender, new MarcelProbeHandler(shouldSendTwice = true))
      (_, effects) <- requestAndDrain(opts, "first")
    yield
      assertEquals(sender.deliveredMessages, List("first"))
      assertEquals(sender.calls, 1)
      assert(effects.head.status.isInstanceOf[EffectStatus.Sent], effects.head.status.toString)

  test("an app command requesting a framework effect is rejected as reserved"):
    for
      dbPath <- freshDbPath
      codes <- Runtime.create(frameworkOnlyOptions(dbPath, new RecordingProbeSender)).use {
        runtime => rejectionCodes(invokeProbe(runtime, RequestProbeAppHandler, "app"))
      }
    yield assertEquals(codes, List("EFFECT_TYPE_RESERVED"))

  test("a public append of a framework effect is rejected as reserved"):
    for
      dbPath <- freshDbPath
      codes <- Runtime.create(frameworkOnlyOptions(dbPath, new RecordingProbeSender)).use {
        runtime =>
          rejectionCodes(runtime.append(EffectRequested.toDraft(MarcelProbeRequested("raw"))))
      }
    yield assertEquals(codes, List("EFFECT_TYPE_RESERVED"))

  test("a system command cannot schedule a framework effect inside a delayed emission"):
    for
      dbPath <- freshDbPath
      codes <- Runtime.create(frameworkOnlyOptions(dbPath, new RecordingProbeSender)).use {
        runtime => rejectionCodes(invokeProbe(runtime, ScheduleProbeSystemHandler, "later"))
      }
    yield assertEquals(codes, List("EFFECT_TYPE_RESERVED"))

  test("a migration requesting a framework effect fails boot as reserved"):
    for
      dbPath <- freshDbPath
      opts = frameworkOnlyOptions(dbPath, new RecordingProbeSender)
        .copy(migrations = List(RequestProbeMigration))
      attempt <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield
      val failure = attempt.left.getOrElse(fail("expected boot to fail"))
      assert(clue(failure.getMessage).contains("EFFECT_TYPE_RESERVED"))

  test("a system command's framework effect is rejected when no framework handler is registered"):
    for
      dbPath <- freshDbPath
      opts = frameworkOnlyOptions(dbPath, new RecordingProbeSender)
        .copy(frameworkEffects = FrameworkEffects.none)
      codes <- Runtime.create(opts).use { runtime =>
        rejectionCodes(invokeProbe(runtime, RequestProbeSystemHandler, "x"))
      }
    yield assertEquals(codes, List("EFFECT_HANDLER_UNREGISTERED"))

  test("framework and app effects each run against their own ports"):
    val frameworkSender = new RecordingProbeSender
    val appSender = new RecordingAppSender
    for
      dbPath <- freshDbPath
      opts = RuntimeOptions[Unit, Unit, AppPorts](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = dbPath,
        entities = Nil,
        commandPorts = CommandPortRegistry(()),
        ports = AppPorts(appSender),
        effectHandlers = List(new AppProbeHandler),
        frameworkEffects = FrameworkEffects.of(
          List(new MarcelProbeHandler),
          ProbePorts(frameworkSender)
        ),
        effectOperationGuard = summon[EffectOperationGuard[AppPorts]],
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        startJobWorker = false
      )
      _ <- Runtime.create(opts).use { runtime =>
        val workers = Runtime.handDrivenWorkers(runtime, opts, realClock)
        for
          _ <- invokeProbe(runtime, RequestProbeSystemHandler, "framework-side")
          _ <- runtime.append(EffectRequested.toDraft(AppProbeRequested("app-side")))
          _ <- tickUntilIdle(workers)
        yield ()
      }
    yield
      assertEquals(frameworkSender.deliveredMessages, List("framework-side"))
      assertEquals(appSender.deliveredMessages, List("app-side"))

  test("an app effect type equal to a framework effect type fails boot"):
    for
      dbPath <- freshDbPath
      opts = frameworkOnlyOptions(dbPath, new RecordingProbeSender)
        .copy(effectHandlers = List(new NamedProbeHandler("MarcelProbeRequested")))
      attempt <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield
      val failure = attempt.left.getOrElse(fail("expected boot to fail"))
      assert(clue(failure.getMessage).contains("collides with a framework effect type"))

  test("an app effect type with the reserved prefix fails boot"):
    for
      dbPath <- freshDbPath
      opts = frameworkOnlyOptions(dbPath, new RecordingProbeSender)
        .copy(effectHandlers = List(new NamedProbeHandler("MarcelOtherRequested")))
      attempt <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield
      val failure = attempt.left.getOrElse(fail("expected boot to fail"))
      assert(clue(failure.getMessage).contains("reserved for framework effects"))

  test("isReservedEffectType reserves Marcel followed by an uppercase letter only"):
    assert(TrackedEffect.isReservedEffectType("MarcelPasswordResetEmailRequested"))
    assert(TrackedEffect.isReservedEffectType("MarcelX"))
    assert(!TrackedEffect.isReservedEffectType("MarceloNotified"))
    assert(!TrackedEffect.isReservedEffectType("MarcellaPaid"))
    assert(!TrackedEffect.isReservedEffectType("Marcel"))
    assert(!TrackedEffect.isReservedEffectType("marcelX"))
    assert(!TrackedEffect.isReservedEffectType("OrderShipped"))

  private def registryOf(
      frameworkTypes: List[String],
      appTypes: List[String]
  ): EffectHandlerRegistry[Any] =
    EffectHandlerRegistry[Any](
      appTypes.map(NamedProbeHandler(_)),
      FrameworkEffects.of(
        frameworkTypes.map(NamedProbeHandler(_)),
        ProbePorts(new RecordingProbeSender)
      )
    )

  test("registrationErrors accepts reserved framework types and ordinary app types"):
    assertEquals(
      registryOf(
        List("MarcelPasswordResetEmail"),
        List("OrderShipped", "MarceloNotified")
      ).registrationErrors,
      Nil
    )

  test("registrationErrors flags framework types that are unreserved or registered twice"):
    assertEquals(
      registryOf(List("PasswordResetEmail", "MarcelA", "MarcelA"), Nil).registrationErrors,
      List(
        EffectRegistrationError.FrameworkTypeDuplicated("MarcelA"),
        EffectRegistrationError.FrameworkTypeNotReserved("PasswordResetEmail")
      )
    )

  test("registrationErrors flags app types that repeat, collide, or take the reserved prefix"):
    assertEquals(
      registryOf(
        List("MarcelA"),
        List("Charge", "Charge", "MarcelA", "MarcelB")
      ).registrationErrors,
      List(
        EffectRegistrationError.AppTypeDuplicated("Charge"),
        EffectRegistrationError.AppTypeCollides("MarcelA"),
        EffectRegistrationError.AppTypeReserved("MarcelB")
      )
    )

  test("the registry resolves a type both sides register to the framework handler"):
    val frameworkHandler = NamedProbeHandler("MarcelA")
    val registry = EffectHandlerRegistry[Any](
      List(NamedProbeHandler("MarcelA")),
      FrameworkEffects.of(List(frameworkHandler), ProbePorts(new RecordingProbeSender))
    )
    assertEquals(registry.effectTypes, Set("MarcelA"))
    assert(registry.handlerFor("MarcelA").exists(_ eq frameworkHandler))

  private val shadowingUser = EntityDef[Json](
    name = EntityName("user"),
    fields = Map("label" -> FieldDef.Str(required = true))
  )

  test("an app entity shadowing a system entity fails boot"):
    for
      dbPath <- freshDbPath
      opts = frameworkOnlyOptions(dbPath, new RecordingProbeSender)
        .copy(entities = List(shadowingUser))
      attempt <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield
      val failure = attempt.left.getOrElse(fail("expected boot to fail"))
      assert(clue(failure.getMessage).contains("entity 'user' shadows a framework system entity"))

  test("an app Schema listing the framework's own User boots and replays on restart"):
    val policyAppliedUser = MarcelEntity
      .of[User]
      .withRecordPolicy(EntityRecordPolicy.currentState(EntityName("user"), durable = true))
    for
      dbPath <- freshDbPath
      plainOpts = frameworkOnlyOptions(dbPath, new RecordingProbeSender)
        .copy(entities = List(MarcelEntity.of[User]))
      _ <- Runtime.create(plainOpts).use(_ => IO.unit)
      replay <- Runtime.create(plainOpts).use_.attempt
      policyDbPath <- freshDbPath
      _ <- Runtime
        .create(plainOpts.copy(dbPath = policyDbPath, entities = List(policyAppliedUser)))
        .use(_ => IO.unit)
    yield assertEquals(replay, Right(()))

  test("SystemEntities.shadowingNames lists differently shaped app entities, sorted"):
    def appDef(name: String): EntityDef[Json] =
      EntityDef[Json](name = EntityName(name), fields = Map.empty)
    assertEquals(
      SystemEntities.shadowingNames(
        SystemEntities.defs,
        List(appDef("trackedJob"), appDef("invoice"), appDef("user"), appDef("user"))
      ),
      List(EntityName("trackedJob"), EntityName("user"))
    )
    assertEquals(
      SystemEntities.shadowingNames(
        SystemEntities.defs,
        List(appDef("invoice"), MarcelEntity.of[User])
      ),
      Nil
    )

  test("Runtime.shadowedSystemEntityNames also covers the JVM-only credential entity"):
    val credentialName = MarcelEntity.of[UserCredential].name
    assertEquals(
      Runtime.shadowedSystemEntityNames(
        List(EntityDef[Json](name = credentialName, fields = Map.empty))
      ),
      List(credentialName)
    )
