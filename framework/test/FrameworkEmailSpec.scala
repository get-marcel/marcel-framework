package marcel.test

import cats.effect.IO
import io.circe.Encoder
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.values.*
import marcel.effects.*
import munit.CatsEffectSuite
import scalatags.Text.Frag
import scalatags.Text.all.*

import java.nio.file.Files as JFiles
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

final class ScriptedEmailSender(outcomes: List[Either[PortFailure[EmailError], EmailMessageId]])
    extends EmailSender derives Effect:
  private val remaining = new AtomicReference(outcomes)

  def send_!(
      to: Email,
      subject: String,
      html: Frag,
      text: String,
      from: Option[Email]
  )(using NonIdempotentWriteEffect): Either[PortFailure[EmailError], EmailMessageId] =
    remaining.getAndUpdate(_.drop(1)).headOption.getOrElse(Right(EmailMessageId("scripted-id")))

final case class MarcelTestEmailRequested(to: String) extends EffectRequested[FrameworkEmailError]
    derives MarcelCodec

object MarcelTestEmailRequested:
  given EffectRequestedMeta[MarcelTestEmailRequested] =
    EffectRequested.captured[MarcelTestEmailRequested](EffectDeliveryMode.ProviderIdempotent)

final case class RequestTestEmailCommand(to: String) derives MarcelCodec

object RequestTestEmailCommand extends CommandSpec[Any, Any, RequestTestEmailCommand, Unit]:
  override val name = CommandName("__test.RequestTestEmail")
  def access: AccessRule[Any, Any, RequestTestEmailCommand, Unit] =
    AccessRule.public[Any, RequestTestEmailCommand]
  def validate(
      args: RequestTestEmailCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: RequestTestEmailCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object RequestTestEmailSystemHandler
    extends CommandHandler[Any, Any, Any, RequestTestEmailCommand, Unit](RequestTestEmailCommand),
      SystemHandlerMarker:
  def handle(args: RequestTestEmailCommand, proof: Unit, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(EffectRequested.toDraft(MarcelTestEmailRequested(args.to))))

final case class MarcelAtMostOnceEmailRequested(to: String)
    extends EffectRequested[FrameworkEmailError] derives MarcelCodec

object MarcelAtMostOnceEmailRequested:
  given EffectRequestedMeta[MarcelAtMostOnceEmailRequested] =
    EffectRequested.captured[MarcelAtMostOnceEmailRequested](EffectDeliveryMode.AtMostOnce)

final class MarcelAtMostOnceEmailHandler
    extends FrameworkEmailEffectHandler[MarcelAtMostOnceEmailRequested]:
  def message(
      req: MarcelAtMostOnceEmailRequested,
      ctx: EffectCtx
  ): Either[FrameworkEmailError, FrameworkEmailMessage] =
    Right(FrameworkEmailMessage(Email.unsafe(req.to), "Never", p("never"), "never"))
  def onSucceeded(req: MarcelAtMostOnceEmailRequested, ctx: EffectCtx, result: EmailMessageId)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
  def onSkipped(req: MarcelAtMostOnceEmailRequested, ctx: EffectCtx, reason: String)(using
      db: TypedDb[Any]
  ) = Nil
  def onTerminalFailure(
      req: MarcelAtMostOnceEmailRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[FrameworkEmailError]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

final class MarcelTestEmailHandler extends FrameworkEmailEffectHandler[MarcelTestEmailRequested]:
  val terminalFailures = new ConcurrentLinkedQueue[TerminalFailure[FrameworkEmailError]]()

  override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)

  def message(
      req: MarcelTestEmailRequested,
      ctx: EffectCtx
  ): Either[FrameworkEmailError, FrameworkEmailMessage] =
    Right(FrameworkEmailMessage(Email.unsafe(req.to), "Reset", p("hello"), "hello"))

  def onSucceeded(req: MarcelTestEmailRequested, ctx: EffectCtx, result: EmailMessageId)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
  def onSkipped(req: MarcelTestEmailRequested, ctx: EffectCtx, reason: String)(using
      db: TypedDb[Any]
  ) = Nil
  def onTerminalFailure(
      req: MarcelTestEmailRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[FrameworkEmailError]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] =
    terminalFailures.add(failure): Unit
    Nil

class FrameworkEmailSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  private def run(
      sender: EmailSender,
      handler: MarcelTestEmailHandler
  ): IO[TrackedEffect] =
    val dbPath = JFiles.createTempFile("framework-email-spec-", ".db")
    val opts = RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      dbPath = dbPath,
      entities = Nil,
      commandPorts = CommandPortRegistry(()),
      ports = (),
      frameworkEffects =
        FrameworkEffects.of(List(handler), FrameworkEffectPorts(emailSender = sender)),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      startJobWorker = false
    )
    def ticks(workers: Runtime.HandDrivenWorkers[?], remaining: Int): IO[Unit] =
      if remaining == 0 then IO.unit
      else
        workers.effectsOnly.tick.flatMap {
          case None => IO.unit
          case Some(_) => ticks(workers, remaining - 1)
        }
    Runtime.create(opts).use { runtime =>
      val workers = Runtime.handDrivenWorkers(runtime, opts, WallClock.now)
      for
        _ <- runtime.invoke(
          RequestTestEmailSystemHandler,
          RequestTestEmailCommand("ana@x.com"),
          clientReqId = ClientReqId("test-email")
        )
        _ <- ticks(workers, 10)
        state <- runtime.state
      yield state
        .getOrElse(EntityName("trackedEffect"), Map.empty)
        .values
        .toList
        .flatMap(row => TrackedEffectCodec.decodeFromMap(row).toOption)
        .head
    }

  test("a framework email handler sends through the framework email port"):
    val fake = new FakeEmailSender
    for effect <- run(fake, new MarcelTestEmailHandler)
    yield
      assertEquals(fake.sent.map(_.to.value), List("ana@x.com"))
      assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)

  test("a transient failure retries and then sends"):
    val sender = new ScriptedEmailSender(
      List(
        Left(PortFailure.NotSent("connection refused")),
        Right(EmailMessageId("id-1"))
      )
    )
    for effect <- run(sender, new MarcelTestEmailHandler)
    yield
      assertEquals(effect.attempts.size, 2)
      assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)

  private def lastOutcome(effect: TrackedEffect): Option[AttemptOutcome] =
    effect.attempts.lastOption.flatMap(_.outcome)

  test("a provider refusal no retry can fix ends after one attempt as a refused failure"):
    val handler = new MarcelTestEmailHandler
    for effect <- run(
        new ScriptedEmailSender(
          List(Left(PortFailure.Known(EmailError.Other("restricted_api_key", "refused"))))
        ),
        handler
      )
    yield
      assertEquals(effect.attempts.size, 1)
      assert(effect.status.isInstanceOf[EffectStatus.Failed], effect.status.toString)
      assert(lastOutcome(effect).exists(_.isInstanceOf[AttemptOutcome.FailedAttempt]))
      val refusal = FrameworkEmailError.Email(EmailError.Other("restricted_api_key", "refused"))
      assertEquals(handler.terminalFailures.asScala.toList, List(TerminalFailure.Known(refusal)(1)))
      effect.status match
        case EffectStatus.Failed(_, _, Some(knownError)) =>
          assertEquals(knownError.as[FrameworkEmailError], Right(refusal))
        case other => fail(s"expected a Failed status carrying the known error, got $other")

  test("a transient failure that exhausts its retries ends Failed as retries exhausted"):
    val handler = new MarcelTestEmailHandler
    val sender = new ScriptedEmailSender(
      List.fill(3)(Left(PortFailure.NotSent("connection refused")))
    )
    for effect <- run(sender, handler)
    yield
      assertEquals(effect.attempts.size, 3)
      assert(effect.status.isInstanceOf[EffectStatus.Failed], effect.status.toString)
      assert(lastOutcome(effect).exists(_.isInstanceOf[AttemptOutcome.FailedAttempt]))
      assertEquals(
        handler.terminalFailures.asScala.toList,
        List(TerminalFailure.RetriesExhausted("connection refused")(3))
      )

  test("an idempotency conflict ends Failed with an unknown outcome and runs no terminal hook"):
    val handler = new MarcelTestEmailHandler
    val sender = new ScriptedEmailSender(List(Left(PortFailure.KeyConflict("conflict"))))
    for effect <- run(sender, handler)
    yield
      effect.status match
        case EffectStatus.Failed(reason, _, None) => assert(reason.contains("conflict"), reason)
        case other => fail(s"expected Failed, got $other")
      assert(lastOutcome(effect).exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown]))
      assertEquals(handler.terminalFailures.asScala.toList, Nil)

  test("an unknown outcome that exhausts its retries ends Failed and runs no terminal hook"):
    val handler = new MarcelTestEmailHandler
    val sender = new ScriptedEmailSender(
      List.fill(3)(Left(PortFailure.OutcomeUnknown("connection reset")))
    )
    for effect <- run(sender, handler)
    yield
      assertEquals(effect.attempts.size, 3)
      assert(effect.status.isInstanceOf[EffectStatus.Failed], effect.status.toString)
      assert(lastOutcome(effect).exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown]))
      assertEquals(handler.terminalFailures.asScala.toList, Nil)

  test("an unknown outcome followed by not-sent attempts ends Failed and runs no terminal hook"):
    val handler = new MarcelTestEmailHandler
    val sender = new ScriptedEmailSender(
      Left(PortFailure.OutcomeUnknown("connection reset")) ::
        List.fill(2)(Left(PortFailure.NotSent("connection refused")))
    )
    for effect <- run(sender, handler)
    yield
      effect.status match
        case EffectStatus.Failed("connection refused", _, None) => ()
        case other => fail(s"expected Failed, got $other")
      effect.attempts.map(_.outcome) match
        case List(
              Some(_: AttemptOutcome.OutcomeUnknown),
              Some(AttemptOutcome.FailedAttempt("connection refused", None, _, None)),
              Some(AttemptOutcome.FailedAttempt("connection refused", None, _, None))
            ) =>
          ()
        case other => fail(s"expected an unknown attempt, then two failed ones, got $other")
      assertEquals(handler.terminalFailures.asScala.toList, Nil)

  test("a framework email handler cannot declare at-most-once delivery"):
    val failure = intercept[IllegalArgumentException](new MarcelAtMostOnceEmailHandler)
    assert(failure.getMessage.contains("ProviderIdempotent"), failure.getMessage)

  test("platform email is unavailable on the unconfigured port"):
    assert(!FrameworkEffectPorts.unconfigured.isPlatformEmailAvailable)
    assert(
      !FrameworkEffects
        .production(FrameworkEffectPorts.unconfigured, AppAccessFixtures.invitationLinks)
        .isPlatformEmailAvailable
    )

  test("production framework effects register reset, first-password, and invitation emails"):
    val production =
      FrameworkEffects.production(
        FrameworkEffectPorts.unconfigured,
        AppAccessFixtures.invitationLinks
      )
    assertEquals(
      production.handlers.map(_.meta.effectType).toSet,
      Set(
        "MarcelPasswordResetEmailRequested",
        "MarcelFirstPasswordEmailRequested",
        "MarcelInvitationEmailRequested"
      )
    )

  test("every production framework email gives up within 15 s of waiting"):
    val production =
      FrameworkEffects.production(
        FrameworkEffectPorts.unconfigured,
        AppAccessFixtures.invitationLinks
      )
    production.handlers.foreach(handler =>
      assertEquals(
        FixedDraw.highest.waitMillisAfterEachAttempt(handler.retryPolicy, attempts = 5),
        List(Some(1_000L), Some(2_000L), Some(4_000L), Some(8_000L), None),
        handler.meta.effectType
      )
      assertEquals(
        FixedDraw.lowest.waitMillisAfterEachAttempt(handler.retryPolicy, attempts = 5),
        List(Some(500L), Some(1_000L), Some(2_000L), Some(4_000L), None),
        handler.meta.effectType
      )
    )
    assertEquals(production.handlers.size, 3)

  test("platform email is unavailable without framework effects"):
    assert(!FrameworkEffects.none.isPlatformEmailAvailable)

  test("platform email is available through a fake, which counts as configured"):
    val ports = FrameworkEffectPorts(new FakeEmailSender)
    assert(ports.isPlatformEmailAvailable)
    assert(
      FrameworkEffects.production(ports, AppAccessFixtures.invitationLinks).isPlatformEmailAvailable
    )

  test("platform email is available through a configured platform sender"):
    val settings = PlatformEmailSettings(
      ResendApiKey.parse("re_k").getOrElse(fail("no key")),
      Email.unsafe("noreply@getmarcel.app")
    )
    val sender = PlatformEmailSender.of(
      Some(settings),
      "Salon",
      ResendApiClient.default()
    )
    assert(FrameworkEffectPorts(sender).isPlatformEmailAvailable)
