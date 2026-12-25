package marcel.test

import java.time.Instant

import marcel.effects.TestOnlyEffectCapabilities.given

import io.circe.syntax.*
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.effects.*
import munit.FunSuite
import marcel.test.ProviderPhase.withConstantCompletion
import marcel.i18n.TestMessages

class EffectHandlerSpec extends FunSuite:

  // EffectCtx

  test("EffectCtx exposes the persisted provider idempotency key"):
    val ctx = EffectCtx(
      trackedEffectId = RefTo[TrackedEffect]("te-abc"),
      attemptNumber = 1,
      startedAt = Instant.ofEpochMilli(100L),
      principal = JobPrincipal.unprivilegedSystem,
      providerIdempotencyKey = Some("te-abc"),
      i18n = marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
    )
    assertEquals(ctx.providerIdempotencyKey, Some("te-abc"))

  test("ctx.i18n is the renderer a handler writes its user-facing text with"):
    // The point of carrying the catalogs into EffectCtx: an email body is written in the app's
    // language, and the JVM has no ambient global to look one up from.
    val catalogs = new marcel.i18n.I18nCatalogs(
      marcel.i18n.Locales.frameworkDefault,
      Map(
        marcel.i18n.Locale.PtBr -> marcel.i18n.Catalog(
          marcel.i18n.Locale.PtBr,
          Map(
            "Your booking is confirmed, {name}" ->
              marcel.i18n.CatalogEntry.Text("Sua reserva está confirmada, {name}")
          ),
          Map.empty
        )
      ),
      marcel.i18n.CopyCatalog.empty
    )
    val ctx = EffectCtx(
      trackedEffectId = RefTo[TrackedEffect]("te-abc"),
      attemptNumber = 1,
      startedAt = Instant.ofEpochMilli(100L),
      principal = JobPrincipal.unprivilegedSystem,
      providerIdempotencyKey = Some("te-abc"),
      i18n = catalogs
    )
    assertEquals(
      ctx.i18n.default.render(
        TestMessages.text("Your booking is confirmed, {name}", "name" -> "Ana")
      ),
      "Sua reserva está confirmada, Ana"
    )

  case class Account(
      id: RefTo[Account],
      createdAt: Instant,
      updatedAt: Instant,
      label: String
  ) extends Entity[Account] derives MarcelCodec, MarcelEntity

  case class PingRequested(account: RefTo[Account], message: String)
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[PingRequested] =
    EffectRequested.captured[PingRequested](EffectDeliveryMode.ProviderIdempotent)

  // A handler that records the request it was called with for inspection.
  class CapturingHandler extends EffectHandler[Any, Any, PingRequested, TestRefusal]:
    var captured: Option[(PingRequested, EffectCtx)] = None
    var capturedFailure: Option[(PingRequested, EffectCtx, TerminalFailure[TestRefusal])] = None
    val providerCalls = new java.util.concurrent.atomic.AtomicInteger(0)
    def callProvider(req: PingRequested, ctx: EffectCtx, ports: Any)(using
        cap: marcel.effects.NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      providerCalls.incrementAndGet(): Unit
      captured = Some((req, ctx))
      Right(db =>
        val label = req.account.resolve(using db).map(_.label).getOrElse("missing")
        List(EventDraft.EntityCreated(EntityName("receipt"), Map("label" -> label.asJson)))
      )
    def onTerminalFailure(
        req: PingRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      capturedFailure = Some((req, ctx, failure))
      Nil
    def onNeedsManualReconciliation(
        req: PingRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  private val pingCtx = EffectCtx(
    RefTo[TrackedEffect]("te-1"),
    attemptNumber = 1,
    startedAt = Instant.EPOCH,
    principal = JobPrincipal.unprivilegedSystem,
    providerIdempotencyKey = Some("te-1"),
    i18n = marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
  )

  private def trackedPing(payload: io.circe.Json): TrackedEffect =
    TrackedEffect(
      id = RefTo[TrackedEffect]("te-1"),
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      effectType = "PingRequested",
      deliveryMode = EffectDeliveryMode.ProviderIdempotent,
      providerIdempotencyKey = Some("te-1"),
      payload = payload,
      context = Nil,
      status = EffectStatus.Queued,
      execution = ExecutionLink.Idle,
      attempts = Nil,
      localCompletionFailure = None,
      reconciledThroughAttempt = None,
      principalKind = JobPrincipalKind.System,
      principalActorId = None,
      principalSystemScope = AsyncWriteScope.none
    )

  private def accountState(label: String): RawDb =
    val account = Account(RefTo[Account]("acc-1"), Instant.EPOCH, Instant.EPOCH, label)
    val row = encodeAsMap(account) +
      (EntityRecord.CreatedAtField -> io.circe.Json.fromLong(0L)) +
      (EntityRecord.UpdatedAtField -> io.circe.Json.fromLong(0L))
    Map(EntityName("account") -> Map(Ref("acc-1") -> row))

  test("callProviderTracked runs the provider once and completes against the state it is given"):
    val h = new CapturingHandler
    val req = PingRequested(RefTo[Account]("acc-1"), "hello")
    val completion = h.callProviderTracked(trackedPing(req.asJson), pingCtx, ()) match
      case Right(local) => local
      case Left(error) => fail(s"expected the provider phase to succeed, got $error")
    assertEquals(h.captured.map(_._1), Some(req))
    assertEquals(h.captured.map(_._2.attemptNumber), Some(1))
    assertEquals(
      completion.drafts(TypedDb.detached(accountState("after"))),
      List(EventDraft.EntityCreated(EntityName("receipt"), Map("label" -> "after".asJson)))
    )
    assertEquals(
      completion.drafts(TypedDb.detached(Map.empty)),
      List(EventDraft.EntityCreated(EntityName("receipt"), Map("label" -> "missing".asJson)))
    )
    assertEquals(h.providerCalls.get(), 1)

  test("callProviderTracked reports an unreadable payload as unrunnable"):
    val h = new CapturingHandler
    val malformed = io.circe.Json.obj("nope" -> io.circe.Json.fromString("missing fields"))
    h.callProviderTracked(trackedPing(malformed), pingCtx, ()) match
      case Left(HandlerFailure.Unrunnable(msg)) =>
        assert(msg.contains("payload decode failed"), s"unexpected msg: $msg")
        assert(msg.contains("PingRequested"), s"msg should mention effect type: $msg")
      case other => fail(s"expected Unrunnable, got $other")
    assertEquals(h.captured, None, "handler shouldn't be called when decode fails")

  // EffectHandler.onTerminalFailureFromJson dispatch

  test("onTerminalFailureFromJson decodes the payload and the known error, then invokes the hook"):
    val h = new CapturingHandler
    val req = PingRequested(RefTo[Account]("acc-1"), "hello")
    val declined = TestRefusal.Refused("declined")
    val failure = TerminalFailure.Known(declined.asJson)(2)
    val drafts =
      h.onTerminalFailureFromJson(req.asJson, pingCtx, failure, TypedDb.detached(Map.empty))
    assertEquals(drafts, Right(Nil))
    assertEquals(h.capturedFailure, Some((req, pingCtx, TerminalFailure.Known(declined)(2))))
    assertEquals(h.capturedFailure.map(_._3.attempts), Some(2))

  test("onTerminalFailureFromJson hands the other failures over unchanged"):
    val req = PingRequested(RefTo[Account]("acc-1"), "hello")
    List[TerminalFailure[TestRefusal]](
      TerminalFailure.RetriesExhausted("timeout")(3),
      TerminalFailure.Unrunnable("corrupt")(0),
      TerminalFailure.ConfirmedByOperator("bank statement shows no charge")(2)
    ).foreach: expected =>
      val h = new CapturingHandler
      val failure: TerminalFailure[io.circe.Json] = expected match
        case TerminalFailure.RetriesExhausted(detail) =>
          TerminalFailure.RetriesExhausted(detail)(expected.attempts)
        case TerminalFailure.Unrunnable(detail) =>
          TerminalFailure.Unrunnable(detail)(expected.attempts)
        case TerminalFailure.ConfirmedByOperator(explanation) =>
          TerminalFailure.ConfirmedByOperator(explanation)(expected.attempts)
        case TerminalFailure.Known(_) => fail("not a pass-through case")
      val _ = h.onTerminalFailureFromJson(req.asJson, pingCtx, failure, TypedDb.detached(Map.empty))
      assertEquals(h.capturedFailure, Some((req, pingCtx, expected)))
      assertEquals(h.capturedFailure.map(_._3.attempts), Some(expected.attempts))

  test("onTerminalFailureFromJson reports a payload it cannot decode as unrunnable"):
    val h = new CapturingHandler
    val malformed = io.circe.Json.obj("nope" -> io.circe.Json.fromString("missing fields"))
    val failure = TerminalFailure.RetriesExhausted("x")(1)
    h.onTerminalFailureFromJson(malformed, pingCtx, failure, TypedDb.detached(Map.empty)) match
      case Left(HandlerFailure.Unrunnable(detail)) =>
        assert(detail.contains("payload decode failed"), detail)
      case other => fail(s"expected an unrunnable hook, got $other")
    assertEquals(h.capturedFailure, None, "hook shouldn't be called when decode fails")

  // groupKey default + override

  test("groupKey defaults to the first context ref's value"):
    val h = new CapturingHandler
    val r = PingRequested(RefTo[Account]("acc-xyz"), "hi")
    assertEquals(h.groupKey(r), "acc-xyz")

  test("groupKey returns empty string when context is empty"):
    case class NoRefRequested(payload: String) extends EffectRequested[TestRefusal]
        derives MarcelCodec
    given EffectRequestedMeta[NoRefRequested] =
      EffectRequested.captured[NoRefRequested](EffectDeliveryMode.ProviderIdempotent)

    class NoRefHandler extends EffectHandler[Any, Any, NoRefRequested, TestRefusal]:
      def callProvider(req: NoRefRequested, ctx: EffectCtx, ports: Any)(using
          cap: marcel.effects.NonIdempotentWriteEffect
      ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
        withConstantCompletion(Right(Nil))
      def onTerminalFailure(
          req: NoRefRequested,
          ctx: EffectCtx,
          failure: TerminalFailure[TestRefusal]
      )(using
          db: TypedDb[Any]
      ): List[EventDraft] = Nil
      def onNeedsManualReconciliation(
          req: NoRefRequested,
          ctx: EffectCtx,
          required: ReconciliationRequired
      )(using
          db: TypedDb[Any]
      ): List[EventDraft] = Nil

    val h = new NoRefHandler
    assertEquals(h.groupKey(NoRefRequested("blob")), "")

  // retryPolicy override

  test("retryPolicy default is RetryPolicy.default; override takes effect"):
    val h = new CapturingHandler
    assertEquals(h.retryPolicy, RetryPolicy.default)

    class TightHandler extends EffectHandler[Any, Any, PingRequested, TestRefusal]:
      override def retryPolicy: RetryPolicy = RetryPolicy.exponential(maxAttempts = 2)
      def callProvider(req: PingRequested, ctx: EffectCtx, ports: Any)(using
          cap: marcel.effects.NonIdempotentWriteEffect
      ) =
        withConstantCompletion(Right(Nil))
      def onTerminalFailure(
          req: PingRequested,
          ctx: EffectCtx,
          failure: TerminalFailure[TestRefusal]
      )(using
          db: TypedDb[Any]
      ): List[EventDraft] = Nil
      def onNeedsManualReconciliation(
          req: PingRequested,
          ctx: EffectCtx,
          required: ReconciliationRequired
      )(using
          db: TypedDb[Any]
      ): List[EventDraft] = Nil

    val tight = new TightHandler
    assertEquals(tight.retryPolicy.maxAttempts, 2)
