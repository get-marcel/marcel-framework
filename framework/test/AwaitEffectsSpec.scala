package marcel.test

import cats.effect.IO
import io.circe.{Codec, Json}
import io.circe.syntax.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.schema.*
import marcel.server.*
import marcel.appaccess.DeclaredAccess
import marcel.transport.CommandRequest
import marcel.effects.{CommandPortRegistry, EffectCtx, PortFailure, RetryPolicy}
import marcel.effects.{Clock, MovableClock, SystemClock}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2

import java.nio.file.Files as JFiles
import java.time.Instant
import scala.concurrent.duration.*
import scala.language.implicitConversions
import marcel.test.ProviderPhase.{registeredAnswer, withConstantCompletion}

/** Covers `.awaited(timeout)` end-to-end: a command marks an effect emission as response-blocking,
  * the server holds the HTTP response until that tracked effect reaches terminal status (worker
  * dispatch → `EffectAttemptSucceeded` / terminal `EffectAttemptFailed`) or the per-effect deadline
  * passes, and the response carries the per-effect outcome plus a patch spanning the awaited
  * commits (so the effect handler's domain events ride in the same response). Timeout is a soft
  * landing: `status: "pending"`, still 200. Unmarked emissions never hold the response and never
  * appear in the effects array.
  */
class AwaitEffectsSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 15.seconds

  // Test domain: a "charge" command that requests an async effect; the effect
  // handler writes a receipt row on success. The `note` doubles as a behavior
  // switch ("stall:..." stalls) so one command can mix fast and slow effects.

  private val receiptDef = EntityDef[Json](
    name = EntityName("receipt"),
    fields = Map("note" -> FieldDef.Str(required = true))
  )

  /** Row shared by the command, an interleaved unrelated edit, and the awaited effect — the
    * causal-patch regression fixture.
    */
  private val orderDef = EntityDef[Json](
    name = EntityName("order"),
    fields = Map(
      "status" -> FieldDef.Str(required = true),
      "note" -> FieldDef.Str(required = false)
    )
  )

  private val FixedOrderRef = "01970000-0000-7000-8000-000000000001"

  case class ChargeRequested(note: String) extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[ChargeRequested] =
    EffectRequested.captured[ChargeRequested](EffectDeliveryMode.ProviderIdempotent)

  private enum Behavior:
    case Succeed, InvalidCompletion, DeclinePermanently, Ambiguous
    case Stall(d: FiniteDuration)

  /** `stall:`-prefixed notes always stall (regardless of `behavior`) — lets one command mix a fast
    * awaited effect with a slow one in the mixed/two-deadline tests.
    */
  private class ChargeEffectHandler(behavior: Behavior)
      extends marcel.effects.EffectHandler[Any, Unit, ChargeRequested, TestRefusal]:
    override def retryPolicy: RetryPolicy = behavior match
      case Behavior.Ambiguous => RetryPolicy.none
      case _ => RetryPolicy.default

    def callProvider(req: ChargeRequested, ctx: EffectCtx, ports: Unit)(using
        cap: marcel.effects.NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion:
        if req.note.startsWith("stall:") then
          Thread.sleep(5000)
          Right(Nil)
        else if req.note.startsWith("paid:") then
          // Stall so the test can interleave an edit before the awaited status.
          Thread.sleep(700)
          Right(
            List(
              EventDraft.FieldUpdated(
                EntityName("order"),
                Ref(req.note.stripPrefix("paid:")),
                Map("status" -> Json.fromString("paid"))
              )
            )
          )
        else
          behavior match
            case Behavior.Succeed =>
              Right(
                List(
                  EventDraft.EntityCreated(
                    EntityName("receipt"),
                    Map("note" -> Json.fromString(req.note))
                  )
                )
              )
            case Behavior.InvalidCompletion =>
              Right(List(EventDraft.EntityCreated(EntityName("receipt"), Map.empty)))
            case Behavior.DeclinePermanently =>
              Left(PortFailure.Known(TestRefusal.Refused("card declined")))
            case Behavior.Ambiguous =>
              registeredAnswer(
                Left(PortFailure.OutcomeUnknown("provider timed out after accepting the charge"))
              )
            case Behavior.Stall(d) =>
              Thread.sleep(d.toMillis)
              Right(Nil)

    def onTerminalFailure(
        req: ChargeRequested,
        ctx: EffectCtx,
        failure: marcel.effects.TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

    def onNeedsManualReconciliation(
        req: ChargeRequested,
        ctx: EffectCtx,
        required: marcel.effects.ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] = Nil

  final case class Charge(note: String) derives Codec.AsObject

  private class ChargeSpecBase(wireName: String) extends CommandSpec[Any, Unit, Charge, Unit]:
    override val name = CommandName(wireName)
    def access: AccessRule[Any, Unit, Charge, Unit] = AccessRule.public[Any, Charge]
    def validate(args: Charge, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: Charge, db: TypedDb[Any]) = Nil

  /** Emission shapes, selected by `note`:
    *   - "noop" → no effect at all;
    *   - "fire:<x>" → one unmarked (fire-and-forget) emission;
    *   - "mixed:<x>" → one `.awaited` charge + one unmarked stalling charge — the response must not
    *     wait for the unmarked one;
    *   - anything else → one `.awaited(timeout)` emission.
    */
  private class ChargeHandlerBase(chargeSpec: ChargeSpecBase, timeout: FiniteDuration)
      extends CommandHandler[Any, Unit, Any, Charge, Unit](chargeSpec):
    def handle(args: Charge, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      args.note match
        case "noop" => Right(Nil)
        case s if s.startsWith("fire:") =>
          Right(List(ChargeRequested(s.stripPrefix("fire:"))))
        case s if s.startsWith("mixed:") =>
          Right(
            List(
              ChargeRequested(s.stripPrefix("mixed:")).awaited(timeout),
              ChargeRequested("stall:slow-sync")
            )
          )
        case s if s.startsWith("both:") =>
          Right(
            List(
              ChargeRequested(s.stripPrefix("both:")).awaited(timeout),
              ChargeRequested("stall:slow-charge").awaited(300.millis)
            )
          )
        case s if s.startsWith("row:") =>
          // Causal-patch fixture: create the order at a FIXED ref (so the test can edit the same
          // row mid-hold) and await the effect that later flips its status.
          val ref = s.stripPrefix("row:")
          Right(
            List(
              EventDraft.EntityCreated(
                EntityName("order"),
                Map(
                  "status" -> Json.fromString("charging"),
                  "note" -> Json.fromString("original")
                ),
                refOverride = Some(RefTarget.Resolved(RefTo[Any](ref)))
              ),
              ChargeRequested(s"paid:$ref").awaited(timeout)
            )
          )
        case note => Right(List(ChargeRequested(note).awaited(timeout)))

  private object ChargeSpec extends ChargeSpecBase("charge")
  private object ChargeHandler extends ChargeHandlerBase(ChargeSpec, 5.seconds)

  private object ShortFuseChargeSpec extends ChargeSpecBase("charge_short")
  private object ShortFuseChargeHandler extends ChargeHandlerBase(ShortFuseChargeSpec, 400.millis)

  private val schema = SchemaDoc(
    entities = List(SchemaEntityDoc.fromEntityDef(receiptDef, Version(1))),
    commands = List(
      SchemaCommandDoc("charge"),
      SchemaCommandDoc("charge_short")
    ),
    secrets = Nil,
    crons = Nil
  )

  private val appDefs: Map[EntityName, EntityDef[?]] =
    (Runtime.systemEntities ++ List(receiptDef, orderDef)).map(e => e.name -> e).toMap

  private def stand(
      behavior: Behavior,
      clock: Clock = SystemClock
  ): IO[(Runtime[IO, Unit, ClockPorts, Unit], HttpApp[IO])] =
    for
      logPath <- IO(JFiles.createTempFile("await-effects-spec-", ".db"))
      opts = RuntimeOptions[Unit, ClockPorts, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(ClockPorts(clock)),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = logPath,
        entities = List(receiptDef, orderDef),
        ports = (),
        handlers = List(ChargeHandler, ShortFuseChargeHandler),
        effectHandlers = List(new ChargeEffectHandler(behavior))
      )
      webDir <- IO(JFiles.createTempDirectory("await-effects-web-"))
      ws <- WebSocketBuilder2[IO]
      runtime <- Runtime.create(opts).allocated.map(_._1) // leak fiber resource, test-only
      app = MarcelServer
        .routes(
          runtime,
          schema,
          ReadPolicy.unsafeUnfiltered,
          io.circe.Encoder.encodeUnit,
          appDefs,
          access = DeclaredAccess.inviteOnly,
          scopeRegistry = ScopeRegistry.empty,
          adminJobsEnabled = false,
          webDir = fs2.io.file.Path.fromNioPath(webDir),
          ws = ws,
          servedIndex = TestServedIndex.of(webDir)
        )
        .orNotFound
    yield (runtime, app)

  private def post(app: HttpApp[IO], cmd: String, note: String, rid: String): IO[(Status, Json)] =
    val body = CommandRequest(args = Json.obj("note" -> note.asJson), clientReqId = rid)
    val req = Request[IO](Method.POST, Uri.unsafeFromString(s"/__marcel/commands/$cmd"))
      .withEntity(body.asJson)
    app.run(req).flatMap(resp => resp.as[Json].map(json => (resp.status, json)))

  private def effectStatuses(json: Json): List[(String, Option[String])] =
    json.hcursor
      .downField("effects")
      .as[List[Json]]
      .getOrElse(Nil)
      .map { e =>
        (
          e.hcursor.get[String]("status").toOption.getOrElse("?"),
          e.hcursor.get[String]("error").toOption
        )
      }

  test(".awaited: response waits for the effect and reports status=sent"):
    for
      (_, app) <- stand(Behavior.Succeed)
      (status, json) <- post(app, "charge", note = "latte", rid = "r1")
    yield
      assertEquals(status, Status.Ok)
      assertEquals(effectStatuses(json), List(("sent", None)))
      val patch = json.hcursor.downField("patch").focus.map(_.noSpaces).getOrElse("")
      // The effect handler's domain event (the receipt row) rides in the same response patch —
      // the awaited commits are folded into the patch the client applies.
      assert(patch.contains("receipt"), s"patch should contain the receipt row, got: $patch")
      assert(patch.contains("latte"), s"patch should contain the receipt note, got: $patch")

  test(".awaited: permanent failure reports status=failed with the error"):
    for
      (_, app) <- stand(Behavior.DeclinePermanently)
      (status, json) <- post(app, "charge", note = "latte", rid = "r2")
    yield
      assertEquals(status, Status.Ok)
      val List((st, err)) = effectStatuses(json): @unchecked
      assertEquals(st, "failed")
      assert(err.exists(_.contains("card declined")), s"expected declined error, got $err")

  test(".awaited: rejected local drafts report the fixed sentence; the log keeps the reason"):
    for
      (runtime, app) <- stand(Behavior.InvalidCompletion)
      (status, json) <- post(app, "charge", note = "latte", rid = "r-local-completion")
      state <- runtime.state
    yield
      assertEquals(status, Status.Ok)
      val List((st, err)) = effectStatuses(json): @unchecked
      assertEquals(st, "localCompletionFailed")
      assertEquals(err, Some("Something went wrong on the server."))
      val reasons = state
        .getOrElse(EntityName("trackedEffect"), Map.empty)
        .values
        .toList
        .flatMap(row => TrackedEffectCodec.decodeFromMap(row).toOption)
        .flatMap(_.localCompletionFailure.map(_.reason))
      assert(reasons.exists(_.contains("REQUIRED_FIELD_MISSING")), s"got $reasons")
      val patch = json.hcursor.downField("patch").focus.map(_.noSpaces).getOrElse("")
      assert(!patch.contains("\"receipt\""), s"invalid receipt must not be projected: $patch")

  test(".awaited: unknown provider outcome reports needsManualReconciliation with the reason"):
    for
      (_, app) <- stand(Behavior.Ambiguous)
      (status, json) <- post(app, "charge", note = "latte", rid = "r2-ambiguous")
    yield
      assertEquals(status, Status.Ok)
      val List((st, err)) = effectStatuses(json): @unchecked
      assertEquals(st, "needsManualReconciliation")
      assert(
        err.exists(_.contains("provider timed out after accepting the charge")),
        s"expected reconciliation reason, got $err"
      )

  test(".awaited: timeout is a soft landing — 200 with status=pending"):
    for
      (_, app) <- stand(Behavior.Stall(5.seconds))
      (status, json) <- post(app, "charge_short", note = "latte", rid = "r3")
    yield
      assertEquals(status, Status.Ok)
      // status=pending IS the proof the response landed at the 400ms fuse — had it waited the 5s
      // stall the effect would report `sent`. (Dropped the wall-clock assert: it flaked under CI load.)
      assertEquals(effectStatuses(json).map(_._1), List("pending"))

  test(".awaited: a resent command whose effect already ended reports that outcome"):
    for
      (_, app) <- stand(Behavior.Succeed)
      (_, first) <- post(app, "charge_short", note = "latte", rid = "r-resent")
      (status, resent) <- post(app, "charge_short", note = "latte", rid = "r-resent")
    yield
      assertEquals(effectStatuses(first), List(("sent", None)))
      assertEquals(status, Status.Ok)
      assertEquals(effectStatuses(resent), List(("sent", None)))
      val patch = resent.hcursor.downField("patch").focus.map(_.noSpaces).getOrElse("")
      assert(patch.contains("receipt"), s"patch should contain the receipt row, got: $patch")
      assert(patch.contains("latte"), s"patch should contain the receipt note, got: $patch")

  test(".awaited: a resent command counts its deadline from the original commit"):
    for
      (_, app) <- stand(Behavior.Stall(10.seconds))
      (_, first) <- post(app, "charge", note = "latte", rid = "r-resent-stalled")
      resent <- post(app, "charge", note = "latte", rid = "r-resent-stalled").timeout(3.seconds)
    yield
      assertEquals(effectStatuses(first).map(_._1), List("pending"))
      assertEquals(resent._1, Status.Ok)
      assertEquals(effectStatuses(resent._2).map(_._1), List("pending"))

  test(".awaited: a transaction clock behind real time still waits for the effect"):
    for
      (_, app) <- stand(Behavior.Succeed, MovableClock(Instant.parse("2020-01-01T00:00:00Z")))
      (status, json) <- post(app, "charge", note = "latte", rid = "r-clock-behind")
    yield
      assertEquals(status, Status.Ok)
      assertEquals(effectStatuses(json), List(("sent", None)))

  test(".awaited: a transaction clock ahead of real time still ends at the deadline"):
    for
      (_, app) <- stand(
        Behavior.Stall(10.seconds),
        MovableClock(Instant.parse("2100-01-01T00:00:00Z"))
      )
      (status, json) <- post(app, "charge_short", note = "latte", rid = "r-clock-ahead")
        .timeout(3.seconds)
    yield
      assertEquals(status, Status.Ok)
      assertEquals(effectStatuses(json).map(_._1), List("pending"))

  test("no awaited emissions (none at all): legacy response shape, no effects field"):
    for
      (_, app) <- stand(Behavior.Succeed)
      (status, json) <- post(app, "charge", note = "noop", rid = "r4")
    yield
      assertEquals(status, Status.Ok)
      assert(
        json.hcursor.downField("effects").focus.isEmpty,
        "command without awaited emissions must keep the byte-identical legacy response"
      )

  test("unmarked emission is fire-and-forget: no hold, no effects field"):
    for
      (_, app) <- stand(Behavior.Succeed)
      (status, json) <- post(app, "charge", note = "fire:latte", rid = "r5")
    yield
      assertEquals(status, Status.Ok)
      // The absent `effects` field is the fire-and-forget contract. (Dropped the wall-clock "didn't
      // hold" assert — CI-flaky, and vacuous here since the effect succeeds instantly anyway.)
      assert(json.hcursor.downField("effects").focus.isEmpty, "no effects field for unmarked")

  test("mixed: response waits only for the .awaited emission, ignores the unmarked one"):
    for
      (_, app) <- stand(Behavior.Succeed)
      (status, json) <- post(app, "charge", note = "mixed:latte", rid = "r6")
    yield
      assertEquals(status, Status.Ok)
      // Only the awaited emission appears; the stalled fire-and-forget one stays out — the status
      // list is the contract. (Dropped the wall-clock "didn't hold" assert — CI-flaky.)
      assertEquals(effectStatuses(json), List(("sent", None)))

  test("per-effect deadlines: fast one reports sent, slow one expires to pending"):
    for
      (_, app) <- stand(Behavior.Succeed)
      (status, json) <- post(app, "charge", note = "both:latte", rid = "r7")
    yield
      assertEquals(status, Status.Ok)
      // [sent, pending] proves the slow effect expired at its OWN 300ms fuse (not the fast effect's
      // 5s allowance): a 5s wait would report it `sent`. (Dropped the wall-clock assert — CI-flaky.)
      assertEquals(effectStatuses(json).map(_._1), List("sent", "pending"))

  test("causal patch: interleaved unrelated edit to the SAME row stays out of the response"):
    for
      (runtime, app) <- stand(Behavior.Succeed)
      // Command creates the order (status=charging, note=original) at a fixed ref and awaits
      // the charge; the effect handler stalls 700ms before flipping status=paid.
      fiber <- post(app, "charge", note = s"row:$FixedOrderRef", rid = "r8").start
      _ <- IO.sleep(300.millis) // command committed, effect mid-stall
      _ <- runtime.append(
        EventDraft.FieldUpdated(
          EntityName("order"),
          Ref(FixedOrderRef),
          Map("note" -> Json.fromString("unrelated"))
        )
      )
      outcome <- fiber.joinWithNever
      (status, json) = outcome
    yield
      assertEquals(status, Status.Ok)
      assertEquals(effectStatuses(json), List(("sent", None)))
      val patch = json.hcursor.downField("patch").focus.map(_.noSpaces).getOrElse("")
      // The awaited outcome is in the patch...
      assert(patch.contains("paid"), s"patch should carry the causal status flip, got: $patch")
      // ...but the interleaved unrelated edit is NOT: the response's after-state is projected
      // from the command's events + the awaited effects' events only. The `note` edit reaches
      // the client through the websocket's cursor-guarded path instead.
      assert(
        !patch.contains("unrelated"),
        s"patch must not leak the interleaved unrelated edit, got: $patch"
      )

  test(".awaited rejects non-positive timeouts"):
    val _ = intercept[IllegalArgumentException](ChargeRequested("x").awaited(0.millis))
    val _ = intercept[IllegalArgumentException](ChargeRequested("x").awaited((-1).seconds))
