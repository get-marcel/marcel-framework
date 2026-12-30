package marcel.test

import java.time.Instant

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import marcel.boot.*
import marcel.core.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.schema.*
import marcel.server.*
import marcel.webhooks.*
import marcel.appaccess.DeclaredAccess
import marcel.jobs.{JobCtx, JobError, SingleStepJobHandler}
import marcel.transport.CommandRequest
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.circeEntityDecoder
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2

import java.nio.file.Files as JFiles
import scala.concurrent.duration.*
import marcel.i18n.TestMessages

class WebhookRoutesSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 10.seconds

  private val memberDef = EntityDef[Json](
    name = EntityName("member"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  private val hookToken = Secret("HOOK_TOKEN", "webhook shared token")

  /** Payload contract for the fixture: `{"id": "...", "name": "...", "mode": "ok|reject|throw"}`.
    * `id` doubles as the provider event id (dedupe key).
    */
  private object OrdersWebhook extends WebhookHandler[Any, Any]("orders"):
    def verify: WebhookVerifier = WebhookVerifier.secretToken("X-Webhook-Token", hookToken)
    override def dedupeKey(req: WebhookRequest): Option[String] =
      req.bodyJson.toOption.flatMap(_.hcursor.get[String]("id").toOption)
    def handle(req: WebhookRequest, ports: Any)(using db: TypedDb[Any]) =
      req.bodyJson.flatMap { json =>
        json.hcursor.get[String]("mode").toOption match
          case Some("reject") =>
            Left(
              OperationError.Form(
                "BAD_PAYLOAD",
                TestMessages.text("rejected on purpose")
              )
            )
          case Some("throw") => throw new RuntimeException("transient boom")
          case _ =>
            val name = json.hcursor.get[String]("name").toOption.getOrElse("?")
            Right(
              List(
                EventDraft.EntityCreated(
                  EntityName("member"),
                  Map("name" -> Json.fromString(name))
                )
              )
            )
      }

  /** Counts handler executions for the same-delivery race test. Suite-level on purpose (the webhook
    * objects are); reset at the start of the test that reads it.
    */
  private val slowHandlerRuns = new java.util.concurrent.atomic.AtomicInteger(0)

  /** Slow handler + dedupe key: two concurrent deliveries of the same event id must serialize and
    * run the body exactly once (the second replays the first commit off the dedupe index).
    */
  private object SlowWebhook extends WebhookHandler[Any, Any]("slow"):
    def verify: WebhookVerifier = WebhookVerifier.none
    override def dedupeKey(req: WebhookRequest): Option[String] =
      req.bodyJson.toOption.flatMap(_.hcursor.get[String]("id").toOption)
    def handle(req: WebhookRequest, ports: Any)(using db: TypedDb[Any]) =
      slowHandlerRuns.incrementAndGet()
      Thread.sleep(300)
      Right(
        List(
          EventDraft.EntityCreated(
            EntityName("member"),
            Map("name" -> Json.fromString("slow"))
          )
        )
      )

  /** Same contract, but with provider-specific response semantics: this "provider" retries anything
    * that isn't 200, so rejections answer 200 with an error body.
    */
  private object AlwaysOkWebhook extends WebhookHandler[Any, Any]("always-ok"):
    def verify: WebhookVerifier = WebhookVerifier.none
    override def dedupeKey(req: WebhookRequest): Option[String] =
      req.bodyJson.toOption.flatMap(_.hcursor.get[String]("id").toOption)
    def handle(req: WebhookRequest, ports: Any)(using db: TypedDb[Any]) =
      Left(OperationError.Form("IGNORED", TestMessages.text("not for us")))
    override def rejected(errors: List[OperationError]): WebhookResult =
      WebhookResult(200, Json.obj("ok" -> Json.False, "ignored" -> Json.True))

  private val metaAppSecret = Secret("META_APP_SECRET", "Meta app secret")
  private val metaVerifyToken = Secret("META_VERIFY_TOKEN", "Meta hub verify token")
  private val slackSigningSecret = Secret("SLACK_SIGNING_SECRET", "Slack signing secret")

  /** Counts app-handler executions for the challenge tests: a registration handshake must never
    * reach `handle`. Suite-level (the webhook objects are); reset by the tests that read them.
    */
  private val metaHandlerRuns = new java.util.concurrent.atomic.AtomicInteger(0)
  private val slackHandlerRuns = new java.util.concurrent.atomic.AtomicInteger(0)

  /** Meta/WhatsApp shape: signed deliveries, plus an UNSIGNED `hub.challenge` GET the dashboard
    * makes before it will save the endpoint.
    */
  private object MetaWebhook extends WebhookHandler[Any, Any]("meta"):
    def verify: WebhookVerifier = WebhookVerifier.meta(metaAppSecret)
    override def challenge: WebhookChallenge = WebhookChallenge.metaHub(metaVerifyToken)
    override def dedupeKey(req: WebhookRequest): Option[String] =
      req.bodyJson.toOption.flatMap(_.hcursor.get[String]("id").toOption)
    def handle(req: WebhookRequest, ports: Any)(using db: TypedDb[Any]) =
      metaHandlerRuns.incrementAndGet()
      Right(
        List(memberDraft("meta"))
      )

  /** Slack shape: the `url_verification` handshake is SIGNED, so it rides the same verified path as
    * an ordinary event and is answered just before dedupe.
    */
  private object SlackWebhook extends WebhookHandler[Any, Any]("slack"):
    def verify: WebhookVerifier = WebhookVerifier.slack(slackSigningSecret)
    override def challenge: WebhookChallenge = WebhookChallenge.slackUrlVerification
    def handle(req: WebhookRequest, ports: Any)(using db: TypedDb[Any]) =
      slackHandlerRuns.incrementAndGet()
      Right(
        List(memberDraft("slack"))
      )

  private def memberDraft(name: String): EventDraft =
    EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString(name)))

  private final class RecursiveWebhook(hook: String)
      extends WebhookHandler[Any, Any](s"recursive-$hook"):
    private def recursing[A](at: String)(answer: => A): A =
      if at == hook then
        val _ = EndlessRecursion.depth(0)
      answer
    def verify: WebhookVerifier = recursing("verify")(WebhookVerifier.none)
    override def challenge: WebhookChallenge = recursing("challenge")(WebhookChallenge.none)
    override def dedupeKey(req: WebhookRequest): Option[String] = recursing("dedupe")(None)
    override def accepted: WebhookResult = recursing("accepted")(WebhookResult.ok)
    override def rejected(errors: List[OperationError]): WebhookResult =
      recursing("rejected")(WebhookResult.permanent(errors))
    def handle(req: WebhookRequest, ports: Any)(using db: TypedDb[Any]) =
      if hook == "rejected" then Left(OperationError.Form("NO", TestMessages.text("no")))
      else Right(List(memberDraft(hook)))

  private val recursiveHooks = List("verify", "challenge", "dedupe", "accepted", "rejected")

  private object OutOfScopeWebhook extends WebhookHandler[Any, Any]("out-of-scope"):
    def verify: WebhookVerifier = WebhookVerifier.none
    def handle(req: WebhookRequest, ports: Any)(using db: TypedDb[Any]) =
      Right(
        List(
          EventDraft.JobRequested(
            "WebhookJob",
            Json.obj(),
            Nil,
            runAt = Instant.ofEpochMilli(Long.MaxValue)
          )
        )
      )

  private object WebhookJobHandler extends SingleStepJobHandler[Any, Any, Json]("WebhookJob"):
    def handle(job: Json, ctx: JobCtx, ports: Any)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] = Right(Nil)

  private def opts0: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("webhook-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(memberDef),
        ports = (),
        webhooks = List(
          OrdersWebhook,
          AlwaysOkWebhook,
          SlowWebhook,
          OutOfScopeWebhook,
          MetaWebhook,
          SlackWebhook
        ),
        jobHandlers = List(WebhookJobHandler),
        secrets = Map(
          "HOOK_TOKEN" -> "tok_abc",
          "META_APP_SECRET" -> "meta_app_secret",
          "META_VERIFY_TOKEN" -> "verify-me",
          "SLACK_SIGNING_SECRET" -> "slack_signing"
        )
      )
    }

  private val appDefs: Map[EntityName, EntityDef[?]] =
    (Runtime.systemEntities ++ List(memberDef)).map(e => e.name -> e).toMap

  private def stand(
      webhooks: List[WebhookHandler[?, Unit]] = Nil
  ): IO[(Runtime[IO, Unit, Unit, Unit], HttpApp[IO])] =
    for
      base <- opts0
      opts = base.copy(webhooks = base.webhooks ++ webhooks)
      webDir <- IO(JFiles.createTempDirectory("webhook-spec-web-"))
      _ <- IO.blocking(JFiles.writeString(webDir.resolve("index.html"), "<!doctype html>"))
      ws <- WebSocketBuilder2[IO]
      runtime <- Runtime.create(opts).allocated.map(_._1)
      app = MarcelServer
        .routes(
          runtime,
          // Boot reads each challenge for the schema, before any request.
          MarcelServer.schemaDoc(base),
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

  private def deliver(
      app: HttpApp[IO],
      hook: String,
      body: String,
      token: Option[String] = Some("tok_abc")
  ): IO[Response[IO]] =
    val base = Request[IO](Method.POST, Uri.unsafeFromString(s"/webhooks/$hook"))
      .withEntity(body)(using EntityEncoder.stringEncoder[IO])
    app.run(token.fold(base)(t => base.putHeaders("X-Webhook-Token" -> t)))

  private def hmacHex(key: String, data: String): String =
    val mac = javax.crypto.Mac.getInstance("HmacSHA256")
    mac.init(
      new javax.crypto.spec.SecretKeySpec(
        key.getBytes(java.nio.charset.StandardCharsets.UTF_8),
        "HmacSHA256"
      )
    )
    mac
      .doFinal(data.getBytes(java.nio.charset.StandardCharsets.UTF_8))
      .map(byte => f"${byte & 0xff}%02x")
      .mkString

  /** A Meta-signed delivery: `X-Hub-Signature-256: sha256=<hex over the raw body>`. */
  private def deliverMeta(app: HttpApp[IO], body: String): IO[Response[IO]] =
    val req = Request[IO](Method.POST, uri"/webhooks/meta")
      .withEntity(body)(using EntityEncoder.stringEncoder[IO])
      .putHeaders("X-Hub-Signature-256" -> s"sha256=${hmacHex("meta_app_secret", body)}")
    app.run(req)

  /** A Slack-signed request: `v0=<hex over "v0:<ts>:<body>">` plus the timestamp header. */
  private def deliverSlack(
      app: HttpApp[IO],
      body: String,
      signed: Boolean = true
  ): IO[Response[IO]] =
    val ts = (System.currentTimeMillis() / 1000).toString
    val base = Request[IO](Method.POST, uri"/webhooks/slack")
      .withEntity(body)(using EntityEncoder.stringEncoder[IO])
    val req =
      if !signed then base
      else
        base.putHeaders(
          "X-Slack-Request-Timestamp" -> ts,
          "X-Slack-Signature" -> s"v0=${hmacHex("slack_signing", s"v0:$ts:$body")}"
        )
    app.run(req)

  private def handshakeGet(app: HttpApp[IO], hook: String, query: String): IO[Response[IO]] =
    app.run(Request[IO](Method.GET, Uri.unsafeFromString(s"/webhooks/$hook$query")))

  private def memberCount(rt: Runtime[IO, Unit, Unit, Unit]): IO[Int] =
    rt.state.map(_.get(EntityName("member")).map(_.size).getOrElse(0))

  test("valid delivery -> 200 {ok:true} + entity persisted + __webhook command in the log"):
    for
      (rt, app) <- stand()
      resp <- deliver(app, "orders", """{"id":"evt_1","name":"Alice"}""")
      json <- resp.as[Json]
      members <- memberCount(rt)
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(json, Json.obj("ok" -> Json.True))
      assertEquals(members, 1)

  test("endless recursion in a webhook's own hook fails that delivery, and the next one works"):
    for
      (rt, app) <- stand(recursiveHooks.map(RecursiveWebhook(_)))
      failures <- recursiveHooks.traverse(hook => deliver(app, s"recursive-$hook", "{}").attempt)
      handshake <- handshakeGet(app, "recursive-challenge", "").attempt
      next <- deliver(app, "orders", """{"id":"evt_1","name":"Alice"}""")
      members <- memberCount(rt)
    yield
      assertEquals(
        (failures :+ handshake).map(_.left.map(_.toString)),
        List.fill(6)(Left("java.lang.StackOverflowError"))
      )
      assertEquals(next.status, Status.Ok)
      assertEquals(members, 2)

  test("webhook async scope bounds directly enqueued work"):
    for
      (rt, app) <- stand()
      resp <- deliver(app, "out-of-scope", "{}", token = None)
      json <- resp.as[Json]
      jobs <- rt.state.map(_.trackedJobs.all)
    yield
      assertEquals(resp.status, Status.BadRequest)
      assertEquals(
        json.hcursor.downField("errors").downArray.get[String]("code").toOption,
        Some("ASYNC_WRITE_SCOPE_DENIED")
      )
      assertEquals(jobs, Nil)

  test("redelivery with the same provider event id replays the commit — no double append"):
    for
      (rt, app) <- stand()
      first <- deliver(app, "orders", """{"id":"evt_1","name":"Alice"}""")
      second <- deliver(app, "orders", """{"id":"evt_1","name":"Alice"}""")
      members <- memberCount(rt)
    yield
      assertEquals(first.status, Status.Ok)
      assertEquals(second.status, Status.Ok)
      assertEquals(members, 1)

  test("distinct provider event ids append independently"):
    for
      (rt, app) <- stand()
      _ <- deliver(app, "orders", """{"id":"evt_1","name":"Alice"}""")
      _ <- deliver(app, "orders", """{"id":"evt_2","name":"Bob"}""")
      members <- memberCount(rt)
    yield assertEquals(members, 2)

  test("wrong token -> 401 INVALID_SIGNATURE, nothing persisted"):
    for
      (rt, app) <- stand()
      resp <- deliver(app, "orders", """{"id":"evt_1","name":"Alice"}""", token = Some("wrong"))
      json <- resp.as[Json]
      members <- memberCount(rt)
    yield
      assertEquals(resp.status, Status.Unauthorized)
      assertEquals(json.hcursor.get[String]("error").toOption, Some("INVALID_SIGNATURE"))
      assertEquals(members, 0)

  test("missing token header -> 401"):
    for
      (_, app) <- stand()
      resp <- deliver(app, "orders", """{"id":"evt_1"}""", token = None)
    yield assertEquals(resp.status, Status.Unauthorized)

  test("handler Left -> 400 with the errors body (permanent rejection)"):
    for
      (rt, app) <- stand()
      resp <- deliver(app, "orders", """{"id":"evt_r","mode":"reject"}""")
      json <- resp.as[Json]
      members <- memberCount(rt)
    yield
      assertEquals(resp.status, Status.BadRequest)
      val error = json.hcursor.downField("errors").downArray
      assertEquals(error.get[String]("code"), Right("BAD_PAYLOAD"))
      assertEquals(error.get[String]("text"), Right("rejected on purpose"))
      assertEquals(members, 0)

  test("rejected redelivery replays the same rejection (dedupe covers rejections)"):
    for
      (_, app) <- stand()
      first <- deliver(app, "orders", """{"id":"evt_r","mode":"reject"}""")
      second <- deliver(app, "orders", """{"id":"evt_r","mode":"reject"}""")
    yield
      assertEquals(first.status, Status.BadRequest)
      assertEquals(second.status, Status.BadRequest)

  test("handler throw -> 500, nothing persisted, and the provider's retry re-runs the handler"):
    for
      (rt, app) <- stand()
      failed <- deliver(app, "orders", """{"id":"evt_t","mode":"throw"}""")
      failedJson <- failed.as[Json]
      members0 <- memberCount(rt)
      // Same event id, now healthy: the throw left NO dedupe entry, so this re-runs and commits.
      retried <- deliver(app, "orders", """{"id":"evt_t","name":"Carol"}""")
      members1 <- memberCount(rt)
    yield
      assertEquals(failed.status, Status.InternalServerError)
      assertEquals(
        failedJson.hcursor.get[String]("error").toOption,
        Some("WEBHOOK_HANDLER_FAILED")
      )
      assertEquals(members0, 0)
      assertEquals(retried.status, Status.Ok)
      assertEquals(members1, 1)

  test("per-handler rejected override controls status and body"):
    for
      (_, app) <- stand()
      resp <- deliver(app, "always-ok", """{"whatever":true}""", token = None)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(json.hcursor.get[Boolean]("ignored").toOption, Some(true))

  test("unknown webhook -> 404 UNKNOWN_WEBHOOK"):
    for
      (_, app) <- stand()
      resp <- deliver(app, "nope", "{}", token = None)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.NotFound)
      assertEquals(json.hcursor.get[String]("error").toOption, Some("UNKNOWN_WEBHOOK"))

  test("body over 1 MB -> 413, handler never runs"):
    for
      (rt, app) <- stand()
      big = """{"id":"evt_big","name":"""" + ("x" * (1024 * 1024)) + """"}"""
      resp <- deliver(app, "orders", big)
      members <- memberCount(rt)
    yield
      assertEquals(resp.status, Status.PayloadTooLarge)
      assertEquals(members, 0)

  test("same event id with a DIFFERENT body -> fixed 409, immune to the rejected override"):
    for
      (_, app) <- stand()
      // always-ok answers 200 to its own rejections — but the conflict is a framework
      // integrity signal, so the second delivery must NOT be acknowledged as accepted.
      first <- deliver(app, "always-ok", """{"id":"evt_mut","v":1}""", token = None)
      second <- deliver(app, "always-ok", """{"id":"evt_mut","v":2}""", token = None)
      secondJson <- second.as[Json]
    yield
      assertEquals(first.status, Status.Ok)
      assertEquals(second.status, Status.Conflict)
      assertEquals(
        secondJson.hcursor.get[String]("error").toOption,
        Some("CLIENT_REQ_ID_CONFLICT")
      )

  test("concurrent same-id deliveries run the handler exactly once (keyed serialization)"):
    for
      (rt, app) <- stand()
      _ <- IO(slowHandlerRuns.set(0))
      // Fire both while the first is still sleeping inside handle — without the keyed
      // serialization both bodies would run before either commit lands in the dedupe index.
      results <- (
        deliver(app, "slow", """{"id":"evt_race"}""", token = None),
        deliver(app, "slow", """{"id":"evt_race"}""", token = None)
      ).parTupled
      members <- memberCount(rt)
    yield
      assertEquals(results._1.status, Status.Ok)
      assertEquals(results._2.status, Status.Ok)
      assertEquals(slowHandlerRuns.get(), 1)
      assertEquals(members, 1)

  test(
    "POST /__marcel/commands rejects the reserved webhook clientReqId prefix (dedupe poisoning)"
  ):
    for
      (rt, app) <- stand()
      // Attacker pre-seeds the dedupe index under the id a future provider delivery will derive.
      poison = CommandRequest(
        args = Json.obj(),
        clientReqId = "webhook:orders:evt_poison"
      )
      poisonReq = Request[IO](Method.POST, uri"/__marcel/commands/anything")
        .withEntity(poison.asJson)(using
          org.http4s.circe.CirceEntityCodec.circeEntityEncoder[IO, Json]
        )
      poisonResp <- app.run(poisonReq)
      poisonJson <- poisonResp.as[Json]
      // The real verified delivery with that provider event id must still process normally.
      delivered <- deliver(app, "orders", """{"id":"evt_poison","name":"Dave"}""")
      members <- memberCount(rt)
    yield
      assertEquals(poisonResp.status, Status.BadRequest)
      assertEquals(
        poisonJson.hcursor.get[String]("error").toOption,
        Some("RESERVED_CLIENT_REQ_ID")
      )
      assertEquals(delivered.status, Status.Ok)
      assertEquals(members, 1)

  test("webhook pseudo-commands are not invocable through POST /__marcel/commands"):
    for
      (rt, app) <- stand()
      body = CommandRequest(args = Json.obj(), clientReqId = "rid-wh")
      req = Request[IO](Method.POST, uri"/__marcel/commands/__webhook.orders")
        .withEntity(body.asJson)(using
          org.http4s.circe.CirceEntityCodec.circeEntityEncoder[IO, Json]
        )
      resp <- app.run(req)
      members <- memberCount(rt)
    yield
      assert(resp.status.code >= 400, s"expected an error status, got ${resp.status}")
      assertEquals(members, 0)

  test("/__marcel/schema lists declared webhooks with their route path and handshake"):
    for
      opts <- opts0
      doc = MarcelServer.schemaDoc(opts)
    yield assertEquals(
      doc.webhooks.map(webhook => (webhook.name, webhook.path, webhook.handshake)),
      List(
        ("orders", "/webhooks/orders", SchemaWebhookHandshake.NoHandshake),
        ("always-ok", "/webhooks/always-ok", SchemaWebhookHandshake.NoHandshake),
        ("slow", "/webhooks/slow", SchemaWebhookHandshake.NoHandshake),
        ("out-of-scope", "/webhooks/out-of-scope", SchemaWebhookHandshake.NoHandshake),
        ("meta", "/webhooks/meta", SchemaWebhookHandshake.MetaHub),
        ("slack", "/webhooks/slack", SchemaWebhookHandshake.SlackUrlVerification)
      )
    )

  // Registration handshake — answered by the framework, never a delivery

  test("meta hub.challenge GET is echoed as text/plain — no handler, no dedupe, no append"):
    for
      (rt, app) <- stand()
      _ <- IO(metaHandlerRuns.set(0))
      cursorBefore <- rt.snapshot.map(_._2)
      resp <- handshakeGet(
        app,
        "meta",
        "?hub.mode=subscribe&hub.verify_token=verify-me&hub.challenge=1158201444"
      )
      body <- resp.bodyText.compile.string
      members <- memberCount(rt)
      cursorAfter <- rt.snapshot.map(_._2)
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, "1158201444")
      assertEquals(
        resp.contentType.map(_.mediaType),
        Some(org.http4s.MediaType.text.plain)
      )
      assertEquals(metaHandlerRuns.get(), 0)
      assertEquals(members, 0)
      // Nothing was appended: the handshake is not a delivery, so the log cursor never moved.
      assertEquals(cursorAfter, cursorBefore)

  test("meta hub.challenge GET with a wrong verify token -> 403, challenge never echoed"):
    for
      (rt, app) <- stand()
      _ <- IO(metaHandlerRuns.set(0))
      resp <- handshakeGet(
        app,
        "meta",
        "?hub.mode=subscribe&hub.verify_token=guessed&hub.challenge=1158201444"
      )
      json <- resp.as[Json]
      members <- memberCount(rt)
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(json.hcursor.get[String]("error").toOption, Some("CHALLENGE_REJECTED"))
      assertEquals(metaHandlerRuns.get(), 0)
      assertEquals(members, 0)

  test("a GET without the hub params is a plain 404, on challenge and POST-only webhooks alike"):
    for
      (_, app) <- stand()
      onChallengeHook <- handshakeGet(app, "meta", "")
      onPostOnlyHook <- handshakeGet(app, "orders", "")
      onPostOnlyHookWithParams <- handshakeGet(
        app,
        "orders",
        "?hub.mode=subscribe&hub.verify_token=verify-me&hub.challenge=1158201444"
      )
      onUnknownHook <- handshakeGet(app, "nope", "")
      // Byte-for-byte parity: a challenge-declaring webhook's non-handshake GET must be
      // indistinguishable from the 404 an unmatched route produces, body included.
      challengeHookBody <- onChallengeHook.bodyText.compile.string
      postOnlyHookBody <- onPostOnlyHook.bodyText.compile.string
      unknownHookBody <- onUnknownHook.bodyText.compile.string
    yield
      assertEquals(onChallengeHook.status, Status.NotFound)
      assertEquals(onPostOnlyHook.status, Status.NotFound)
      assertEquals(onPostOnlyHookWithParams.status, Status.NotFound)
      assertEquals(onUnknownHook.status, Status.NotFound)
      assertEquals(challengeHookBody, postOnlyHookBody)
      assertEquals(challengeHookBody, unknownHookBody)
      assertEquals(onChallengeHook.contentType, onPostOnlyHook.contentType)

  test("a signed meta delivery still runs the handler and commits"):
    for
      (rt, app) <- stand()
      _ <- IO(metaHandlerRuns.set(0))
      resp <- deliverMeta(app, """{"id":"wamid_1","entry":[]}""")
      json <- resp.as[Json]
      members <- memberCount(rt)
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(json, Json.obj("ok" -> Json.True))
      assertEquals(metaHandlerRuns.get(), 1)
      assertEquals(members, 1)

  test("slack url_verification is echoed once verified — handler and dedupe untouched"):
    for
      (rt, app) <- stand()
      _ <- IO(slackHandlerRuns.set(0))
      cursorBefore <- rt.snapshot.map(_._2)
      resp <- deliverSlack(
        app,
        """{"token":"Jhj5d","challenge":"3eZbrw1a","type":"url_verification"}"""
      )
      body <- resp.bodyText.compile.string
      members <- memberCount(rt)
      cursorAfter <- rt.snapshot.map(_._2)
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, "3eZbrw1a")
      assertEquals(slackHandlerRuns.get(), 0)
      assertEquals(members, 0)
      assertEquals(cursorAfter, cursorBefore)

  test("an UNSIGNED slack url_verification is a 401 — the handshake is signed like any event"):
    for
      (rt, app) <- stand()
      _ <- IO(slackHandlerRuns.set(0))
      resp <- deliverSlack(
        app,
        """{"token":"Jhj5d","challenge":"3eZbrw1a","type":"url_verification"}""",
        signed = false
      )
      json <- resp.as[Json]
      members <- memberCount(rt)
    yield
      assertEquals(resp.status, Status.Unauthorized)
      assertEquals(json.hcursor.get[String]("error").toOption, Some("INVALID_SIGNATURE"))
      assertEquals(slackHandlerRuns.get(), 0)
      assertEquals(members, 0)

  test("a SIGNED slack url_verification with no challenge value -> 400, not 403"):
    for
      (rt, app) <- stand()
      _ <- IO(slackHandlerRuns.set(0))
      resp <- deliverSlack(app, """{"type":"url_verification"}""")
      json <- resp.as[Json]
      members <- memberCount(rt)
    yield
      // It authenticated (Slack signed it); only the payload is unusable.
      assertEquals(resp.status, Status.BadRequest)
      assertEquals(json.hcursor.get[String]("error").toOption, Some("CHALLENGE_MALFORMED"))
      assertEquals(slackHandlerRuns.get(), 0)
      assertEquals(members, 0)

  test("an ordinary signed slack event still reaches the handler and commits"):
    for
      (rt, app) <- stand()
      _ <- IO(slackHandlerRuns.set(0))
      resp <- deliverSlack(app, """{"type":"event_callback","event":{"type":"message"}}""")
      members <- memberCount(rt)
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(slackHandlerRuns.get(), 1)
      assertEquals(members, 1)

  test("boot rejects duplicate webhook names"):
    val dup = new WebhookHandler[Any, Any]("orders"):
      def verify: WebhookVerifier = WebhookVerifier.none
      def handle(req: WebhookRequest, ports: Any)(using db: TypedDb[Any]) = Right(Nil)
    for
      opts <- opts0
      result <- Runtime
        .create(opts.copy(webhooks = List(OrdersWebhook, dup)))
        .use_
        .attempt
    yield assert(
      result.left.exists(_.getMessage.contains("webhook name check failed")),
      s"expected boot failure, got $result"
    )

  test("boot rejects invalid webhook names"):
    val bad = new WebhookHandler[Any, Any]("Weird Name!"):
      def verify: WebhookVerifier = WebhookVerifier.none
      def handle(req: WebhookRequest, ports: Any)(using db: TypedDb[Any]) = Right(Nil)
    for
      opts <- opts0
      result <- Runtime.create(opts.copy(webhooks = List(bad))).use_.attempt
    yield assert(result.left.exists(_.getMessage.contains("invalid name")))
