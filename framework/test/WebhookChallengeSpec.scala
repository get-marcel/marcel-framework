package marcel.test

import marcel.boot.{Secret, Secrets}
import marcel.schema.SchemaWebhookHandshake
import marcel.webhooks.{ConstantTime, WebhookChallenge, WebhookChallengeOutcome, WebhookRequest}
import munit.FunSuite

import java.nio.charset.StandardCharsets

/** The registration handshake decisions, as pure functions: what the framework answers a provider
  * dashboard BEFORE any delivery exists. The route-level consequences (a handshake never reaches
  * the app handler or the dedupe index) live in `WebhookRoutesSpec`.
  */
class WebhookChallengeSpec extends FunSuite:

  private val verifyToken = Secret("META_VERIFY_TOKEN", "test verify token")

  /** `Secrets` is a JVM-global registry — snapshot, install, restore (same as
    * `WebhookVerifierSpec`).
    */
  private def withSecrets[A](bindings: Map[String, String])(f: => A): A =
    val previous = Secrets.keys.flatMap(k => Secrets.get(k).map(v => k -> v)).toMap
    Secrets.init(bindings)
    try f
    finally Secrets.init(previous)

  private def get(query: Map[String, String]): WebhookRequest =
    WebhookRequest.of(Array.emptyByteArray, Nil, query)

  private def post(body: String): WebhookRequest =
    WebhookRequest.of(body.getBytes(StandardCharsets.UTF_8), Nil, Map.empty)

  private def hubQuery(
      mode: String = "subscribe",
      token: String = "the-token",
      challenge: String = "1158201444"
  ): Map[String, String] =
    Map("hub.mode" -> mode, "hub.verify_token" -> token, "hub.challenge" -> challenge)

  private val metaHub = WebhookChallenge.metaHub(verifyToken)

  test("canAnswerGet is true only for the Meta hub handshake"):
    assert(WebhookChallenge.canAnswerGet(metaHub))
    assert(!WebhookChallenge.canAnswerGet(WebhookChallenge.none))
    assert(!WebhookChallenge.canAnswerGet(WebhookChallenge.slackUrlVerification))

  test("schemaHandshake reports each scheme under its catalog name"):
    assertEquals(WebhookChallenge.schemaHandshake(metaHub), SchemaWebhookHandshake.MetaHub)
    assertEquals(
      WebhookChallenge.schemaHandshake(WebhookChallenge.none),
      SchemaWebhookHandshake.NoHandshake
    )
    assertEquals(
      WebhookChallenge.schemaHandshake(WebhookChallenge.slackUrlVerification),
      SchemaWebhookHandshake.SlackUrlVerification
    )

  test(
    "the /__marcel/schema handshake wire spellings match the catalog names an app author writes"
  ):
    def wire(handshake: SchemaWebhookHandshake): String =
      io.circe.Encoder[SchemaWebhookHandshake].apply(handshake).noSpaces
    assertEquals(wire(SchemaWebhookHandshake.NoHandshake), "\"none\"")
    assertEquals(wire(SchemaWebhookHandshake.MetaHub), "\"metaHub\"")
    assertEquals(wire(SchemaWebhookHandshake.SlackUrlVerification), "\"slackUrlVerification\"")
    List(
      SchemaWebhookHandshake.NoHandshake,
      SchemaWebhookHandshake.MetaHub,
      SchemaWebhookHandshake.SlackUrlVerification
    ).foreach: handshake =>
      assertEquals(
        io.circe
          .Decoder[SchemaWebhookHandshake]
          .decodeJson(io.circe.Encoder[SchemaWebhookHandshake].apply(handshake)),
        Right(handshake)
      )
    assert(
      io.circe
        .Decoder[SchemaWebhookHandshake]
        .decodeJson(io.circe.Json.fromString("MetaHub"))
        .isLeft
    )

  // answerGet — Meta's unsigned hub.challenge handshake

  test("meta hub: matching verify token echoes the challenge value"):
    withSecrets(Map("META_VERIFY_TOKEN" -> "the-token")):
      assertEquals(
        WebhookChallenge.answerGet(metaHub, get(hubQuery())),
        WebhookChallengeOutcome.Answer("1158201444")
      )

  test("meta hub: a wrong verify token is rejected (403), never echoed"):
    withSecrets(Map("META_VERIFY_TOKEN" -> "the-token")):
      assertEquals(
        WebhookChallenge.answerGet(metaHub, get(hubQuery(token = "guessed"))),
        WebhookChallengeOutcome.Rejected("hub.verify_token mismatch")
      )

  test("meta hub: a token that is only a prefix of the real one is rejected"):
    withSecrets(Map("META_VERIFY_TOKEN" -> "the-token")):
      assertEquals(
        WebhookChallenge.answerGet(metaHub, get(hubQuery(token = "the-"))),
        WebhookChallengeOutcome.Rejected("hub.verify_token mismatch")
      )

  test("meta hub: missing hub params are not a challenge at all"):
    withSecrets(Map("META_VERIFY_TOKEN" -> "the-token")):
      val withoutChallenge = hubQuery() - "hub.challenge"
      val withoutToken = hubQuery() - "hub.verify_token"
      val withoutMode = hubQuery() - "hub.mode"
      assertEquals(
        WebhookChallenge.answerGet(metaHub, get(withoutChallenge)),
        WebhookChallengeOutcome.NotAChallenge
      )
      assertEquals(
        WebhookChallenge.answerGet(metaHub, get(withoutToken)),
        WebhookChallengeOutcome.NotAChallenge
      )
      assertEquals(
        WebhookChallenge.answerGet(metaHub, get(withoutMode)),
        WebhookChallengeOutcome.NotAChallenge
      )
      assertEquals(
        WebhookChallenge.answerGet(metaHub, get(Map.empty)),
        WebhookChallengeOutcome.NotAChallenge
      )

  test("meta hub: a hub.mode other than subscribe is not a challenge"):
    withSecrets(Map("META_VERIFY_TOKEN" -> "the-token")):
      assertEquals(
        WebhookChallenge.answerGet(metaHub, get(hubQuery(mode = "unsubscribe"))),
        WebhookChallengeOutcome.NotAChallenge
      )

  test("meta hub: an unbound verify token is a misconfiguration (500), not a rejection"):
    withSecrets(Map.empty):
      assertEquals(
        WebhookChallenge.answerGet(metaHub, get(hubQuery())),
        WebhookChallengeOutcome.MissingSecret("META_VERIFY_TOKEN")
      )

  test("meta hub: a blank verify token binding never matches — it reports as unbound"):
    withSecrets(Map("META_VERIFY_TOKEN" -> "")):
      assertEquals(
        WebhookChallenge.answerGet(metaHub, get(hubQuery(token = ""))),
        WebhookChallengeOutcome.MissingSecret("META_VERIFY_TOKEN")
      )

  test("answerGet: schemes that don't answer GETs leave the request alone"):
    withSecrets(Map("META_VERIFY_TOKEN" -> "the-token")):
      assertEquals(
        WebhookChallenge.answerGet(WebhookChallenge.none, get(hubQuery())),
        WebhookChallengeOutcome.NotAChallenge
      )
      assertEquals(
        WebhookChallenge.answerGet(WebhookChallenge.slackUrlVerification, get(hubQuery())),
        WebhookChallengeOutcome.NotAChallenge
      )

  // answerPost — Slack's signed url_verification echo

  test("slack url_verification echoes the challenge value"):
    assertEquals(
      WebhookChallenge.answerPost(
        WebhookChallenge.slackUrlVerification,
        post("""{"token":"Jhj5d","challenge":"3eZbrw1a","type":"url_verification"}""")
      ),
      WebhookChallengeOutcome.Answer("3eZbrw1a")
    )

  test("slack: an ordinary event is not a challenge — it continues to the handler"):
    assertEquals(
      WebhookChallenge.answerPost(
        WebhookChallenge.slackUrlVerification,
        post("""{"type":"event_callback","event":{"type":"message"}}""")
      ),
      WebhookChallengeOutcome.NotAChallenge
    )

  test("slack: a non-JSON body is not a challenge"):
    assertEquals(
      WebhookChallenge.answerPost(WebhookChallenge.slackUrlVerification, post("payload=hello")),
      WebhookChallengeOutcome.NotAChallenge
    )

  test("slack: url_verification without a usable challenge value is Malformed, not Rejected"):
    // The request was signed — it authenticated. Only its payload is unusable, which is a 400 at
    // the route, never the 403 a wrong credential gets.
    assertEquals(
      WebhookChallenge.answerPost(
        WebhookChallenge.slackUrlVerification,
        post("""{"type":"url_verification"}""")
      ),
      WebhookChallengeOutcome.Malformed("url_verification payload without a challenge value")
    )
    assertEquals(
      WebhookChallenge.answerPost(
        WebhookChallenge.slackUrlVerification,
        post("""{"type":"url_verification","challenge":""}""")
      ),
      WebhookChallengeOutcome.Malformed("url_verification payload without a challenge value")
    )

  test("answerPost: schemes that don't answer POSTs leave the delivery alone"):
    val slackShapedBody = """{"type":"url_verification","challenge":"3eZbrw1a"}"""
    assertEquals(
      WebhookChallenge.answerPost(WebhookChallenge.none, post(slackShapedBody)),
      WebhookChallengeOutcome.NotAChallenge
    )
    assertEquals(
      WebhookChallenge.answerPost(metaHub, post(slackShapedBody)),
      WebhookChallengeOutcome.NotAChallenge
    )

  // ConstantTime — shared by the verifier and the verify-token check

  test("constant-time compare agrees with equality on every shape of input"):
    // Timing invariance itself comes from `MessageDigest.isEqual` (no short-circuit); what a test
    // can pin down is that it stays a CORRECT comparison — including the cases a hand-rolled
    // early-exit loop gets subtly wrong.
    assert(ConstantTime.equalUtf8("v0=abc", "v0=abc"))
    assert(!ConstantTime.equalUtf8("v0=abc", "v0=abd"))
    assert(!ConstantTime.equalUtf8("v0=ab", "v0=abc"))
    assert(!ConstantTime.equalUtf8("v0=abc", "v0=ab"))
    assert(!ConstantTime.equalUtf8("", "v0=abc"))
    assert(ConstantTime.equalUtf8("", ""))
    assert(ConstantTime.equalUtf8("tokén-ünicode", "tokén-ünicode"))
    assert(!ConstantTime.equalUtf8("tokén", "token"))
