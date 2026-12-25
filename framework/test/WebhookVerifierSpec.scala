package marcel.test

import io.circe.Json
import marcel.boot.{Secret, Secrets}
import marcel.webhooks.{WebhookRequest, WebhookVerifier, WebhookVerifyError}
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.util.Base64
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec
import scala.concurrent.duration.*

/** Verifier catalog coverage. GitHub and Svix use the providers' DOCUMENTED example vectors, so a
  * scheme-construction bug (wrong signed-payload format, wrong encoding) cannot cancel itself out;
  * the other schemes are cross-checked against an in-test HMAC built independently of the
  * verifier's internals.
  */
class WebhookVerifierSpec extends FunSuite:

  private val secret = Secret("HOOK_SECRET", "test signing secret")

  /** `Secrets` is a JVM-global registry. Snapshot, install, restore — same pattern as
    * `EmailSenderSpec`.
    */
  private def withSecrets[A](bindings: Map[String, String])(f: => A): A =
    val previous = Secrets.keys.flatMap(k => Secrets.get(k).map(v => k -> v)).toMap
    Secrets.init(bindings)
    try f
    finally Secrets.init(previous)

  private def request(
      body: String,
      headers: List[(String, String)] = Nil,
      query: Map[String, String] = Map.empty
  ): WebhookRequest =
    WebhookRequest.of(body.getBytes(StandardCharsets.UTF_8), headers, query)

  private def requestOfBytes(
      rawBody: Array[Byte],
      headers: List[(String, String)]
  ): WebhookRequest =
    WebhookRequest.of(rawBody, headers, Map.empty)

  private def hmacHexOfBytes(key: String, data: Array[Byte]): String =
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(key.getBytes(StandardCharsets.UTF_8), "HmacSHA256"))
    mac.doFinal(data).map(b => f"${b & 0xff}%02x").mkString

  private def hmacHex(key: String, data: String): String =
    hmacBytes(key.getBytes(StandardCharsets.UTF_8), data).map(b => f"${b & 0xff}%02x").mkString

  private def hmacBase64(key: Array[Byte], data: String): String =
    Base64.getEncoder.encodeToString(hmacBytes(key, data))

  private def hmacBytes(key: Array[Byte], data: String): Array[Byte] =
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(key, "HmacSHA256"))
    mac.doFinal(data.getBytes(StandardCharsets.UTF_8))

  private def nowSeconds: Long = System.currentTimeMillis() / 1000

  // github — documented vector from GitHub's webhook docs

  test("github accepts GitHub's documented example vector"):
    withSecrets(Map("HOOK_SECRET" -> "It's a Secret to Everybody")):
      val req = request(
        "Hello, World!",
        headers = List(
          "X-Hub-Signature-256" ->
            "sha256=757107ea0eb2509fc211221cce984b8a37570b6d7586c22c46f4379c8b043e17"
        )
      )
      assertEquals(WebhookVerifier.github(secret).check(req), Right(()))

  test("github rejects a tampered body"):
    withSecrets(Map("HOOK_SECRET" -> "It's a Secret to Everybody")):
      val req = request(
        "Hello, World?",
        headers = List(
          "X-Hub-Signature-256" ->
            "sha256=757107ea0eb2509fc211221cce984b8a37570b6d7586c22c46f4379c8b043e17"
        )
      )
      assert(WebhookVerifier.github(secret).check(req).isLeft)

  test("meta is the same scheme as github"):
    withSecrets(Map("HOOK_SECRET" -> "It's a Secret to Everybody")):
      val req = request(
        "Hello, World!",
        headers = List(
          "X-Hub-Signature-256" ->
            "sha256=757107ea0eb2509fc211221cce984b8a37570b6d7586c22c46f4379c8b043e17"
        )
      )
      assertEquals(WebhookVerifier.meta(secret).check(req), Right(()))

  test("meta rejects a tampered body"):
    withSecrets(Map("HOOK_SECRET" -> "It's a Secret to Everybody")):
      val req = request(
        "Hello, World?",
        headers = List(
          "X-Hub-Signature-256" ->
            "sha256=757107ea0eb2509fc211221cce984b8a37570b6d7586c22c46f4379c8b043e17"
        )
      )
      assert(WebhookVerifier.meta(secret).check(req).isLeft)

  test("github header lookup is case-insensitive"):
    withSecrets(Map("HOOK_SECRET" -> "It's a Secret to Everybody")):
      val req = request(
        "Hello, World!",
        headers = List(
          "x-hub-signature-256" ->
            "sha256=757107ea0eb2509fc211221cce984b8a37570b6d7586c22c46f4379c8b043e17"
        )
      )
      assertEquals(WebhookVerifier.github(secret).check(req), Right(()))

  // svix — documented vector from Svix's verification docs (Resend uses Svix)

  test("svix accepts Svix's documented example vector"):
    withSecrets(Map("HOOK_SECRET" -> "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw")):
      val req = request(
        """{"test": 2432232314}""",
        headers = List(
          "svix-id" -> "msg_p5jXN8AQM9LWM0D4loKWxJek",
          "svix-timestamp" -> "1614265330",
          "svix-signature" -> "v1,g0hM9SsE+OTPJTGt/tmIKtSyZlE3uFJELVlNIOLJ1OE="
        )
      )
      // The documented timestamp is fixed in the past — widen tolerance so only the HMAC matters.
      assertEquals(WebhookVerifier.svix(secret, tolerance = 36500.days).check(req), Right(()))

  test("svix rejects when no v1 candidate matches"):
    withSecrets(Map("HOOK_SECRET" -> "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw")):
      val req = request(
        """{"test": 2432232314}""",
        headers = List(
          "svix-id" -> "msg_p5jXN8AQM9LWM0D4loKWxJek",
          "svix-timestamp" -> "1614265330",
          "svix-signature" -> "v1,AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="
        )
      )
      assert(WebhookVerifier.svix(secret, tolerance = 36500.days).check(req).isLeft)

  // stripe — cross-checked against an independent in-test HMAC

  test("stripe accepts t=..,v1=.. over '<t>.<body>' and tolerates extra v1 candidates"):
    withSecrets(Map("HOOK_SECRET" -> "whsec_stripe_key")):
      val body = """{"id":"evt_123","type":"invoice.paid"}"""
      val ts = nowSeconds.toString
      val sig = hmacHex("whsec_stripe_key", s"$ts.$body")
      val req = request(
        body,
        headers = List("Stripe-Signature" -> s"t=$ts,v1=deadbeef,v1=$sig")
      )
      assertEquals(WebhookVerifier.stripe(secret).check(req), Right(()))

  test("stripe rejects a stale timestamp even with a valid HMAC"):
    withSecrets(Map("HOOK_SECRET" -> "whsec_stripe_key")):
      val body = """{"id":"evt_123"}"""
      val ts = (nowSeconds - 3600).toString
      val sig = hmacHex("whsec_stripe_key", s"$ts.$body")
      val req = request(body, headers = List("Stripe-Signature" -> s"t=$ts,v1=$sig"))
      assert(WebhookVerifier.stripe(secret, tolerance = 5.minutes).check(req).isLeft)

  test("stripe rejects a missing header"):
    withSecrets(Map("HOOK_SECRET" -> "whsec_stripe_key")):
      assert(WebhookVerifier.stripe(secret).check(request("{}")).isLeft)

  // slack — v0:<ts>:<body>

  test("slack accepts the v0 scheme"):
    withSecrets(Map("HOOK_SECRET" -> "slack_signing")):
      val body = "payload=hello"
      val ts = nowSeconds.toString
      val sig = "v0=" + hmacHex("slack_signing", s"v0:$ts:$body")
      val req = request(
        body,
        headers = List("X-Slack-Signature" -> sig, "X-Slack-Request-Timestamp" -> ts)
      )
      assertEquals(WebhookVerifier.slack(secret).check(req), Right(()))

  test("slack rejects a wrong signature"):
    withSecrets(Map("HOOK_SECRET" -> "slack_signing")):
      val ts = nowSeconds.toString
      val req = request(
        "payload=hello",
        headers = List("X-Slack-Signature" -> "v0=00", "X-Slack-Request-Timestamp" -> ts)
      )
      assert(WebhookVerifier.slack(secret).check(req).isLeft)

  test("slack signs the RAW body bytes, not a UTF-8 round-trip of them"):
    withSecrets(Map("HOOK_SECRET" -> "slack_signing")):
      // 0xFF is not valid UTF-8: decoding to a String and re-encoding replaces it with U+FFFD, so
      // signing `bodyString` would compute a digest over bytes Slack never sent.
      val rawBody = Array[Byte](0x7b, 0x22, 0x61, 0x22, 0x3a, 0x22.toByte, 0xff.toByte, 0x22, 0x7d)
      val ts = nowSeconds.toString
      val signedPrefix = s"v0:$ts:".getBytes(StandardCharsets.UTF_8)
      val sig = "v0=" + hmacHexOfBytes("slack_signing", signedPrefix ++ rawBody)
      val req = requestOfBytes(
        rawBody,
        headers = List("X-Slack-Signature" -> sig, "X-Slack-Request-Timestamp" -> ts)
      )
      assertEquals(WebhookVerifier.slack(secret).check(req), Right(()))
      // ...and the round-tripped bytes really are different, so the test can't pass vacuously.
      val roundTripped = req.bodyString.getBytes(StandardCharsets.UTF_8)
      assert(!roundTripped.sameElements(rawBody))

  test("slack rejects a replayed capture outside the tolerance"):
    withSecrets(Map("HOOK_SECRET" -> "slack_signing")):
      val body = "payload=hello"
      val staleTs = (nowSeconds - 10.minutes.toSeconds).toString
      val sig = "v0=" + hmacHex("slack_signing", s"v0:$staleTs:$body")
      val req = request(
        body,
        headers = List("X-Slack-Signature" -> sig, "X-Slack-Request-Timestamp" -> staleTs)
      )
      assert(WebhookVerifier.slack(secret).check(req).isLeft)

  test("slack reports an unbound secret as MissingSecret, not a bad signature"):
    withSecrets(Map.empty):
      val ts = nowSeconds.toString
      val req = request(
        "payload=hello",
        headers = List("X-Slack-Signature" -> "v0=00", "X-Slack-Request-Timestamp" -> ts)
      )
      assertEquals(
        WebhookVerifier.slack(secret).check(req),
        Left(WebhookVerifyError.MissingSecret("HOOK_SECRET"))
      )

  // shopify — base64 HMAC of the raw body

  test("shopify accepts a base64 body HMAC"):
    withSecrets(Map("HOOK_SECRET" -> "shopify_shared")):
      val body = """{"order":1}"""
      val sig = hmacBase64("shopify_shared".getBytes(StandardCharsets.UTF_8), body)
      val req = request(body, headers = List("X-Shopify-Hmac-Sha256" -> sig))
      assertEquals(WebhookVerifier.shopify(secret).check(req), Right(()))

  // mercadoPago — manifest id:<data.id>;request-id:<x-request-id>;ts:<ts>;

  test("mercadoPago accepts the documented manifest"):
    withSecrets(Map("HOOK_SECRET" -> "mp_secret")):
      val ts = nowSeconds.toString
      val manifest = s"id:12345;request-id:req-abc;ts:$ts;"
      val sig = hmacHex("mp_secret", manifest)
      val req = request(
        """{"action":"payment.updated"}""",
        headers = List("x-signature" -> s"ts=$ts,v1=$sig", "x-request-id" -> "req-abc"),
        query = Map("data.id" -> "12345")
      )
      assertEquals(WebhookVerifier.mercadoPago(secret).check(req), Right(()))

  test("mercadoPago omits absent manifest segments"):
    withSecrets(Map("HOOK_SECRET" -> "mp_secret")):
      val ts = nowSeconds.toString
      // No data.id query param and no x-request-id header → manifest is just ts.
      val sig = hmacHex("mp_secret", s"ts:$ts;")
      val req = request("{}", headers = List("x-signature" -> s"ts=$ts,v1=$sig"))
      assertEquals(WebhookVerifier.mercadoPago(secret).check(req), Right(()))

  // generic building blocks

  test("secretToken matches the header value constant-time"):
    withSecrets(Map("HOOK_SECRET" -> "tok_123")):
      val ok = request("{}", headers = List("X-Webhook-Token" -> "tok_123"))
      val bad = request("{}", headers = List("X-Webhook-Token" -> "tok_999"))
      assertEquals(WebhookVerifier.secretToken("X-Webhook-Token", secret).check(ok), Right(()))
      assert(WebhookVerifier.secretToken("X-Webhook-Token", secret).check(bad).isLeft)

  test("secretTokenQuery matches a query param"):
    withSecrets(Map("HOOK_SECRET" -> "tok_123")):
      val ok = request("{}", query = Map("token" -> "tok_123"))
      assertEquals(WebhookVerifier.secretTokenQuery("token", secret).check(ok), Right(()))

  test("missing secret binding surfaces as MissingSecret, not InvalidSignature"):
    withSecrets(Map.empty):
      val req = request("{}", headers = List("X-Webhook-Token" -> "whatever"))
      assertEquals(
        WebhookVerifier.secretToken("X-Webhook-Token", secret).check(req),
        Left(WebhookVerifyError.MissingSecret("HOOK_SECRET"))
      )

  test("none always passes"):
    assertEquals(WebhookVerifier.none.check(request("anything")), Right(()))

  test("custom sees the full request"):
    val verifier = WebhookVerifier.custom { req =>
      if req.header("x-magic").contains("42") then Right(())
      else Left(WebhookVerifyError.InvalidSignature("no magic"))
    }
    assertEquals(verifier.check(request("{}", headers = List("X-Magic" -> "42"))), Right(()))
    assert(verifier.check(request("{}")).isLeft)

  // WebhookRequest helpers

  test("headers are case-insensitive and body parses as JSON"):
    val req = request("""{"a":1}""", headers = List("Content-Type" -> "application/json"))
    assertEquals(req.header("content-type"), Some("application/json"))
    assertEquals(req.header("CONTENT-TYPE"), Some("application/json"))
    assertEquals(req.bodyJson, Right(Json.obj("a" -> Json.fromInt(1))))

  test("non-JSON body yields INVALID_JSON but bodyString still works"):
    val req = request("a=1&b=2")
    assert(req.bodyJson.isLeft)
    assertEquals(req.bodyString, "a=1&b=2")

  // hmacSha256 / hmacSha1 — the generic primitives every named provider is built
  // on. Anchored on published vectors (RFC 4231 for SHA-256, RFC 2202 for SHA-1)
  // so a wiring bug in the signed payload or the encoding cannot cancel itself
  // out against an in-test HMAC that shares the same mistake.

  private def hmacSha1Hex(key: String, data: String): String =
    val mac = Mac.getInstance("HmacSHA1")
    mac.init(new SecretKeySpec(key.getBytes(StandardCharsets.UTF_8), "HmacSHA1"))
    mac.doFinal(data.getBytes(StandardCharsets.UTF_8)).map(b => f"${b & 0xff}%02x").mkString

  /** RFC 4231 / RFC 2202 test case 1: a 20-byte key of 0x0b, payload "Hi There". */
  private val rfcCase1Key: String = 0x0b.toChar.toString * 20

  test("hmacSha256 accepts RFC 4231 test case 2 (key 'Jefe')"):
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      val req = request(
        "what do ya want for nothing?",
        headers = List(
          "X-Sig" -> "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
        )
      )
      assertEquals(WebhookVerifier.hmacSha256("X-Sig", secret).check(req), Right(()))

  test("hmacSha256 accepts RFC 4231 test case 1 (20 bytes of 0x0b)"):
    withSecrets(Map("HOOK_SECRET" -> rfcCase1Key)):
      val req = request(
        "Hi There",
        headers = List(
          "X-Sig" -> "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"
        )
      )
      assertEquals(WebhookVerifier.hmacSha256("X-Sig", secret).check(req), Right(()))

  test("hmacSha1 accepts RFC 2202 test case 2 (key 'Jefe')"):
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      val req = request(
        "what do ya want for nothing?",
        headers = List("X-Sig" -> "effcdf6ae5eb2fa2d27416d5f184df9c259a7c79")
      )
      assertEquals(WebhookVerifier.hmacSha1("X-Sig", secret).check(req), Right(()))

  test("hmacSha1 accepts RFC 2202 test case 1 (20 bytes of 0x0b)"):
    withSecrets(Map("HOOK_SECRET" -> rfcCase1Key)):
      val req = request(
        "Hi There",
        headers = List("X-Sig" -> "b617318655057264e28bc0b6fb378c8ef146be00")
      )
      assertEquals(WebhookVerifier.hmacSha1("X-Sig", secret).check(req), Right(()))

  test("hmacSha256 and hmacSha1 never accept each other's digest for the same delivery"):
    // Proves the algorithm parameter is really threaded through instead of both collapsing onto
    // one default.
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      val body = "what do ya want for nothing?"
      val sha1Signature = hmacSha1Hex("Jefe", body)
      val sha256Signature = hmacHex("Jefe", body)
      assertNotEquals(sha1Signature, sha256Signature)
      assert(
        WebhookVerifier
          .hmacSha256("X-Sig", secret)
          .check(request(body, headers = List("X-Sig" -> sha1Signature)))
          .isLeft
      )
      assert(
        WebhookVerifier
          .hmacSha1("X-Sig", secret)
          .check(request(body, headers = List("X-Sig" -> sha256Signature)))
          .isLeft
      )

  test("hmacSha256 signs an empty payload rather than short-circuiting on it"):
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      val emptyBodySignature = hmacHex("Jefe", "")
      assertEquals(
        WebhookVerifier
          .hmacSha256("X-Sig", secret)
          .check(request("", headers = List("X-Sig" -> emptyBodySignature))),
        Right(())
      )

  test("hmacSha256 rejects an empty payload signed as if it carried content"):
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      assert(
        WebhookVerifier
          .hmacSha256("X-Sig", secret)
          .check(request("", headers = List("X-Sig" -> hmacHex("Jefe", "{}"))))
          .isLeft
      )

  test("hmacSha256 rejects a signature that differs in a single hex digit"):
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      val body = """{"id":1}"""
      val correct = hmacHex("Jefe", body)
      val tampered = (if correct.head == '0' then '1' else '0') +: correct.tail
      assertEquals(
        WebhookVerifier
          .hmacSha256("X-Sig", secret)
          .check(request(body, headers = List("X-Sig" -> tampered))),
        Left(WebhookVerifyError.InvalidSignature("X-Sig mismatch"))
      )

  test("hmacSha256 rejects a truncated prefix of the correct signature"):
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      val body = """{"id":1}"""
      val truncated = hmacHex("Jefe", body).take(16)
      assert(
        WebhookVerifier
          .hmacSha256("X-Sig", secret)
          .check(request(body, headers = List("X-Sig" -> truncated)))
          .isLeft
      )

  test("hmacSha256 rejects a correct digest computed under a different key"):
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      val body = """{"id":1}"""
      assert(
        WebhookVerifier
          .hmacSha256("X-Sig", secret)
          .check(request(body, headers = List("X-Sig" -> hmacHex("not-Jefe", body))))
          .isLeft
      )

  test("hmacSha256 compares hex case-sensitively, so an uppercase digest is refused"):
    // Documented interop trap: a provider emitting uppercase hex needs an explicit
    // `WebhookVerifier.custom`, not a silent match.
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      val body = """{"id":1}"""
      val upperCased = hmacHex("Jefe", body).toUpperCase(java.util.Locale.ROOT)
      assert(
        WebhookVerifier
          .hmacSha256("X-Sig", secret)
          .check(request(body, headers = List("X-Sig" -> upperCased)))
          .isLeft
      )

  test("hmacSha256 in Base64Enc mode accepts the base64 digest and refuses the hex one"):
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      val body = """{"id":1}"""
      val verifier = WebhookVerifier.hmacSha256(
        "X-Sig",
        secret,
        encoding = WebhookVerifier.SignatureEncoding.Base64Enc
      )
      val base64Signature = hmacBase64("Jefe".getBytes(StandardCharsets.UTF_8), body)
      assertEquals(
        verifier.check(request(body, headers = List("X-Sig" -> base64Signature))),
        Right(())
      )
      assert(verifier.check(request(body, headers = List("X-Sig" -> hmacHex("Jefe", body)))).isLeft)

  test("hmacSha256 strips the configured scheme prefix before comparing"):
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      val body = """{"id":1}"""
      val verifier = WebhookVerifier.hmacSha256("X-Sig", secret, prefix = "sha256=")
      assertEquals(
        verifier.check(
          request(body, headers = List("X-Sig" -> s"sha256=${hmacHex("Jefe", body)}"))
        ),
        Right(())
      )
      // The prefix is stripped, never required: a bare digest still matches.
      assertEquals(
        verifier.check(request(body, headers = List("X-Sig" -> hmacHex("Jefe", body)))),
        Right(())
      )

  test("hmacSha256 without a configured prefix refuses a prefixed header value"):
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      val body = """{"id":1}"""
      assert(
        WebhookVerifier
          .hmacSha256("X-Sig", secret)
          .check(request(body, headers = List("X-Sig" -> s"sha256=${hmacHex("Jefe", body)}")))
          .isLeft
      )

  test("hmacSha1 names the missing header in its rejection detail"):
    withSecrets(Map("HOOK_SECRET" -> "Jefe")):
      assertEquals(
        WebhookVerifier.hmacSha1("X-Legacy-Sig", secret).check(request("{}")),
        Left(WebhookVerifyError.InvalidSignature("missing X-Legacy-Sig header"))
      )

  test("hmacSha256 reports an unbound secret as MissingSecret before looking at the header"):
    withSecrets(Map.empty):
      assertEquals(
        WebhookVerifier
          .hmacSha256("X-Sig", secret)
          .check(request("{}", headers = List("X-Sig" -> "anything"))),
        Left(WebhookVerifyError.MissingSecret("HOOK_SECRET"))
      )

  test("a secret bound to the empty string reports MissingSecret, not an uncaught throw"):
    // An empty binding is PRESENT as far as `Secret.value` is concerned, but `SecretKeySpec`
    // refuses a zero-length key by throwing `IllegalArgumentException("Empty key")` and `check`
    // has no catch — so an operator who saves a blank secret in the Studio would turn every
    // delivery into a 500 from an uncaught exception instead of the MissingSecret/500 the enum
    // was designed to express (misconfiguration; the provider keeps retrying).
    withSecrets(Map("HOOK_SECRET" -> "")):
      assertEquals(
        WebhookVerifier
          .hmacSha256("X-Sig", secret)
          .check(request("{}", headers = List("X-Sig" -> "anything"))),
        Left(WebhookVerifyError.MissingSecret("HOOK_SECRET"))
      )
