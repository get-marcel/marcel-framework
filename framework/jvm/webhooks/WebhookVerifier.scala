package marcel.webhooks

import marcel.boot.*

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.util.Base64
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec
import scala.concurrent.duration.*

// Details stay in server logs; generic responses prevent a signature oracle.
enum WebhookVerifyError:
  case InvalidSignature(detail: String)
  case MissingSecret(secretName: String)

trait WebhookVerifier:
  def check(req: WebhookRequest): Either[WebhookVerifyError, Unit]

object WebhookVerifier:

  enum SignatureEncoding:
    case Hex, Base64Enc

  // Use only when the provider offers no signature or shared-token check.
  val none: WebhookVerifier = _ => Right(())

  def custom(fn: WebhookRequest => Either[WebhookVerifyError, Unit]): WebhookVerifier =
    fn(_)

  def stripe(secret: Secret, tolerance: FiniteDuration = 5.minutes): WebhookVerifier = req =>
    withSecret(secret) { key =>
      for
        sig <- req
          .header("stripe-signature")
          .toRight(WebhookVerifyError.InvalidSignature("missing Stripe-Signature header"))
        parts = parseKvList(sig)
        ts <- parts
          .collectFirst { case ("t", v) => v }
          .toRight(WebhookVerifyError.InvalidSignature("Stripe-Signature has no t= element"))
        _ <- checkToleranceSeconds(ts, tolerance)
        candidates = parts.collect { case ("v1", v) => v }
        expected = hexEncode(
          hmac("HmacSHA256", key.getBytes(StandardCharsets.UTF_8), signedPayload(ts, req))
        )
        _ <- anyConstantTimeMatch(candidates, expected, "Stripe-Signature v1 mismatch")
      yield ()
    }

  def github(secret: Secret): WebhookVerifier =
    hmacSha256("x-hub-signature-256", secret, SignatureEncoding.Hex, prefix = "sha256=")

  def meta(secret: Secret): WebhookVerifier = github(secret)

  def slack(secret: Secret, tolerance: FiniteDuration = 5.minutes): WebhookVerifier = req =>
    withSecret(secret) { key =>
      for
        sig <- req
          .header("x-slack-signature")
          .toRight(WebhookVerifyError.InvalidSignature("missing X-Slack-Signature header"))
        ts <- req
          .header("x-slack-request-timestamp")
          .toRight(WebhookVerifyError.InvalidSignature("missing X-Slack-Request-Timestamp header"))
        _ <- checkToleranceSeconds(ts, tolerance)
        // Re-encoding can alter invalid UTF-8 bytes and break HMAC checks.
        base = s"v0:$ts:".getBytes(StandardCharsets.UTF_8) ++ req.rawBody
        expected = "v0=" + hexEncode(hmac("HmacSHA256", key.getBytes(StandardCharsets.UTF_8), base))
        _ <- constantTimeMatch(sig, expected, "X-Slack-Signature mismatch")
      yield ()
    }

  def shopify(secret: Secret): WebhookVerifier =
    hmacSha256("x-shopify-hmac-sha256", secret, SignatureEncoding.Base64Enc)

  def svix(secret: Secret, tolerance: FiniteDuration = 5.minutes): WebhookVerifier = req =>
    withSecret(secret) { raw =>
      for
        id <- req
          .header("svix-id")
          .toRight(WebhookVerifyError.InvalidSignature("missing svix-id header"))
        ts <- req
          .header("svix-timestamp")
          .toRight(WebhookVerifyError.InvalidSignature("missing svix-timestamp header"))
        sig <- req
          .header("svix-signature")
          .toRight(WebhookVerifyError.InvalidSignature("missing svix-signature header"))
        _ <- checkToleranceSeconds(ts, tolerance)
        key <- decodeSvixKey(raw)
        signed = s"$id.$ts.".getBytes(StandardCharsets.UTF_8) ++ req.rawBody
        expected = Base64.getEncoder.encodeToString(hmac("HmacSHA256", key, signed))
        candidates = sig.split(' ').toList.map(_.split(',').toList).collect {
          case "v1" :: value :: Nil => value
        }
        _ <- anyConstantTimeMatch(candidates, expected, "svix-signature v1 mismatch")
      yield ()
    }

  def resend(secret: Secret, tolerance: FiniteDuration = 5.minutes): WebhookVerifier =
    svix(secret, tolerance)

  def mercadoPago(secret: Secret, tolerance: FiniteDuration = 5.minutes): WebhookVerifier = req =>
    withSecret(secret) { key =>
      for
        sig <- req
          .header("x-signature")
          .toRight(WebhookVerifyError.InvalidSignature("missing x-signature header"))
        parts = parseKvList(sig)
        ts <- parts
          .collectFirst { case ("ts", v) => v }
          .toRight(WebhookVerifyError.InvalidSignature("x-signature has no ts= element"))
        v1 <- parts
          .collectFirst { case ("v1", v) => v }
          .toRight(WebhookVerifyError.InvalidSignature("x-signature has no v1= element"))
        _ <- checkToleranceSeconds(ts, tolerance)
        manifest = List(
          req.query.get("data.id").map(id => s"id:${id.toLowerCase(java.util.Locale.ROOT)};"),
          req.header("x-request-id").map(rid => s"request-id:$rid;"),
          Some(s"ts:$ts;")
        ).flatten.mkString
        expected = hexEncode(
          hmac(
            "HmacSHA256",
            key.getBytes(StandardCharsets.UTF_8),
            manifest.getBytes(StandardCharsets.UTF_8)
          )
        )
        _ <- constantTimeMatch(v1, expected, "x-signature v1 mismatch")
      yield ()
    }

  def hmacSha256(
      header: String,
      secret: Secret,
      encoding: SignatureEncoding = SignatureEncoding.Hex,
      prefix: String = ""
  ): WebhookVerifier =
    genericHmac("HmacSHA256", header, secret, encoding, prefix)

  def hmacSha1(
      header: String,
      secret: Secret,
      encoding: SignatureEncoding = SignatureEncoding.Hex,
      prefix: String = ""
  ): WebhookVerifier =
    genericHmac("HmacSHA1", header, secret, encoding, prefix)

  def secretToken(header: String, secret: Secret): WebhookVerifier = req =>
    withSecret(secret) { expected =>
      req.header(header) match
        case Some(got) => constantTimeMatch(got, expected, s"$header token mismatch")
        case None => Left(WebhookVerifyError.InvalidSignature(s"missing $header header"))
    }

  // Last resort: query tokens leak to logs/Referer; prefer headers or HMAC.
  def secretTokenQuery(param: String, secret: Secret): WebhookVerifier = req =>
    withSecret(secret) { expected =>
      req.query.get(param) match
        case Some(got) => constantTimeMatch(got, expected, s"$param token mismatch")
        case None => Left(WebhookVerifyError.InvalidSignature(s"missing $param query param"))
    }

  private def genericHmac(
      algo: String,
      header: String,
      secret: Secret,
      encoding: SignatureEncoding,
      prefix: String
  ): WebhookVerifier = req =>
    withSecret(secret) { key =>
      req.header(header) match
        case None => Left(WebhookVerifyError.InvalidSignature(s"missing $header header"))
        case Some(raw) =>
          val got = if prefix.nonEmpty then raw.stripPrefix(prefix) else raw
          val mac = hmac(algo, key.getBytes(StandardCharsets.UTF_8), req.rawBody)
          val expected = encoding match
            case SignatureEncoding.Hex => hexEncode(mac)
            case SignatureEncoding.Base64Enc => Base64.getEncoder.encodeToString(mac)
          constantTimeMatch(got, expected, s"$header mismatch")
    }

  private def withSecret(secret: Secret)(
      fn: String => Either[WebhookVerifyError, Unit]
  ): Either[WebhookVerifyError, Unit] =
    secret.value match
      case Left(_) => Left(WebhookVerifyError.MissingSecret(secret.name))
      // SecretKeySpec rejects empty keys; report missing secret instead.
      case Right(v) if v.isEmpty => Left(WebhookVerifyError.MissingSecret(secret.name))
      case Right(v) => fn(v)

  private def hmac(algo: String, key: Array[Byte], data: Array[Byte]): Array[Byte] =
    val mac = Mac.getInstance(algo)
    mac.init(new SecretKeySpec(key, algo))
    mac.doFinal(data)

  private def signedPayload(ts: String, req: WebhookRequest): Array[Byte] =
    s"$ts.".getBytes(StandardCharsets.UTF_8) ++ req.rawBody

  private def hexEncode(bytes: Array[Byte]): String =
    bytes.map(b => f"${b & 0xff}%02x").mkString

  private def parseKvList(header: String): List[(String, String)] =
    header
      .split(',')
      .toList
      .map(_.trim.split("=", 2).toList)
      .collect { case k :: v :: Nil => (k, v) }

  private def decodeSvixKey(raw: String): Either[WebhookVerifyError, Array[Byte]] =
    try Right(Base64.getDecoder.decode(raw.stripPrefix("whsec_")))
    catch
      case _: IllegalArgumentException =>
        Left(WebhookVerifyError.InvalidSignature("svix secret is not valid base64"))

  private def constantTimeMatch(
      got: String,
      expected: String,
      detail: String
  ): Either[WebhookVerifyError, Unit] =
    Either.cond(
      ConstantTime.equalUtf8(got, expected),
      (),
      WebhookVerifyError.InvalidSignature(detail)
    )

  private def anyConstantTimeMatch(
      candidates: List[String],
      expected: String,
      detail: String
  ): Either[WebhookVerifyError, Unit] =
    // Check every candidate so match position does not leak through timing.
    val anyMatch = candidates
      .map(candidate => ConstantTime.equalUtf8(candidate, expected))
      .foldLeft(false)(_ | _)
    Either.cond(anyMatch, (), WebhookVerifyError.InvalidSignature(detail))

  private def checkToleranceSeconds(
      ts: String,
      tolerance: FiniteDuration
  ): Either[WebhookVerifyError, Unit] =
    ts.toLongOption match
      case None =>
        Left(WebhookVerifyError.InvalidSignature(s"signature timestamp is not a number: $ts"))
      case Some(t) =>
        // Normalize Unix timestamps sent in either seconds or milliseconds.
        val seconds = if t > 100_000_000_000L then t / 1000 else t
        val now = System.currentTimeMillis() / 1000
        Either.cond(
          math.abs(now - seconds) <= tolerance.toSeconds,
          (),
          WebhookVerifyError.InvalidSignature(
            s"signature timestamp outside tolerance (ts=$seconds now=$now tolerance=${tolerance.toSeconds}s)"
          )
        )

private[marcel] object ConstantTime:
  // API extraction filters declarations; keep this helper framework-internal.
  private[marcel] def equalUtf8(got: String, expected: String): Boolean =
    MessageDigest.isEqual(
      got.getBytes(StandardCharsets.UTF_8),
      expected.getBytes(StandardCharsets.UTF_8)
    )
