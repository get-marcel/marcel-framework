package marcel.auth

import com.auth0.jwt.JWT
import com.auth0.jwt.algorithms.Algorithm
import com.auth0.jwt.exceptions.{
  IncorrectClaimException,
  JWTDecodeException,
  JWTVerificationException,
  SignatureVerificationException,
  TokenExpiredException
}

import java.security.KeyFactory
import java.security.interfaces.RSAPublicKey
import java.security.spec.X509EncodedKeySpec
import java.util.Base64

/** The verified identity carried by a Marcel-Cloud broker assertion. The broker (studio) runs the
  * upstream OAuth (Google/GitHub), then mints a short-lived RS256 JWT — the "assertion" — asserting
  * "this person owns `email` at `provider` with stable id `subjectId`". The app verifies the
  * assertion against the broker's public key and turns it into a local `User`.
  */
final case class BrokerIdentity(provider: String, subjectId: String, email: String)

/** Verifies broker identity assertions. The trust model: the broker holds the RSA private key and
  * signs assertions; each app holds only the public half ([[BrokerConfig.publicKey]]) and verifies.
  * There is no shared secret. An assertion is accepted only when its signature checks out AND its
  * `iss` matches the configured broker issuer AND its `aud` is THIS app's id — the audience binding
  * is what stops app A's assertion being replayed into app B (confused-deputy).
  *
  * Assertion claims (minted by the broker):
  *   - `iss` — the broker issuer (e.g. `https://auth.marcel.app`).
  *   - `aud` — the originating app's id (`MARCEL_APP_ID`).
  *   - `sub` — `"<provider>:<subjectId>"` (standard subject form; informational here).
  *   - `provider` — the upstream IdP key (`google` / `github`).
  *   - `subject` — the upstream stable user id.
  *   - `email` — the upstream-verified email.
  *   - `exp` — short (~60s); the assertion is single-use-ish, exchanged immediately for a session.
  */
object BrokerAssertion:

  enum Error:
    case Expired, BadSignature, Malformed, WrongIssuer, WrongAudience, MissingClaim

  /** The only upstream providers the broker mints assertions for. An assertion naming anything else
    * is a broker typo or a forged claim — fail closed rather than link an account to it.
    */
  val KnownProviders: Set[String] = Set("google", "github")

  def verify(cfg: BrokerConfig, token: String): Either[Error, BrokerIdentity] =
    try
      val algo = Algorithm.RSA256(cfg.publicKey, null)
      val decoded = JWT
        .require(algo)
        .withIssuer(cfg.issuer)
        .withAudience(cfg.expectedAudience)
        .build()
        .verify(token)
      val provider = Option(decoded.getClaim("provider").asString())
      val subject = Option(decoded.getClaim("subject").asString())
      val email = Option(decoded.getClaim("email").asString())
      (provider, subject, email) match
        case (Some(p), Some(s), Some(e))
            if BrokerAssertion.KnownProviders.contains(p) && s.nonEmpty && e.nonEmpty =>
          Right(BrokerIdentity(provider = p, subjectId = s, email = e))
        case _ => Left(Error.MissingClaim)
    catch
      case _: TokenExpiredException => Left(Error.Expired)
      case _: SignatureVerificationException => Left(Error.BadSignature)
      // `JWTDecodeException` (malformed token) extends `JWTVerificationException` in java-jwt 4.5.2,
      // so it MUST be matched before the broad case below — otherwise the broad case shadows it and
      // a malformed assertion is misclassified (and the `Malformed` arm is unreachable).
      case _: JWTDecodeException => Left(Error.Malformed)
      case e: IncorrectClaimException =>
        // Issuer / audience mismatch. auth0 4.x reports the offending claim by name on the
        // exception; distinguish so the route can log precisely which check failed.
        Option(e.getClaimName) match
          case Some("iss") => Left(Error.WrongIssuer)
          case Some("aud") => Left(Error.WrongAudience)
          case _ => Left(Error.BadSignature)
      case e: JWTVerificationException =>
        // Other verification failures (older message-only variants). Fall back to a message sniff,
        // case-insensitively, so we still classify issuer/audience where possible.
        val msg = Option(e.getMessage).getOrElse("").toLowerCase
        if msg.contains("issuer") then Left(Error.WrongIssuer)
        else if msg.contains("audience") then Left(Error.WrongAudience)
        else Left(Error.BadSignature)

/** Parses the broker's RSA public key from the PEM/Base64 form App Supervision injects via
  * `MARCEL_BROKER_PUBLIC_KEY`. Accepts either a full PEM block (`-----BEGIN PUBLIC KEY-----` ...)
  * or the bare Base64 of the X.509 SubjectPublicKeyInfo DER. Throws on a malformed key — a
  * misconfigured broker key should fail app boot loudly, not silently disable social login.
  */
object BrokerKeys:
  def parsePublicKey(pemOrBase64: String): RSAPublicKey =
    val base64 = pemOrBase64
      .replace("-----BEGIN PUBLIC KEY-----", "")
      .replace("-----END PUBLIC KEY-----", "")
      .replaceAll("\\s", "")
    val der = Base64.getDecoder.decode(base64)
    val spec = new X509EncodedKeySpec(der)
    KeyFactory.getInstance("RSA").generatePublic(spec).asInstanceOf[RSAPublicKey]
