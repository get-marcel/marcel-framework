package marcel.auth

import com.auth0.jwt.JWT
import com.auth0.jwt.algorithms.Algorithm
import com.auth0.jwt.exceptions.{
  InvalidClaimException,
  JWTDecodeException,
  JWTVerificationException,
  SignatureVerificationException,
  TokenExpiredException
}
import marcel.core.RefTo
import marcel.entity.User

import java.time.Instant
import scala.concurrent.duration.FiniteDuration

/** JWT codec for the framework's auth flow. HMAC-SHA256 over a per-app secret managed by the Code
  * Runner. Claims are minimal: `sub` is the User ref (the projection's UUIDv7 id), `iat`/`exp` are
  * timestamps. No refresh tokens — clients re-login when expired.
  */
object JwtCodec:

  enum Error:
    case Expired, BadSignature, Malformed, Missing

    /** A time claim the verifier rejected against ITS OWN clock — today only an `iat` in the
      * future. Kept distinct from [[BadSignature]] because the two demand opposite responses and
      * were indistinguishable for a month: a microVM restored with a frozen `CLOCK_REALTIME` reads
      * a correctly-signed token as issued in its future, and `AppAdmin.verifyGuestAuthSecret` duly
      * reported it as `!!! AUTH-SECRET MISMATCH` — sending the investigation after a stolen secret
      * rather than a stale clock.
      */
    case ClockRejected

  final case class Claims(userId: RefTo[User], iat: Option[Instant], exp: Option[Instant])

  /** @param withIssuedAt
    *   emit the `iat` claim. Session tokens keep it. The supervisor's internal-admin token does
    *   NOT, because it is the one token that crosses a CLOCK BOUNDARY: the supervisor mints it from
    *   the host clock and a microVM guest verifies it against its own, which a snapshot restore
    *   leaves frozen at snapshot time. java-jwt validates `iat` by default with zero leeway, so
    *   that guest rejects a perfectly valid token purely for having been minted "in its future" —
    *   which is what made every wake a cold boot for a month. Omitting the claim removes the
    *   dependency entirely (java-jwt only validates claims that are present) and costs nothing:
    *   `exp` is the replay control, and `iat` has no readers. A frozen guest clock can only run
    *   BEHIND, and `exp` is later than `iat`, so `exp` never fails spuriously in its place.
    *
    * Deliberately not solved by `ignoreIssuedAt()` inside [[verify]]: that would loosen every user
    * session token to fix a control-plane problem.
    */
  def sign(
      secret: Array[Byte],
      userId: RefTo[User],
      now: Instant,
      ttl: FiniteDuration,
      withIssuedAt: Boolean = true
  ): String =
    val algo = Algorithm.HMAC256(secret)
    val base = JWT.create().withSubject(userId.value).withExpiresAt(now.plusMillis(ttl.toMillis))
    (if withIssuedAt then base.withIssuedAt(now) else base).sign(algo)

  def verify(secret: Array[Byte], token: String): Either[Error, Claims] =
    try
      val algo = Algorithm.HMAC256(secret)
      val verifier = JWT.require(algo).build()
      val decoded = verifier.verify(token)
      val sub = decoded.getSubject
      val iat = Option(decoded.getIssuedAtAsInstant)
      val exp = Option(decoded.getExpiresAtAsInstant)
      Right(Claims(RefTo[User](sub), iat, exp))
    catch
      case _: TokenExpiredException => Left(Error.Expired)
      case _: SignatureVerificationException => Left(Error.BadSignature)
      case _: JWTDecodeException => Left(Error.Malformed)
      // Ordered BEFORE the generic JWTVerificationException below, which it extends. java-jwt
      // raises it for a claim that failed against the verifier's clock — an `iat` in the future
      // arrives here, not as a signature failure.
      case _: InvalidClaimException => Left(Error.ClockRejected)
      case _: JWTVerificationException => Left(Error.BadSignature)
