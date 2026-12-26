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

/** JWT codec for the framework's auth flow. HMAC-SHA256 over the app's auth secret. Claims are
  * minimal: `sub` is the User ref (the projection's UUIDv7 id), `iat`/`exp` are timestamps. No
  * refresh tokens — clients re-login when expired.
  */
object JwtCodec:

  enum Error:
    case Expired, BadSignature, Malformed, Missing

    /** A time claim the verifier's own clock rejected, such as an `iat` in the future. The cause is
      * a wrong clock, not a wrong secret as in [[BadSignature]].
      */
    case ClockRejected

  final case class Claims(userId: RefTo[User], iat: Option[Instant], exp: Option[Instant])

  /** @param withIssuedAt
    *   emit the `iat` claim. The supervisor's token omits it: a restored microVM's clock can run
    *   behind the host's, and java-jwt rejects an `iat` in its future. `exp` is the replay control.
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
