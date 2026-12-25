package marcel.test

import java.time.Instant
import java.time.temporal.ChronoUnit

import com.auth0.jwt.JWT
import com.auth0.jwt.algorithms.Algorithm
import marcel.auth.JwtCodec
import marcel.core.RefTo
import marcel.entity.User
import munit.FunSuite

import scala.concurrent.duration.*

/** Covers the JWT layer used by the auth middleware. Roundtrip + the three failure modes the
  * verifier surfaces (signature, expiry, malformed). Anchors the contract that the runtime relies
  * on — if any of these slip, login becomes spoofable or every browser logs out.
  */
class JwtCodecSpec extends FunSuite:

  private val secret: Array[Byte] =
    val b = new Array[Byte](64)
    new java.security.SecureRandom().nextBytes(b)
    b

  private val otherSecret: Array[Byte] =
    val b = new Array[Byte](64)
    new java.security.SecureRandom().nextBytes(b)
    b

  private val userId: RefTo[User] = RefTo[User]("019e2188-aaaa-7000-8000-000000000001")
  private val now: Instant = Instant.now()

  test("sign + verify roundtrip preserves userId and timestamps"):
    val token = JwtCodec.sign(secret, userId, now, 1.hour)
    JwtCodec.verify(secret, token) match
      case Right(claims) =>
        assertEquals(claims.userId, userId)
        // JWT time claims carry whole seconds.
        assertEquals(claims.iat, Some(now.truncatedTo(ChronoUnit.SECONDS)))
        assertEquals(
          claims.exp,
          Some(now.plusMillis(1.hour.toMillis).truncatedTo(ChronoUnit.SECONDS))
        )
      case Left(err) => fail(s"verify must accept a freshly-signed token, got: $err")

  test("verify rejects a token signed with a different secret as BadSignature"):
    val token = JwtCodec.sign(secret, userId, now, 1.hour)
    JwtCodec.verify(otherSecret, token) match
      case Left(JwtCodec.Error.BadSignature) => ()
      case other => fail(s"expected BadSignature, got: $other")

  test("verify rejects an expired token as Expired"):
    // Sign with negative TTL so the token is already past exp at issue time.
    val expired = JwtCodec.sign(secret, userId, now.minusMillis(10.minutes.toMillis), 1.minute)
    JwtCodec.verify(secret, expired) match
      case Left(JwtCodec.Error.Expired) => ()
      case other => fail(s"expected Expired, got: $other")

  test("verify rejects a malformed token as Malformed"):
    JwtCodec.verify(secret, "not-a-jwt") match
      case Left(JwtCodec.Error.Malformed) => ()
      case other => fail(s"expected Malformed for 'not-a-jwt', got: $other")

  test("verify rejects a tampered payload (signature mismatch)"):
    val token = JwtCodec.sign(secret, userId, now, 1.hour)
    // Flip the last char of the payload section to break the signature without breaking the JWT
    // structure (3 dot-separated base64url segments). java-jwt surfaces this as BadSignature.
    val parts = token.split('.')
    val flippedPayload =
      parts(1).updated(parts(1).length - 1, if parts(1).last == 'A' then 'B' else 'A')
    val tampered = s"${parts(0)}.$flippedPayload.${parts(2)}"
    JwtCodec.verify(secret, tampered) match
      case Left(JwtCodec.Error.BadSignature) => ()
      case Left(JwtCodec.Error.Malformed) => () // some payload edits decode to invalid JSON
      case other => fail(s"expected BadSignature or Malformed for tampered token, got: $other")

  //
  // The supervisor's internal-admin token is minted on the HOST and verified inside a microVM
  // guest, whose CLOCK_REALTIME a snapshot restore leaves frozen at snapshot time. These pin the
  // behaviour that made every wake a cold boot for a month, and the fix.

  test("a future iat is ClockRejected, not BadSignature"):
    // The distinction matters operationally: for a month this was reported as an auth-secret
    // mismatch, sending the investigation after a stolen secret instead of a stale clock.
    val fromTheFuture = JwtCodec.sign(secret, userId, now.plusMillis(12.minutes.toMillis), 1.hour)
    JwtCodec.verify(secret, fromTheFuture) match
      case Left(JwtCodec.Error.ClockRejected) => ()
      case other => fail(s"expected ClockRejected for a future iat, got: $other")

  test("omitting iat makes a token minted in the verifier's future verify cleanly"):
    // Exactly the supervisor token's situation: minted from host time, verified by a guest whose
    // clock sits 12 minutes in the past. With no `iat` there is nothing to compare.
    val token =
      JwtCodec.sign(
        secret,
        userId,
        now.plusMillis(12.minutes.toMillis),
        1.hour,
        withIssuedAt = false
      )
    JwtCodec.verify(secret, token) match
      case Right(claims) =>
        assertEquals(claims.userId, userId)
        assertEquals(claims.iat, None)
      case Left(err) => fail(s"an iat-less token must verify against any clock, got: $err")

  test("dropping iat does NOT drop exp — replay protection is unaffected"):
    val expired =
      JwtCodec.sign(
        secret,
        userId,
        now.minusMillis(10.minutes.toMillis),
        1.minute,
        withIssuedAt = false
      )
    JwtCodec.verify(secret, expired) match
      case Left(JwtCodec.Error.Expired) => ()
      case other => fail(s"expected Expired, got: $other")

  test("an iat-less token is still signature-checked"):
    val token = JwtCodec.sign(secret, userId, now, 1.hour, withIssuedAt = false)
    JwtCodec.verify(otherSecret, token) match
      case Left(JwtCodec.Error.BadSignature) => ()
      case other => fail(s"expected BadSignature, got: $other")

  test("session tokens keep iat by default"):
    // The opt-out is scoped to the one token that crosses a clock boundary; user sessions are
    // minted and verified by the same process and keep the claim.
    val token = JwtCodec.sign(secret, userId, now, 1.hour)
    assert(JwtCodec.verify(secret, token).exists(_.iat.isDefined), "session tokens must carry iat")

  test("a token without exp verifies with no expiry claim"):
    val token = JWT.create().withSubject(userId.value).sign(Algorithm.HMAC256(secret))
    assertEquals(JwtCodec.verify(secret, token), Right(JwtCodec.Claims(userId, None, None)))
