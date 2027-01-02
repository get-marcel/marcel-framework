package marcel.auth

import marcel.core.RefTo
import marcel.entity.User
import munit.FunSuite

import java.time.Instant
import scala.concurrent.duration.*

class VerifiedTokensSpec extends FunSuite:

  private val secret = Array.fill[Byte](32)(1)
  private val ana = RefTo[User]("ana")
  private val bia = RefTo[User]("bia")

  private def tokenOf(user: RefTo[User], ttl: FiniteDuration = 1.hour): String =
    JwtCodec.sign(secret, user, Instant.now(), ttl)

  private def subjectIn(tokens: VerifiedTokens, token: String): Option[RefTo[User]] =
    tokens.verify(token, Instant.now()).map(_.userId)

  test("a token keeps its own subject each time it is verified"):
    val tokens = VerifiedTokens(secret, maxTokens = 10)
    val (first, second) = (tokenOf(ana), tokenOf(bia))
    assertEquals(
      List(first, second, first, second).map(subjectIn(tokens, _)),
      List(Some(ana), Some(bia), Some(ana), Some(bia))
    )

  test("a token accepted before is refused once it expires"):
    val tokens = VerifiedTokens(secret, maxTokens = 10)
    val token = tokenOf(ana, ttl = 2.seconds)
    assertEquals(subjectIn(tokens, token), Some(ana))
    Thread.sleep(2100)
    assertEquals(subjectIn(tokens, token), None)

  test("a changed, foreign or malformed token is refused, also after a valid one"):
    val tokens = VerifiedTokens(secret, maxTokens = 10)
    val token = tokenOf(ana)
    assertEquals(subjectIn(tokens, token), Some(ana))
    val foreign = JwtCodec.sign(Array.fill[Byte](32)(2), ana, Instant.now(), 1.hour)
    List(token.dropRight(4) + "AAAA", foreign, "not-a-jwt").foreach(refused =>
      assertEquals(subjectIn(tokens, refused), None, refused)
    )

  test("more tokens than the limit still verify"):
    val tokens = VerifiedTokens(secret, maxTokens = 1)
    val (first, second) = (tokenOf(ana), tokenOf(bia))
    assertEquals(
      List(first, second, first).map(subjectIn(tokens, _)),
      List(Some(ana), Some(bia), Some(ana))
    )
