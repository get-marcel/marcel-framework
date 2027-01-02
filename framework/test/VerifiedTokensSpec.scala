package marcel.auth

import marcel.core.RefTo
import marcel.entity.User
import munit.FunSuite

import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*

class VerifiedTokensSpec extends FunSuite:

  private val secret = Array.fill[Byte](32)(1)
  private val ana = RefTo[User]("ana")
  private val bia = RefTo[User]("bia")

  private def tokenOf(user: RefTo[User], ttl: FiniteDuration = 1.hour): String =
    JwtCodec.sign(secret, user, Instant.now(), ttl)

  private final class Presented(maxTokens: Int):
    private val checks = AtomicInteger(0)
    private val tokens = VerifiedTokens(
      maxTokens,
      token =>
        checks.incrementAndGet()
        JwtCodec.verify(secret, token).toOption
    )

    def verify(token: String): (subject: Option[RefTo[User]], wasChecked: Boolean) =
      val before = checks.get
      val claims = tokens.verify(token)
      (subject = claims.map(_.userId), wasChecked = checks.get > before)

  test("an accepted token keeps its own subject and is checked only the first time"):
    val presented = Presented(maxTokens = 10)
    val (first, second) = (tokenOf(ana), tokenOf(bia))
    assertEquals(
      List(first, second, first, second).map(presented.verify),
      List((Some(ana), true), (Some(bia), true), (Some(ana), false), (Some(bia), false))
    )

  test("a token accepted before is refused once it expires"):
    val presented = Presented(maxTokens = 10)
    val token = tokenOf(ana, ttl = 2.seconds)
    assertEquals(presented.verify(token).subject, Some(ana))
    Thread.sleep(2100)
    assertEquals(presented.verify(token).subject, None)

  test("a changed, foreign or malformed token is refused each time, also after a valid one"):
    val presented = Presented(maxTokens = 10)
    val token = tokenOf(ana)
    assertEquals(presented.verify(token).subject, Some(ana))
    val foreign = JwtCodec.sign(Array.fill[Byte](32)(2), ana, Instant.now(), 1.hour)
    List(token.dropRight(4) + "AAAA", foreign, "not-a-jwt").foreach(refused =>
      assertEquals(List.fill(2)(presented.verify(refused)), List.fill(2)((None, true)), refused)
    )

  test("one token more than the limit forgets the ones before it, which still verify"):
    val presented = Presented(maxTokens = 2)
    val (first, second, third) = (tokenOf(ana), tokenOf(bia), tokenOf(RefTo("caio")))
    assertEquals(
      List(first, second, first, third, third, first).map(presented.verify),
      List(
        (Some(ana), true),
        (Some(bia), true),
        (Some(ana), false),
        (Some(RefTo("caio")), true),
        (Some(RefTo("caio")), false),
        (Some(ana), true)
      )
    )
