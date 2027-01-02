package marcel.auth

import java.time.Instant
import java.util.concurrent.ConcurrentHashMap

/** Verifies session tokens signed with `secret`, and checks the signature of a token it already
  * accepted only again once it forgot it. The expiry counts on every call.
  */
private[auth] final class VerifiedTokens(secret: Array[Byte], maxTokens: Int):
  private val accepted = ConcurrentHashMap[String, JwtCodec.Claims]()

  def verify(token: String, now: Instant): Option[JwtCodec.Claims] =
    Option(accepted.get(token)).filter(_.exp.exists(_.isAfter(now))).orElse {
      val claims = JwtCodec.verify(secret, token).toOption
      claims.foreach { valid =>
        if accepted.size >= maxTokens then accepted.clear()
        accepted.put(token, valid)
      }
      claims
    }
