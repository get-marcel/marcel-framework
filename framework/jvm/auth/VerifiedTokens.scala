package marcel.auth

import java.time.Instant
import java.util.concurrent.ConcurrentHashMap

/** Verifies session tokens signed with `secret`. It remembers about `maxTokens` accepted tokens and
  * does not check their signature again. Every call checks the expiry.
  */
private[auth] final class VerifiedTokens(secret: Array[Byte], maxTokens: Int):
  // Mutable to outlive a request: a signature costs more to check than to find.
  private val accepted = ConcurrentHashMap[String, JwtCodec.Claims]()

  def verify(token: String): Option[JwtCodec.Claims] =
    Option(accepted.get(token)).filter(_.exp.exists(_.isAfter(Instant.now()))).orElse {
      val claims = JwtCodec.verify(secret, token).toOption
      claims.foreach { valid =>
        if accepted.size >= maxTokens then accepted.clear()
        accepted.put(token, valid)
      }
      claims
    }
