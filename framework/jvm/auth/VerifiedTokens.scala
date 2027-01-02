package marcel.auth

import java.time.Instant
import java.util.concurrent.ConcurrentHashMap

/** Verifies session tokens with `checkToken`, which must check the signature and the expiry. It
  * remembers about `maxTokens` accepted tokens and does not check their signature again. Every call
  * checks the expiry.
  */
private[auth] final class VerifiedTokens(
    maxTokens: Int,
    checkToken: String => Option[JwtCodec.Claims]
):
  // Mutable to outlive a request: a signature costs more to check than to find.
  private val claimsByToken = ConcurrentHashMap[String, JwtCodec.Claims]()

  def verify(token: String): Option[JwtCodec.Claims] =
    Option(claimsByToken.get(token)).filter(_.exp.exists(_.isAfter(Instant.now()))).orElse {
      val claims = checkToken(token)
      claims.foreach { tokenClaims =>
        if claimsByToken.size >= maxTokens then claimsByToken.clear()
        claimsByToken.put(token, tokenClaims)
      }
      claims
    }
