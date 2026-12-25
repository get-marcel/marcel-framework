package marcel.server

import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec

private[marcel] object HmacSha256:
  private val Algorithm = "HmacSHA256"

  def digest(key: Array[Byte], message: Array[Byte]): Array[Byte] =
    val mac = Mac.getInstance(Algorithm)
    mac.init(new SecretKeySpec(key, Algorithm))
    mac.doFinal(message)
