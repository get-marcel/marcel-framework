package marcel.test

import marcel.server.HmacSha256
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.util.HexFormat

class HmacSha256Spec extends FunSuite:

  test("digest matches RFC 4231 test case 2") {
    val digest = HmacSha256.digest(
      "Jefe".getBytes(StandardCharsets.UTF_8),
      "what do ya want for nothing?".getBytes(StandardCharsets.UTF_8)
    )
    assertEquals(
      HexFormat.of().formatHex(digest),
      "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
    )
  }
