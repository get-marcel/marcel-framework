package marcel.test

import marcel.codec.PercentEncoding
import munit.FunSuite

import java.nio.charset.StandardCharsets

class PercentEncodingSpec extends FunSuite:

  test("encode leaves the RFC 3986 unreserved set untouched"):
    val unreserved = "abcxyzABCXYZ0189-._~"
    assertEquals(PercentEncoding.encode(unreserved), unreserved)
    assert(unreserved.getBytes(StandardCharsets.UTF_8).forall(PercentEncoding.isUnreserved))

  test("isUnreserved rejects every ASCII delimiter and every continuation octet"):
    assert(!PercentEncoding.isUnreserved(' '.toByte))
    assert(!PercentEncoding.isUnreserved('/'.toByte))
    assert(!PercentEncoding.isUnreserved('%'.toByte))
    "ã"
      .getBytes(StandardCharsets.UTF_8)
      .foreach(octet => assert(!PercentEncoding.isUnreserved(octet)))

  test("encode percent-encodes the reserved and delimiter characters"):
    assertEquals(PercentEncoding.encode(" "), "%20")
    assertEquals(PercentEncoding.encode("+"), "%2B")
    assertEquals(PercentEncoding.encode("&"), "%26")
    assertEquals(PercentEncoding.encode("#"), "%23")
    assertEquals(PercentEncoding.encode("%"), "%25")
    assertEquals(PercentEncoding.encode("/"), "%2F")
    assertEquals(PercentEncoding.encode(":"), "%3A")
    assertEquals(PercentEncoding.encode(","), "%2C")
    assertEquals(PercentEncoding.encode("\r\n"), "%0D%0A")

  test("encodePath encodes each segment and keeps the slashes"):
    assertEquals(PercentEncoding.encodePath("/covers/my photo.png"), "/covers/my%20photo.png")

  test("encode emits the full UTF-8 sequence of a non-ASCII character"):
    // The bug this replaces: one %XX per Char, which mangles every accented name.
    assertEquals(PercentEncoding.encode("ã"), "%C3%A3")
    assertEquals(PercentEncoding.encode("São Paulo"), "S%C3%A3o%20Paulo")
    assertEquals(
      PercentEncoding.encode("Depilação — João"),
      "Depila%C3%A7%C3%A3o%20%E2%80%94%20Jo%C3%A3o"
    )

  test("encode emits four octets for an astral-plane code point"):
    assertEquals(PercentEncoding.encode("😀"), "%F0%9F%98%80")

  test("encode replaces a lone surrogate, as UTF-8 encoding does, instead of throwing"):
    assertEquals(PercentEncoding.encode("a\uD83D"), "a%3F")

  test("encode of the empty string is the empty string"):
    assertEquals(PercentEncoding.encode(""), "")

  test("decode inverts encode and keeps a plus a plus"):
    List("São Paulo + 😀", "a/b?c#d", "%", "").foreach(raw =>
      assertEquals(PercentEncoding.decode(PercentEncoding.encode(raw)), Some(raw))
    )
    assertEquals(PercentEncoding.decode("a+b%20c"), Some("a+b c"))

  test("decode rejects a malformed escape"):
    assertEquals(PercentEncoding.decode("%G1"), None)
    assertEquals(PercentEncoding.decode("abc%"), None)
