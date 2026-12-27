package marcel.codec

import java.net.URLDecoder
import java.nio.charset.StandardCharsets

object PercentEncoding:

  def encode(raw: String): String =
    raw
      .getBytes(StandardCharsets.UTF_8)
      .map(octet => if isUnreserved(octet) then octet.toChar.toString else percent(octet))
      .mkString

  /** `encode` applied to each segment of a `/`-separated path. */
  def encodePath(path: String): String = path.split("/", -1).map(encode).mkString("/")

  /** The inverse of `encode`: `%XX` escapes decode as UTF-8 and `+` stays a plus. `None` for a
    * malformed escape such as `%G1`.
    */
  def decode(encoded: String): Option[String] =
    try Some(URLDecoder.decode(encoded.replace("+", "%2B"), StandardCharsets.UTF_8.name))
    catch case _: IllegalArgumentException => None

  // RFC unreserved chars are ASCII; JVM and Scala.js Unicode sets vary.
  // complexity-allow: one byte predicate keeps RFC ASCII ranges explicit.
  def isUnreserved(octet: Byte): Boolean =
    val char = octet.toChar
    octet >= 0 &&
    ((char >= 'A' && char <= 'Z') || (char >= 'a' && char <= 'z') || (char >= '0' && char <= '9') ||
      char == '-' || char == '.' || char == '_' || char == '~')

  private val HexDigits = "0123456789ABCDEF"

  private def percent(octet: Byte): String =
    val unsigned = octet & 0xff
    s"%${HexDigits(unsigned >> 4)}${HexDigits(unsigned & 0x0f)}"
