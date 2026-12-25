package marcel.test

import marcel.extras.calendar.ICalText
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.time.Instant

/** `marcel.extras.calendar.ICalText` — the three RFC 5545 text rules hand-written ICS generation
  * always gets wrong: TEXT escaping, 75-octet folding, and the UTC timestamp format.
  */
class ICalTextSpec extends FunSuite:

  test("escape escapes exactly the RFC 5545 TEXT escape set"):
    assertEquals(ICalText.escape("Corte, barba"), "Corte\\, barba")
    assertEquals(ICalText.escape("a;b"), "a\\;b")
    assertEquals(ICalText.escape("c:\\path"), "c:\\\\path")
    assertEquals(ICalText.escape("Sala 2: fundos"), "Sala 2: fundos")

  test("escape turns every line-break flavor into a single \\n escape"):
    assertEquals(ICalText.escape("a\r\nb"), "a\\nb")
    assertEquals(ICalText.escape("a\nb"), "a\\nb")
    assertEquals(ICalText.escape("a\rb"), "a\\nb")

  test("escape leaves non-ASCII text alone"):
    assertEquals(ICalText.escape("Depilação"), "Depilação")

  test("escape of the empty string is the empty string"):
    assertEquals(ICalText.escape(""), "")

  test("formatUtcBasic renders the iCalendar UTC date-time form"):
    assertEquals(ICalText.formatUtcBasic(Instant.parse("2026-08-18T12:00:00Z")), "20260818T120000Z")
    assertEquals(ICalText.formatUtcBasic(Instant.parse("2026-01-05T03:07:09Z")), "20260105T030709Z")

  test("formatUtcBasic truncates sub-second precision and converts to UTC"):
    assertEquals(
      ICalText.formatUtcBasic(Instant.parse("2026-01-05T03:07:09.987Z")),
      "20260105T030709Z"
    )
    // -03:00 local midnight is 03:00 UTC on the same day.
    assertEquals(
      ICalText.formatUtcBasic(Instant.parse("2026-01-05T00:00:00-03:00")),
      "20260105T030000Z"
    )

  test("formatUtcBasic pads a low year to four digits"):
    assertEquals(ICalText.formatUtcBasic(Instant.parse("0007-03-04T05:06:07Z")), "00070304T050607Z")

  test("isSupportedYear accepts exactly the four-digit range"):
    assert(ICalText.isSupportedYear(Instant.parse("0000-01-01T00:00:00Z")))
    assert(ICalText.isSupportedYear(Instant.parse("9999-12-31T23:59:59Z")))
    assert(!ICalText.isSupportedYear(Instant.parse("-0001-12-31T23:59:59Z")))
    assert(!ICalText.isSupportedYear(Instant.parse("+10000-01-01T00:00:00Z")))

  test("formatUtcBasic refuses a year it cannot write instead of emitting a malformed timestamp"):
    val _ = intercept[IllegalArgumentException](
      ICalText.formatUtcBasic(Instant.parse("+10000-01-01T00:00:00Z"))
    )
    val _ = intercept[IllegalArgumentException](
      ICalText.formatUtcBasic(Instant.parse("-0001-01-01T00:00:00Z"))
    )

  test("foldContentLine leaves a line of exactly 75 octets alone"):
    val line = "a" * 75
    assertEquals(ICalText.foldContentLine(line), line)

  test("foldContentLine breaks at 75 octets and indents the continuation with one space"):
    assertEquals(ICalText.foldContentLine("a" * 76), s"${"a" * 75}\r\n a")

  test("foldContentLine gives continuations 74 octets, the space taking the 75th"):
    val lines = ICalText.foldContentLine("a" * 200).split("\r\n", -1).toList
    // 75 content octets, then 74 more behind the injected space, then the 51-octet remainder.
    assertEquals(lines.map(_.length), List(75, 75, 52))
    assert(lines.tail.forall(_.startsWith(" ")))

  test("foldContentLine never splits a multi-byte character across the fold"):
    assertEquals(ICalText.foldContentLine("a" * 74 + "ã"), s"${"a" * 74}\r\n ã")

  test("foldContentLine keeps every line within 75 octets for non-ASCII content"):
    ICalText
      .foldContentLine("ção" * 60)
      .split("\r\n", -1)
      .foreach(line => assert(line.getBytes(StandardCharsets.UTF_8).length <= 75, line))

  test("foldContentLine keeps a surrogate pair whole"):
    assertEquals(ICalText.foldContentLine("a" * 72 + "😀"), s"${"a" * 72}\r\n 😀")

  test("unfolding a folded line recovers the original"):
    val original = "Reunião com a equipe — pauta longa, com vírgulas " * 5
    assertEquals(ICalText.foldContentLine(original).split("\r\n ", -1).mkString, original)

  test("foldContentLine of the empty line is the empty line"):
    assertEquals(ICalText.foldContentLine(""), "")
