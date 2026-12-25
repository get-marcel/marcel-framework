package marcel.test

import marcel.codec.PercentEncoding
import marcel.values.DateTimeInterval
import marcel.extras.calendar.{CalendarEvent, CalendarLinks, ICalText}
import munit.FunSuite

import java.time.Instant
import IntervalTestSupport.built

/** `marcel.extras.calendar` links and folds in the BROWSER — a page builds the "add to calendar"
  * link itself, so the whole area has to link and behave under Scala.js.
  *
  * The three things that could plausibly differ from the JVM are covered here: UTF-8 octets from
  * `String.getBytes`, code-point iteration while folding, and `java.time` arithmetic (which comes
  * from scala-java-time on this platform). Exhaustive vectors live in the JVM `CalendarLinksSpec`.
  */
class CalendarLinksJsSpec extends FunSuite:

  private val startAt = Instant.parse("2026-08-18T12:00:00Z")
  private val endAt = Instant.parse("2026-08-18T13:00:00Z")

  private def event: CalendarEvent =
    CalendarEvent
      .of(
        built(DateTimeInterval.exclusive(startAt, endAt)),
        "Corte & Barba",
        location = Some("Rua A, 10")
      )
      .fold(error => fail(s"unexpected ${error.code}"), identity)

  test("percent-encoding produces UTF-8 octets on Scala.js"):
    assertEquals(PercentEncoding.encode("São Paulo"), "S%C3%A3o%20Paulo")
    assertEquals(PercentEncoding.encode("😀"), "%F0%9F%98%80")

  test("instants render in the iCalendar UTC form on Scala.js"):
    assertEquals(ICalText.formatUtcBasic(startAt), "20260818T120000Z")

  test("folding counts octets and keeps multi-byte characters whole on Scala.js"):
    assertEquals(ICalText.foldContentLine("a" * 74 + "ã"), s"${"a" * 74}\r\n ã")

  test("a page can build the Google link"):
    assertEquals(
      CalendarLinks.google(event).value,
      "https://calendar.google.com/calendar/render?action=TEMPLATE" +
        "&text=Corte%20%26%20Barba" +
        "&dates=20260818T120000Z/20260818T130000Z" +
        "&location=Rua%20A%2C%2010"
    )
