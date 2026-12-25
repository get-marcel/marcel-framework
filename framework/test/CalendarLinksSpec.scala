package marcel.test

import marcel.values.{DateTimeInterval, NonEmptyString}
import marcel.extras.calendar.{CalendarEvent, CalendarLinks}
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.time.Instant
import IntervalTestSupport.built

/** `marcel.extras.calendar.CalendarLinks` — the two app-facing outputs. Escaping, folding and
  * percent-encoding have their own specs (`ICalTextSpec`, `PercentEncodingSpec`); what is checked
  * here is the assembled link and calendar object.
  */
class CalendarLinksSpec extends FunSuite:

  private val startAt = Instant.parse("2026-08-18T12:00:00Z")
  private val endAt = Instant.parse("2026-08-18T13:00:00Z")
  private val stampedAt = Instant.parse("2026-08-18T11:00:00Z")
  private val uid = NonEmptyString.unsafe("appointment-42@demo")

  private def eventOf(
      title: String = "Corte",
      location: Option[String] = None,
      description: Option[String] = None
  ): CalendarEvent =
    CalendarEvent
      .of(built(DateTimeInterval.exclusive(startAt, endAt)), title, location, description)
      .fold(error => fail(s"unexpected ${error.code}"), identity)

  test("google builds the render URL with encoded values and a literal date-range separator"):
    val link = CalendarLinks.google(
      eventOf(
        title = "Corte & Barba",
        location = Some("Rua A, 10"),
        description = Some("Profissional: João")
      )
    )
    assertEquals(
      link.value,
      "https://calendar.google.com/calendar/render?action=TEMPLATE" +
        "&text=Corte%20%26%20Barba" +
        "&dates=20260818T120000Z/20260818T130000Z" +
        "&details=Profissional%3A%20Jo%C3%A3o" +
        "&location=Rua%20A%2C%2010"
    )

  test("google omits details and location when the event carries none"):
    assertEquals(
      CalendarLinks.google(eventOf()).value,
      "https://calendar.google.com/calendar/render?action=TEMPLATE" +
        "&text=Corte&dates=20260818T120000Z/20260818T130000Z"
    )

  test("ics emits a complete VCALENDAR with CRLF endings and no optional properties"):
    assertEquals(
      CalendarLinks.ics(eventOf(), uid, stampedAt),
      List(
        "BEGIN:VCALENDAR",
        "VERSION:2.0",
        "PRODID:-//Marcel//EN",
        "CALSCALE:GREGORIAN",
        "BEGIN:VEVENT",
        "UID:appointment-42@demo",
        "DTSTAMP:20260818T110000Z",
        "DTSTART:20260818T120000Z",
        "DTEND:20260818T130000Z",
        "SUMMARY:Corte",
        "END:VEVENT",
        "END:VCALENDAR"
      ).mkString("", "\r\n", "\r\n")
    )

  test("ics escapes SUMMARY, LOCATION and DESCRIPTION"):
    val body = CalendarLinks.ics(
      eventOf(
        title = "Corte, barba e sobrancelha",
        location = Some("Rua A, 10; sala 2"),
        description = Some("Obs:\nlevar documento")
      ),
      uid,
      stampedAt
    )
    assert(body.contains("SUMMARY:Corte\\, barba e sobrancelha\r\n"), body)
    assert(body.contains("LOCATION:Rua A\\, 10\\; sala 2\r\n"), body)
    assert(body.contains("DESCRIPTION:Obs:\\nlevar documento\r\n"), body)

  test("ics accepts a custom PRODID and escapes it"):
    val body = CalendarLinks.ics(eventOf(), uid, stampedAt, "-//Acme, Inc//PT")
    assert(body.contains("PRODID:-//Acme\\, Inc//PT\r\n"), body)

  test("ics falls back to the default PRODID when the app passes a blank one"):
    val body = CalendarLinks.ics(eventOf(), uid, stampedAt, "   ")
    assert(body.contains(s"PRODID:${CalendarLinks.DefaultProdId}\r\n"), body)

  test("ics strips a padded PRODID — the primitive behind it no longer trims"):
    val body = CalendarLinks.ics(eventOf(), uid, stampedAt, "  -//Acme//PT  ")
    assert(body.contains("PRODID:-//Acme//PT\r\n"), body)

  test("ics strips unicode whitespace around PRODID, not only ASCII"):
    // U+3000 is whitespace to `strip`/`isBlank` but not to `trim`: this is the case that tells
    // the two apart, and the one a `trim` here would leave in the emitted line.
    val body = CalendarLinks.ics(eventOf(), uid, stampedAt, "\u3000-//Acme//PT\u3000")
    assert(body.contains("PRODID:-//Acme//PT\r\n"), body)
    val blank = CalendarLinks.ics(eventOf(), uid, stampedAt, "\u3000")
    assert(blank.contains(s"PRODID:${CalendarLinks.DefaultProdId}\r\n"), blank)

  test("ics folds a long property and every physical line fits in 75 octets"):
    val body = CalendarLinks.ics(
      eventOf(description = Some("Reunião com a equipe de produção " * 6)),
      uid,
      stampedAt
    )
    body
      .split("\r\n", -1)
      .foreach(line => assert(line.getBytes(StandardCharsets.UTF_8).length <= 75, line))
    assert(body.contains("DESCRIPTION:Reuni"), body)
    // Unfolding restores the single logical DESCRIPTION line.
    assert(body.split("\r\n ", -1).mkString.contains("de produção Reunião"), body)
