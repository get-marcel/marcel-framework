package marcel.test

import marcel.values.DateTimeInterval
import marcel.extras.calendar.{CalendarEvent, CalendarEventError}
import munit.FunSuite

import java.time.Instant
import IntervalTestSupport.built

class CalendarEventSpec extends FunSuite:

  private val startAt = Instant.parse("2026-08-18T12:00:00Z")
  private val endAt = Instant.parse("2026-08-18T13:00:00Z")
  private val period = built(DateTimeInterval.exclusive(startAt, endAt))

  test("of parses captured facts and trims the optional text"):
    val event = CalendarEvent
      .of(period, "  Corte  ", location = Some("  Rua A  "), description = Some("x"))
      .fold(error => fail(s"unexpected ${error.code}"), identity)
    assertEquals(event.title.value, "Corte")
    assertEquals(event.location.map(_.value), Some("Rua A"))
    assertEquals(event.description.map(_.value), Some("x"))
    assertEquals(event.period, period)

  test("of strips unicode whitespace, not only ASCII"):
    // U+3000 separates `strip` from `trim`: with `trim` the title would keep its padding and an
    // ideographic-space-only location would survive as content instead of collapsing to None.
    val event = CalendarEvent
      .of(period, "\u3000Corte\u3000", location = Some("\u3000Rua A\u3000"))
      .fold(error => fail(s"unexpected ${error.code}"), identity)
    assertEquals(event.title.value, "Corte")
    assertEquals(event.location.map(_.value), Some("Rua A"))

  test("of rejects a unicode-whitespace-only title and drops such a location"):
    assertEquals(CalendarEvent.of(period, "\u3000"), Left(CalendarEventError.BlankTitle))
    val event = CalendarEvent
      .of(period, "Corte", location = Some("\u3000"))
      .fold(error => fail(s"unexpected ${error.code}"), identity)
    assertEquals(event.location, None)

  test("of collapses blank optional text to None"):
    val event = CalendarEvent
      .of(period, "Corte", location = Some("   "), description = Some(""))
      .fold(error => fail(s"unexpected ${error.code}"), identity)
    assertEquals(event.location, None)
    assertEquals(event.description, None)

  test("of defaults location and description to None"):
    val event = CalendarEvent
      .of(period, "Corte")
      .fold(error => fail(s"unexpected ${error.code}"), identity)
    assertEquals(event.location, None)
    assertEquals(event.description, None)

  test("of rejects a blank title"):
    assertEquals(CalendarEvent.of(period, "   "), Left(CalendarEventError.BlankTitle))

  test("of rejects a year iCalendar cannot write in four digits"):
    // Guards the formatter's `require`: app data fails here as a value, never as an exception.
    val negativeYear = Instant.parse("-0001-01-01T00:00:00Z")
    val fiveDigitYear = Instant.parse("+10000-01-01T00:00:00Z")
    assertEquals(
      CalendarEvent.of(built(DateTimeInterval.exclusive(negativeYear, endAt)), "Corte"),
      Left(CalendarEventError.YearOutOfRange)
    )
    assertEquals(
      CalendarEvent.of(built(DateTimeInterval.exclusive(startAt, fiveDigitYear)), "Corte"),
      Left(CalendarEventError.YearOutOfRange)
    )

  test("of accepts the boundary years iCalendar can write"):
    assert(
      CalendarEvent
        .of(
          built(
            DateTimeInterval.exclusive(
              Instant.parse("0000-01-01T00:00:00Z"),
              Instant.parse("9999-12-31T23:59:59Z")
            )
          ),
          "Corte"
        )
        .isRight
    )

  test("of checks the year before the title, and every error exposes a stable code"):
    val negativeYear = Instant.parse("-0001-01-01T00:00:00Z")
    assertEquals(
      CalendarEvent.of(built(DateTimeInterval.exclusive(negativeYear, endAt)), ""),
      Left(CalendarEventError.YearOutOfRange)
    )
    assertEquals(CalendarEventError.BlankTitle.code, "CALENDAR_EVENT_BLANK_TITLE")
    assertEquals(CalendarEventError.YearOutOfRange.code, "CALENDAR_EVENT_YEAR_OUT_OF_RANGE")
