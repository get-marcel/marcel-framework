package marcel.extras.calendar

import marcel.codec.PercentEncoding
import marcel.values.{NonEmptyString, UrlString}

import java.time.Instant

/** "Add to calendar" for a [[CalendarEvent]]: a Google Calendar link and an `.ics` body.
  *
  * Everything here is pure and cross-compiled, so a Tyrian page builds the link in the browser from
  * the same code a JVM handler would use to attach an `.ics` to an email.
  *
  * The one rule the types cannot state: put nothing secret in the event. See [[CalendarEvent]].
  */
object CalendarLinks:

  /** `PRODID` identifies the software that produced the calendar object (RFC 5545 §3.7.3). Apps may
    * pass their own; nothing depends on the value, which is why a blank one falls back here
    * (`NonEmptyString.parseOrElse`) instead of forcing every caller to build a validated string for
    * a field no reader acts on.
    */
  val DefaultProdId: String = "-//Marcel//EN"

  private val FallbackProdId: NonEmptyString = NonEmptyString.unsafe(DefaultProdId)

  private val GoogleRenderUrl = "https://calendar.google.com/calendar/render"

  /** A Google Calendar "create event" link.
    *
    * `dates` is the UTC range in iCalendar basic format (`yyyyMMdd'T'HHmmss'Z'`), separated by a
    * literal `/` — a legal query character and the shape Google documents. Every other value is
    * percent-encoded over UTF-8, so accented text, `&`, `#`, `+` and line breaks survive intact.
    */
  def google(event: CalendarEvent): UrlString =
    // Values are encoded as they enter the list; the names are literals that need no encoding.
    val encodedParams: List[(String, String)] =
      List(
        "action" -> "TEMPLATE",
        "text" -> PercentEncoding.encode(event.title.value),
        "dates" -> googleDates(event)
      )
        ::: event.description.map(text => "details" -> PercentEncoding.encode(text.value)).toList
        ::: event.location.map(text => "location" -> PercentEncoding.encode(text.value)).toList
    UrlString.unsafe(
      encodedParams
        .map((name, encodedValue) => s"$name=$encodedValue")
        .mkString(s"$GoogleRenderUrl?", "&", "")
    )

  private def googleDates(event: CalendarEvent): String =
    // Both endpoints are digits, 'T' and 'Z' — all unreserved, so the range needs no encoding.
    s"${ICalText.formatUtcBasic(event.period.start)}/${ICalText.formatUtcBasic(event.period.end)}"

  /** A complete VCALENDAR/VEVENT body for the event: CRLF line endings, TEXT values escaped, lines
    * folded at 75 octets, timestamps in UTC.
    *
    * `uid` must be globally unique and STABLE for this event (RFC 5545 §3.8.4.7) — a calendar
    * client uses it to recognize a re-import as the same event rather than a duplicate. Derive it
    * from the row's identity, e.g.
    * `NonEmptyString.unsafe(s"appointment-${appointment.id.value}@my-app")`.
    *
    * `dtStamp` is when this calendar object was created (RFC 5545 §3.8.7.2). It is a parameter
    * rather than a `now` read inside the function so the output stays pure and deterministic: pass
    * `ports.clock.now_!()` from a handler, or — better for a page that re-renders — the booking's
    * own creation instant, which keeps the generated `.ics` byte-identical across renders.
    */
  def ics(
      event: CalendarEvent,
      uid: NonEmptyString,
      dtStamp: Instant,
      prodId: String = DefaultProdId
  ): String =
    val contentLines: List[String] =
      List(
        "BEGIN:VCALENDAR",
        "VERSION:2.0",
        s"PRODID:${ICalText.escape(NonEmptyString.parseOrElse(prodId.strip, FallbackProdId).value)}",
        "CALSCALE:GREGORIAN",
        "BEGIN:VEVENT",
        s"UID:${ICalText.escape(uid.value)}",
        s"DTSTAMP:${ICalText.formatUtcBasic(dtStamp)}",
        s"DTSTART:${ICalText.formatUtcBasic(event.period.start)}",
        s"DTEND:${ICalText.formatUtcBasic(event.period.end)}",
        s"SUMMARY:${ICalText.escape(event.title.value)}"
      )
        ::: event.location.map(text => s"LOCATION:${ICalText.escape(text.value)}").toList
        ::: event.description.map(text => s"DESCRIPTION:${ICalText.escape(text.value)}").toList
        ::: List("END:VEVENT", "END:VCALENDAR")
    contentLines.map(ICalText.foldContentLine).mkString("", ICalText.Crlf, ICalText.Crlf)
