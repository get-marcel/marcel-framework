---
name: "add-to-calendar"
description: "Use when the user must be able to put something from the app into THEIR OWN calendar — an 'add to calendar' / 'adicionar à agenda' button, a Google Calendar link, an Apple Calendar / Outlook .ics download, or an .ics attached to a confirmation email. Covers marcel.extras.calendar (CalendarEvent, CalendarLinks.google / .ics) and the DownloadFile link, why the event must be built from the booking's CAPTURED facts rather than the current catalog row, and why a confirmation code or any secret must never travel in a calendar resource."
---

# Add to calendar

This skill is about the USER's calendar — exporting an instant the app
already knows about. It has nothing to do with scheduling work the APP
does at an instant (`emitAt`, jobs, crons, temporal rules); that is the
`scheduling` skill.

Use `marcel.extras.calendar`. Do not hand-roll the link or the file: three
generated apps did, and produced three different broken calendars.

## The three rules

**1. Use `CalendarLinks`, never a hand-written encoder or ICS string.**

An ICS `SUMMARY`/`LOCATION`/`DESCRIPTION` is a TEXT value: a comma, a
semicolon, a backslash or a line break must be escaped, lines fold at 75
octets, and line endings are CRLF. A URL parameter is percent-encoded over
UTF-8 OCTETS — one `%XX` per `Char` mangles every accented name, and
`java.net.URLEncoder` does not exist on Scala.js anyway. `CalendarLinks`
owns all of it.

**2. Build the `CalendarEvent` from the booking's CAPTURED facts.**

Its own `period` (stored, or derived from the captured start and
duration), the service name and address as stored on the booking — never `db.services.find(...)` at render time. Editing a service
must not retroactively change the duration, name or place of an event a
customer already added to their calendar.

**3. Never put the confirmation/lookup code — or any secret — in the event.**

The link travels to a third-party server and lands in browser history and
referrer headers. `CalendarEvent` deliberately has no field for it. Link to
the page that ASKS for the code instead of carrying it. Same for tokens,
signed URLs, and internal ids that grant access.

## Wrong / right

<!-- compile-check-skip: the WRONG example is not meant to compile -->
```scala
// WRONG — hand-rolled, recomputed from the live catalog, and it leaks the
// cancellation credential into a third-party URL.
val service = db.services.find(appointment.serviceId).get
val details = s"Serviço: ${service.name}, código: ${appointment.bookingCode}"
val url = s"https://calendar.google.com/calendar/render?action=TEMPLATE" +
  s"&text=${encode(service.name)}" +
  s"&dates=${fmt(appointment.startAt)}/${fmt(appointment.startAt.plusMillis(service.duration.millis))}" +
  s"&details=${encode(details)}"
```

<!-- compile-check -->
```scala
// RIGHT — captured facts, no credential, escaping/encoding owned by the framework.
import marcel.extras.calendar.{CalendarEvent, CalendarEventError}

case class BookedVisit(
    period: DateTimeInterval,
    serviceName: String,
    address: Option[String]
)

def calendarEventOf(visit: BookedVisit): Either[CalendarEventError, CalendarEvent] =
  CalendarEvent.of(
    period = visit.period,
    title = visit.serviceName,
    location = visit.address,
    description = Some("Chegue 10 minutos antes.")
  )
```

Every field comes from what the booking captured, never recomputed from the
current service. A blank `location` collapses to `None`. The
`DateTimeInterval` already ends after it starts (RFC 5545 requires
`DTEND > DTSTART`), and `CalendarEvent.of` rejects a blank title, so the
failure lands where you build the event, not in the user's calendar app.

## Rendering the link

Offer `CalendarLinks.google` by default — it is one link, no download, and
it works on every device with a Google account.

<!-- compile-check-js -->
```scala
// js/pages/BookingConfirmedPage.scala
import marcel.extras.calendar.{CalendarEvent, CalendarLinks}

def googleCalendarLink[Msg](event: CalendarEvent): Html[Msg] =
  Link(CalendarLinks.google(event), attrs = List(target := "_blank"))(
    text("Adicionar ao Google Agenda")
  )
```

Add an `.ics` download when the brief or the audience calls for Apple
Calendar or Outlook. `Link(DownloadFile(...))` hands the body to the browser,
which saves it — no server route, no file storage, nothing to authorize.

<!-- compile-check-js -->
```scala
import java.time.Instant
import marcel.extras.calendar.{CalendarEvent, CalendarLinks}

def icsDownloadLink[Msg](
    event: CalendarEvent,
    calendarUid: NonEmptyString,
    appointmentCreatedAt: Instant
): Html[Msg] =
  val icsBody = CalendarLinks.ics(event, uid = calendarUid, dtStamp = appointmentCreatedAt)
  val icsFile = DownloadFile(
    fileName = NonEmptyString.unsafe("agendamento.ics"),
    content = DownloadContent.Text(icsBody, TextMediaType.Calendar)
  )
  Link(icsFile)(text("Baixar .ics"))
```

Two parameters worth understanding:

- **`uid`** must be globally unique and STABLE for this event (RFC 5545
  §3.8.4.7) — a calendar client uses it to recognize a re-import as the same
  event instead of a duplicate. Derive it from the row's identity
  (`NonEmptyString.unsafe(s"appointment-${appointment.id.value}@meu-app")`),
  never from a random value regenerated on each render.
- **`dtStamp`** is when the calendar object was created. It is a parameter,
  not an ambient `now`, so the output is pure and deterministic: pass the
  booking's own `createdAt` from a page (the generated `.ics` then stays
  byte-identical across re-renders), or `ports.clock.now_!()` from a handler.

## Attaching the `.ics` to an email

`CalendarLinks.ics` returns the raw body for the JVM side — a confirmation
email attachment, an HTTP response. Same rules: captured facts, no
credential.

<!-- compile-check -->
```scala
import marcel.extras.calendar.{CalendarEvent, CalendarLinks}

def icsAttachmentBody(event: CalendarEvent, uid: NonEmptyString, bookedAt: Instant): String =
  CalendarLinks.ics(event, uid, dtStamp = bookedAt)
```

## Reference

`marcel.extras.calendar` (ships with the framework; no dependency to add):

- `CalendarEvent.of(period: DateTimeInterval, title, location = None, description = None): Either[CalendarEventError, CalendarEvent]`
  — captured facts. Trims the title, collapses blank `location`/`description`
  to `None`. No field for codes or secrets, by design.
- `CalendarEventError` — `BlankTitle`, `YearOutOfRange`; each has a `.code`.
- `CalendarLinks.google(event): UrlString` — Google Calendar `render` link, for `Link(...)`.
- `CalendarLinks.ics(event, uid: NonEmptyString, dtStamp: Instant, prodId: String = "-//Marcel//EN"): String`
  — a full VCALENDAR/VEVENT body; a page offers it as
  `Link(DownloadFile(fileName, DownloadContent.Text(body, TextMediaType.Calendar)))`.
