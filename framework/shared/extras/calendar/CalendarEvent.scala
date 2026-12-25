package marcel.extras.calendar

import marcel.values.{DateTimeInterval, NonEmptyString}

/** Why [[CalendarEvent.of]] rejects its input: a blank title, or a period that starts or ends
  * outside the years iCalendar can write.
  */
enum CalendarEventError:
  case BlankTitle
  case YearOutOfRange

  /** Stable machine-readable code, so an app can map the failure onto its own error catalog without
    * matching on the variant name.
    */
  def code: String = this match
    case BlankTitle => "CALENDAR_EVENT_BLANK_TITLE"
    case YearOutOfRange => "CALENDAR_EVENT_YEAR_OUT_OF_RANGE"

/** The facts of a single calendar event, already captured.
  *
  * Build it from what the booking/appointment ITSELF recorded — its own start and end, the service
  * name and address as they were at booking time — never by re-reading the current catalog row. A
  * catalog edit must not retroactively change the duration, name or place of an event the customer
  * already added to their calendar.
  *
  * There is deliberately NO field for a confirmation/lookup code, token or any other credential. A
  * calendar link travels to a third-party server and lands in browser history and referrer headers;
  * a bearer code placed in `title`, `location` or `description` is disclosed there. Link to a page
  * that asks for the code instead of carrying it.
  */
final case class CalendarEvent private (
    period: DateTimeInterval,
    title: NonEmptyString,
    location: Option[NonEmptyString],
    description: Option[NonEmptyString]
)

object CalendarEvent:

  /** Parse the captured facts into a calendar event.
    *
    * `title` is trimmed and must be non-blank; `location`/`description` are trimmed and a blank
    * value collapses to `None`, so callers can pass an optional field straight through without
    * pre-filtering. Both ends of `period` must fall in a year iCalendar can write (`0000`-`9999`,
    * four digits by RFC 5545).
    */
  def of(
      period: DateTimeInterval,
      title: String,
      location: Option[String] = None,
      description: Option[String] = None
  ): Either[CalendarEventError, CalendarEvent] =
    if !ICalText.isSupportedYear(period.start) || !ICalText.isSupportedYear(period.end) then
      Left(CalendarEventError.YearOutOfRange)
    else
      NonEmptyString
        .parse(title.strip)
        .left
        .map(_ => CalendarEventError.BlankTitle)
        .map(parsedTitle =>
          CalendarEvent(
            period = period,
            title = parsedTitle,
            location = optionalText(location),
            description = optionalText(description)
          )
        )

  private def optionalText(raw: Option[String]): Option[NonEmptyString] =
    raw.flatMap(value => NonEmptyString.parse(value.strip).toOption)
