---
name: "time-and-intervals"
description: "Use when a field, form or rule deals with time: due dates, periods, bookings, stays, opening hours, durations, timezones, today. Covers which time type to pick, AppTime, interval and duration values, and checking a booking against recurring hours."
---

# time-and-intervals: one type for a point, one value for a span

- **Timezones: store `Instant`, but never do display/input date math in
  UTC.** "Today", a `<input type=datetime-local>` value, and any date
  label live in a real zone — UTC gives users the wrong calendar day
  (off-by-one after 21:00 BRT). Use `marcel.core.AppTime` (cross-compiled):
  `AppTime.today()`, `AppTime.toLocal` / `AppTime.formatLocal`. NEVER
  write `ZoneOffset.UTC`, `Clock.systemUTC()`, or a bare `LocalDate.now()`
  in view/handler code. A live query's `run` reads no clock: the page passes
  the date as an argument (`live-query` skill).
  Crons follow the same `AppTime.zone` automatically. For `<input
  type=date>` fields use `marcel.ui.DateInput`, so the model holds
  `DateInput.State` and preserves incomplete native editing. For `<input
  type=month>` use `marcel.ui.MonthInput`; for `<input type=week>` use
  `marcel.ui.WeekInput`. Keep each control's `State` in the model and parse its
  draft only at validation or submission. Apply native
  observations and explicit resets to the current owner; cached initialization
  cannot express reset intent. Follow `frontend-tyrian` for standalone and form usage.
- **Which time type: five types for a point, an interval for a span;
  when in doubt, `Instant`.** The arithmetic has to stay in the right
  domain too.
  - **`Instant`** — a point on the timeline. **ALL duration and interval
    arithmetic lives here** (never wraps at midnight). No `plusMinutes` —
    use `startAt.plus(Duration.ofMinutes(n))`. Derive an end in one place
    (`def period`) and reuse it; never recompute it a second way.
  - **`LocalDate`** — a calendar day with no time-of-day (a birthday,
    grouping rows by day via `AppTime.toLocal(i).toLocalDate`).
  - **`YearMonth`** — a calendar month with no day (a billing month, a
    reporting period).
  - **`marcel.values.YearWeek`** — an ISO week and its week-based year, with no day
    (a weekly reporting period).
  - **`LocalTime`** — a RECURRING wall-clock time of day (a daily
    reminder at 09:00), and nothing else. Entity and command fields take
    it directly (`remindAt: LocalTime`); recurring hours with an end are
    one `TimeOfDayInterval`. **NEVER add a duration to a `LocalTime` or
    build a concrete start/end out of one** — `LocalTime.plusMinutes` wraps past
    midnight (23:30 + 60 min → 00:30) and silently corrupts every
    business-hours / overlap check downstream.
- **A span of time is ONE interval value, never a start field and an end
  field.** `DateTimeInterval`, `DateInterval` and `MonthInterval` check
  their order when they are built, and `TimeOfDayInterval` refuses only
  equal hours, so a span its type refuses is a field error at the boundary:
  - `DateTimeInterval` — two instants, a span that can cross days (a
    rental from Friday 18:00 to Sunday 10:00).
  - `DateInterval` — whole days. The field's type says which end the
    person names. A holiday of whole days is `holiday:
    DateInterval.Inclusive`, built with `DateInterval.Inclusive.of(first,
    last)`: it includes the last day; show `interval.last`. A multi-day
    stay (a hotel, a pousada) is `stay: DateInterval.Exclusive`, built with
    `DateInterval.Exclusive.of(checkIn, checkOut)`: the check-out day stays
    free for the next check-in; show `interval.end` as the check-out.
  - `MonthInterval` — whole months, a season: `season:
    MonthInterval.Inclusive` from `MonthInterval.Inclusive.of(first,
    last)` includes the last month; show `interval.last`.
  - `TimeOfDayInterval` — recurring hours. An end earlier than the start
    ends the next day (22:00–02:00, or 18:00–00:00 until midnight); equal
    start and end are refused.

  `FormUi.dateInterval` and `FormUi.monthInterval` read that end from the
  field's type: an `Inclusive` field asks for the last day or month, an
  `Exclusive` one for the day or month it ends. A field typed as the bare
  `DateInterval` or `MonthInterval` does not compile.

  All four are half-open `[start, end)` and share three operations, each
  taking its own type: `contains(point)`, `overlaps(other)` (touching
  spans do not overlap) and `encloses(other)` (an interval encloses
  itself; `TimeOfDayInterval` counts overnight hours). Use them instead
  of comparing endpoints. Entity fields, operation args and query results
  hold them directly. A constructor from two ends returns an `Either`:
  `DateTimeInterval.exclusive` and each `Exclusive.of` refuse an end not
  after the start with `INTERVAL_END_NOT_AFTER_START`,
  `TimeOfDayInterval.exclusive` refuses only equal hours with
  `TIME_OF_DAY_INTERVAL_EMPTY`, and each `Inclusive.of` refuses a last day
  or month before the first with `DATE_INTERVAL_LAST_BEFORE_FIRST` or
  `MONTH_INTERVAL_LAST_BEFORE_FIRST`. `DateTimeInterval.starting`,
  `TimeOfDayInterval.on` and `DateInterval.toInterval` cannot fail and
  return the interval itself. A malformed value fails with
  `INVALID_INTERVAL`.
  - **An interval is atomic.** Both ends exist or the value does not:
    never an `Option` end. A span still in progress is a start plus a
    lifecycle mark set later (`checkedOutAt`, `cancelledAt`), each its
    own field.
  - **A same-day booking whose hours the person picks** (a meeting room
    for an afternoon) stores `date: LocalDate` plus
    `hours: TimeOfDayInterval`; `hours.on(date)` is its `DateTimeInterval`
    in `AppTime.zone`, and `noOverlap` checks it with
    `.range(b => b.hours.on(b.date))`. Hours may run into the next day, so
    a booking that must end the same day refuses them with a field rule
    that still accepts an end at midnight:
    `.field(_.hours).satisfies(code)(hours =>
    !hours.crossesMidnight || hours.end == LocalTime.MIDNIGHT)`.
    A temporal rule or `min-time-before` anchors only on a `datetime`
    field or a `datetime-interval` endpoint, so a booking that needs a
    reminder or a cancellation window stores `period: DateTimeInterval`
    instead.
  - **Store an interval only when the person enters the end.** A
    fixed-length service (a haircut) has `duration: PositiveDuration`
    (`PositiveDuration.ofMinutes(45)`); the booking stores `startAt` plus
    `serviceDuration: PositiveDuration` captured from it and derives
    `def period = DateTimeInterval.starting(startAt, serviceDuration)`,
    which cannot fail. A contract `duration` with a positive minimum is a
    `PositiveDuration`; any other is a `NonNegativeDuration`.
  - **A duration has no unit.** Both types hold whole milliseconds. The
    contract's `unit` only counts its bounds; the page picks the unit a
    person types in (`FormUi.duration(form, _.length, DurationUnit.Hours,
    ...)`, which takes `1,5`) and `fmt.duration(length.value)` shows it
    (`1 h 30 min`). Never store a duration as a `Long` count of minutes.
  - **An existing start/end pair stays** until the user agrees to fold it.
    Folding can lose a past edit that moved only one end, so ask before
    writing it. Once the fold is approved, follow the `data-migration`
    skill, which repairs rows whose end is not after their start. While
    approval is outstanding, keep the pair and state the open decision in
    your final reply.
  - **Checking a booking against recurring hours** lifts the hours UP to
    instants and compares instants; NEVER pull the booking DOWN into
    `LocalTime`. A booking after midnight falls in the overnight hours
    that began the day before, so check both occurrences:

    <!-- compile-check -->
    ```scala
    def fitsOpeningHours(hours: TimeOfDayInterval, period: DateTimeInterval): Boolean =
      val day = AppTime.toLocal(period.start).toLocalDate
      hours.on(day).encloses(period) || hours.on(day.minusDays(1)).encloses(period)
    ```
