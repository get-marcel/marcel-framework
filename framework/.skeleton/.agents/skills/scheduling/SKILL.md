---
name: "scheduling"
description: "Use when an app needs 'something happens at instant X' — a reminder, a deadline, an expiry, a game/booking that locks at a known time, a subscription renewal, a nag-until-resolved follow-up, or any recurring sweep/maintenance task. Covers the decision rule between TemporalRule, EventDraft.emitAt/emitAfter, JobRequested.runAt/runAfter, and Cron/AppCron; the hand-rolled-temporal-rule anti-pattern (a due handler that re-reads the row to check status); and why a tight polling cron is the wrong tool here."
---

# Scheduling — rule vs emit vs run vs cron

Two training priors dominate "something happens at instant X", and both
are wrong for Marcel apps: polling (a cron that wakes up and asks "is it
time yet?") and imperative timer plumbing (`emitAt` in the create handler
plus a due handler that re-checks status). Read this skill before writing
either.

## The decision rule

Ask ONE question first: **does the timer have a mutable anchor or a status
condition?** If the instant is stored on or derived from a row field that
an edit or reschedule can move (`startAt`, `dueAt`, `expiresAt`, a
deadline), OR the obligation holds only while the row is in a status
("expire while still Pending", "remind while still Confirmed") — declare a
**temporal rule** (`temporal-rules` skill). Only when the answer is no do
the verbs below compete.

| Situation | Use |
|---|---|
| Instant derives from a row field that can move (reschedule, edit), OR the obligation is valid only while the row is in a status | **Temporal rule** — `TemporalRule.at[E](_.field).minus(...)` + `.onlyWhile(...)` + `.withSystemWriteScope(...)` (`temporal-rules` skill) |
| One-shot instant with no mutable anchor and no status condition — a fixed delay from the triggering fact ("email 10 min after signup", a retry backoff) | `EventDraft.emitAt(draft, instant)` / `EventDraft.emitAfter(draft, duration)` |
| Same one-shot shape, but a JOB HANDLER must execute IO at fire time | `JobRequested.runAt(job, instant)` / `JobRequested.runAfter(job, duration)` — rare |
| No target instant — a recurring sweep or maintenance task (nightly digest, stale-row reaper, health probe) | `Cron` / `AppCron` (see below) |

In one line: **a timer with a mutable anchor or a status condition is a
temporal rule; `emitAt` is only for an instant nothing can move and no
status can void; a cron is only for work with no target instant at all.**
"24h before `startAt`" is not an `emitAt` computed at booking time — it is
`.at[Booking](_.startAt).minus(24.hours)`, re-anchored by the framework
whenever `startAt` moves.

Mechanics of the verbs: `emit*` freezes an `EventDraft` NOW and appends it
to the log at the target instant; `run*` durably schedules a job handler
to execute then. Suffix `*At` takes an absolute `Instant`; `*After` takes a
relative `FiniteDuration`. Temporal rules, `emit*` and `run*` are all
durable — an overdue item fires on the next boot/tick, so downtime
spanning the instant still catches up; you don't need your own catch-up
sweep. A scheduled emission records a domain fact (an AppEvent). A write
that must not repeat stays in the effect-handler chain (`tracked-effect`,
`email-sender`); a read or a write that may repeat runs in the event handler
(`app-events`).

An `emitAt` consumer's only guard is "row deleted → no-op". The moment it
checks more than existence, you are in the anti-pattern below.

## Anti-pattern: the hand-rolled temporal rule

If your due handler re-reads the row to check `status`, or you
re-arm/cancel timers by hand on reschedule — you have hand-rolled a
`TemporalRule`; declare it instead.

The shape to recognize (real generated code, trimmed — its own comment
says "the handler re-reads the row, so a reservation the customer
confirmed in the meantime is simply left alone"; that sentence describes
`.onlyWhile`, implemented by hand across two files):

<!-- compile-check-skip: the WRONG example is not meant to compile -->
```scala
// WRONG — the booking handler winds the clock by hand…
EventDraft.emitAt(ReservationWindowElapsed(appointment.id).produced, deadline)

// …and the due handler re-implements the condition by hand:
db.appointments
  .find(event.appointmentId)
  .filter(_.status == AppointmentStatus.Pending) // hand-rolled onlyWhile
  .map(appointment => AppointmentService.expireReservation(appointment).events)
  .getOrElse(Nil)
```

The same behavior, declared once — the framework moves the timer when the
field moves, disarms it when the status leaves `Pending`, dedupes it, and
re-validates the row at fire time:

<!-- compile-check -->
```scala
val ReservationRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule
    .at[Appointment](_.confirmationDeadlineAt, key = "reservation-expiry")
    .onlyWhile(_.status == AppointmentStatus.Pending)
    .withSystemWriteScope(
      // The whole downstream chain: the event AND the entity its handler writes.
      AsyncWriteScope(
        entities = Set(EntityName("appointment")),
        appEvents = Set(summon[AppEventMeta[AppointmentExpired]].eventType)
      )
    )
    .ifAlreadyPast(AlreadyPast.FireNow)
    .emit(appointment => List(AppointmentExpired(appointment.id).produced))
)
```

The domain consequence stays where it was: the `AppointmentExpired`
handler applies the expiry — now with no status re-check, because a fired
rule has already proven the row was still `Pending`. A reminder
hand-rolled the same way (`emitAt(startAt.minus(24.hours))` + a send-time
status check + re-arming on every reschedule) collapses identically:
`.at[Appointment](_.startAt).minus(24.hours).onlyWhile(_.status == AppointmentStatus.Confirmed)`.

If a moving instant arrives from outside and isn't stored yet, store it on
the row — then it anchors a temporal rule like any other field.

## Recurrence: `AppCron` vs handler-driven `Cron`

Two different sources of recurring work — pick by where the schedule is
decided:

- **`AppCron`** (`marcel.jobs.AppCron`, wired via `override val crons` in
  `AppMain.scala`): the schedule is static app configuration, not derived
  from user data. Reconciled at boot from the list — nothing enqueues it
  at runtime.

  <!-- compile-check -->
  ```scala
  // jvm/AppCrons.scala
  import marcel.jobs.AppCron
  import scala.concurrent.duration.*

  // Each scope names its cron's event and every row its handler writes.
  private val dailyReportScope = AsyncWriteScope(
    entities = Set(MarcelEntity.of[Report].name),
    appEvents = Set(summon[AppEventMeta[GenerateDailyReportRequested]].eventType)
  )
  private val reapStaleReportsScope = AsyncWriteScope(
    entities = Set(MarcelEntity.of[Report].name),
    appEvents = Set(summon[AppEventMeta[ReapStaleReportsRequested]].eventType)
  )

  val AppCrons: List[AppCron] = List(
    AppCron.dailyAt(3, 0, key = "daily-report", systemWriteScope = dailyReportScope)(
      GenerateDailyReportRequested().produced
    ),
    AppCron.every(1.hour, key = "reap-stale-reports", systemWriteScope = reapStaleReportsScope)(
      ReapStaleReportsRequested().produced
    )
  )
  ```

  A cron fires as system-originated work, so `systemWriteScope` is
  required: its default `AsyncWriteScope.none` lets the cron fire and then
  refuses its event with `ASYNC_WRITE_SCOPE_DENIED`. Size it as the
  `app-events` skill's "Async authority" section says.
  `dailyAt`/`weeklyOn` are interpreted in `AppTime.zone` (São Paulo,
  -03:00), not UTC — "daily at 9" fires at 09:00 local.

- **Handler-driven `Cron`** (`marcel.core.Cron.every` / `Cron.startingAfter`,
  called from inside a handler): the recurrence is born from user data or
  actions at runtime — per-subscription billing day, a user-configured
  report schedule. One draft per dynamic recurrence, scheduled the moment
  the recurring thing is created. ("Keep nagging until this row is
  resolved" is NOT this — that obligation is status-conditional, so it is
  a temporal rule.)

  <!-- compile-check -->
  ```scala
  import scala.concurrent.duration.*

  def hourlyReportDraft(reportId: RefTo[Report]): EventDraft =
    Cron.every(1.hour, groupKey = s"report-${reportId.value}")(
      GenerateReportRequested(reportId).produced
    )
  ```

A cron that was overdue fires once and then returns to its declared
schedule: a 09:00 cron that could only start at 11:00 runs next at 09:00.
To move an `AppCron`, change its time or interval and keep its `key`.
Never use an `AppCron` key as the `groupKey` of a handler-driven `Cron`:
the framework would treat both as the same recurrence.

Both enforce a hard floor: **interval must be `>= 1.minute`**. That's a
`require` in the framework, not a design target — it exists to catch the
worst case (a cron simulating a one-shot poll). Anything faster than
~15 minutes should still be able to justify itself as genuine recurring
maintenance, not a stand-in for `emitAt`/`runAt`. `AppCron.dailyAt` /
`AppCron.weeklyOn` need no floor — they're inherently low frequency.

## Typed `JobRequested` (rare)

For the rare typed `JobRequested`, the wire type must choose its data semantics explicitly:

- `JobRequested.captured[J]` + `CapturedJobHandler`: the request is immutable attempt input.
- `JobRequested.materialized[J, Prepared]` + `MaterializedJobHandler`: read once in `prepare`,
  append `Prepared`, and reuse it on every retry.
- `JobRequested.latest[J]` + `LatestJobHandler`: re-read on every attempt, only for convergent
  writes. Its `execute` receives `ConvergentWriteEffect`; every convergent mutation method must expose
  `sourceVersion: Long` so an older retry cannot overwrite a newer remote version.

All provider-facing `execute` methods lack `Db`. Use `Preparation.Skip` for a stale/deleted target;
it finishes without entering the provider boundary.

Captured/materialized jobs and domain-event handlers are re-fired after a crash and receive
`IdempotentWriteEffect`: they read and make idempotent writes. A latest job's `execute` receives
`ConvergentWriteEffect`: it reads and makes convergent writes. A charge/send must be returned as
`EffectRequested`; only its tracked effect handler receives `NonIdempotentWriteEffect` and the
delivery-mode recovery contract.

## Anti-pattern: the 5-minute poll cron

<!-- compile-check-skip: the WRONG example is not meant to compile -->
```scala
// WRONG — don't do this for a known instant.
AppCron.every(5.minutes, key = "check-kickoffs")(CheckKickoffsRequested().produced)
// ...then in the handler: scan all Open games, lock the ones whose kickoff <= now.
```

This is wrong even though it "works", for three concrete reasons:

- **Wakes an idle app for nothing.** On a platform that scales idle apps to
  zero, every tick starts the app process again, even when nothing is due.
- **Latency.** A kickoff at `12:00:03` doesn't lock until the next sweep
  — up to a full interval late.
- **Log noise.** Every tick appends a sweep event, drowning the log in
  no-op occurrences that carry no domain meaning.

The fix is the decision table: here `kickoff` is a row field and the lock
applies only while the game is Open, so it's a temporal rule; a true
one-shot gets its `emitAt`/`runAt` the moment the instant is set. Reach
for `Cron`/`AppCron` only when there genuinely is no target instant — a
nightly digest, a stale-row reaper, a health probe.

## Reference

- `TemporalRule.at[E](_.field, key).minus(d)`/`.plus(d)`/`.onlyWhile(p)`/
  `.withSystemWriteScope(s)`/`.ifAlreadyPast(AlreadyPast.Skip | AlreadyPast.FireNow)`/
  `.emit(f)`/`.escalate(steps*)` — full builder, guarantees, SLA chains,
  contract declaration: the `temporal-rules` skill.
- `EventDraft.emitAt(draft|drafts, runAt: Instant): EventDraft`
- `EventDraft.emitAfter(draft|drafts, delay: FiniteDuration): EventDraft`
- `JobRequested.runNow[J](job)`, `.runAt[J](job, runAt: Instant)`,
  `.runAfter[J](job, delay: FiniteDuration)`. Typed `JobRequested`
  is an advanced/rare choice: most scheduled work fits an AppEvent
  scheduled with `emitAt`, whose registered `DomainEventHandler` runs
  the moment the event fires.
- `Cron.every(interval, remainingRuns, groupKey, priority)(drafts*)`,
  `Cron.startingAfter(firstDelay, every, remainingRuns, groupKey, priority)(drafts*)`
  — handler-driven recurrence, floor `interval >= 1.minute`.
- `AppCron.every(interval, key, priority, remainingRuns, systemWriteScope)(drafts*)`,
  `AppCron.dailyAt(hour, minute, key, priority, remainingRuns, systemWriteScope)(drafts*)`,
  `AppCron.weeklyOn(day, hour, minute, key, priority, remainingRuns, systemWriteScope)(drafts*)`
  — static app-level recurrence wired via `override val crons` in
  `AppMain.scala`.
