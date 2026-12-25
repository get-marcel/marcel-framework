---
name: "temporal-rules"
description: "Use when a timer is DERIVED FROM A ROW's state — a deadline reminder ('24h before dueAt'), an SLA warn/breach/escalate chain, a 'nag while still open' follow-up, a lock/expire at a stored instant — or when you catch yourself writing a due handler that re-reads the row to check status, or re-arming timers on reschedule: that is this mechanism hand-rolled. Declares the timer as a pure function of the entity; the framework keeps it reconciled with the rows (moves when the deadline moves, cancels when the row is deleted or the condition turns false) so you never schedule, reschedule, or cancel a reminder by hand. NOT for one-shot delays with no mutable anchor and no status condition (that stays emitAt/emitAfter — see the scheduling skill)."
---

# Temporal rules — declarative per-row deadlines / reminders / SLAs

The training prior for "remind me 24h before the deadline" is imperative:
the create handler schedules the reminder, and every handler that moves the
deadline must remember to cancel the old timer and schedule a new one. That
prior produces four bugs the moment the app grows: a stale timer nobody
rescheduled, duplicate timers from a defensive re-schedule, a timer that
fires for a row already deleted, and an SLA chain that multiplies all three
by its number of steps.

A **temporal rule** removes the imperative step entirely. You declare the
timer as a pure function of a row; the framework reconciles the desired
timers against the actual ones after **every** commit and at boot. Move the
deadline, close the ticket, delete the row — the timers follow, with no
scheduling code in any handler.

## When to reach for this (vs `emitAt`/`emitAfter`)

Decision rule: **a timer with a mutable anchor or a status condition is a
temporal rule.** Instant derived from a field an edit or reschedule can
move → temporal rule. Obligation valid only while the row is in a status →
temporal rule (`.onlyWhile`), even when the instant itself never moves.
Only a one-shot delay with no mutable anchor and no status condition (a
webhook retry, a fixed "in 10 minutes" delay that no edit can move) stays
plain `emitAt`/`emitAfter` (the `scheduling` skill).

| Situation | Use |
|---|---|
| "24h before `dueAt`", reminder that must move when `dueAt` moves | **temporal rule** |
| SLA warn/breach/escalate around a `slaDeadline`, disarmed when the ticket closes | **temporal rule** (`.escalate`) |
| "keep the reminder armed only while status is Open" | **temporal rule** (`.onlyWhile`) |
| A due handler that re-reads the row and skips unless `status == X` | **temporal rule** — that check is `.onlyWhile`, written in the wrong place |
| An action allowed only inside a time window, the row's state unchanged | `validate` reading its `clock` (`APP-CODER-AGENTS.md`, command `validate`) |
| One-shot delay unrelated to any editable field ("email 10 min after signup") | `emitAfter` (scheduling skill) |
| Recurring sweep with no per-row instant (nightly digest, reaper) | `AppCron` (scheduling skill) |

## Declaration

Before implementation, AppContract v13 must declare the mechanism structurally: the commands that
establish or move the deadline use `schedule: "temporal-rule"`, and the top-level `temporalRules`
entry names the entity, literal key, anchor, base offset, optional enum-state conditions,
and either an `emit` action or typed escalation steps. The anchor is a datetime field
(`{"field": "dueAt"}`, read as `_.dueAt`) or one endpoint of a datetime-interval field
(`{"field": "period", "endpoint": "start"}`, read as `_.period.start`, or
`_.period.map(_.start)` when the interval is optional). Conditions and emitted event references are
JSON-owned context projected into English managed comments; `marcel app verify` checks only registration and
the stable entity/key/anchor/offset/step structure.

Rules live in shared code and are registered from `AppMain`:

<!-- compile-check -->
```scala
// shared/TemporalRules.scala
import scala.concurrent.duration.*

val AppTemporalRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  // 24h before dueAt, only while the task is still Open.
  TemporalRule
    .at[Task](_.dueAt, key = "due-reminder")   // dueAt: Instant | Option[Instant]
    .minus(24.hours)                           // .plus(...) for "after"; omit for "at the instant"
    .onlyWhile(_.status == TaskStatus.Open)
    .withSystemWriteScope(                     // REQUIRED to write anything — see below
      AsyncWriteScope(appEvents = Set(summon[AppEventMeta[TaskDueSoon]].eventType))
    )
    .ifAlreadyPast(AlreadyPast.FireNow)          // REQUIRED — see below
    .emit(task => List(TaskDueSoon(task.id).produced)),

  // SLA chain: three timers sharing one condition. Keys become "sla/warn", "sla/breach", "sla/manager".
  TemporalRule
    .at[Ticket](_.slaDeadline, key = "sla")
    .onlyWhile(t => t.status != TicketStatus.Closed)
    .withSystemWriteScope(
      AsyncWriteScope(appEvents =
        Set(
          summon[AppEventMeta[SlaWarning]].eventType,
          summon[AppEventMeta[SlaBreached]].eventType,
          summon[AppEventMeta[SlaEscalated]].eventType
        )
      )
    )
    .ifAlreadyPast(AlreadyPast.FireNow)
    .escalate(
      "warn" -> Step.before(30.minutes)(t => List(SlaWarning(t.id).produced)),
      "breach" -> Step.atDeadline(t => List(SlaBreached(t.id).produced)),
      "manager" -> Step.after(2.hours)(t => List(SlaEscalated(t.id).produced))
    )
)
```

<!-- compile-check-skip: an AppMain member; it compiles only inside the app's MarcelApp object -->
```scala
// jvm/AppMain.scala
override def temporalRules: TemporalRuleSet[Schema] = AppTemporalRules
```

The builder is **typestate**: `.at` starts a rule, `.minus`/`.plus`/
`.onlyWhile`/`.withSystemWriteScope` refine it, `.ifAlreadyPast` answers the one
question the runtime cannot answer for you, and only then do `.emit`/`.escalate`
finish it. A rule left dangling at `.onlyWhile(...)` does not compile at the
`TemporalRules.of(...)` call — you cannot register a half-built rule.

### `.ifAlreadyPast` — what happens when the moment has already passed

A row can be created after the instant its timer wants. Someone books an
appointment for tonight and the "24 hours before" reminder is already in the
past; a ticket arrives with an SLA that expired before it was filed.

- `AlreadyPast.FireNow` arms the timer anyway and the worker fires it
  immediately. A late reminder beats no reminder.
- `AlreadyPast.Skip` arms nothing. This is what "if there is less than a day
  left when they book, do not send it" means.

The comparison is against the row's own creation instant (`_createdAt`), never
against the clock, so a desired timer stays a pure function of the row — which
also means `Skip` only skips rows that were *created* too late. Move an anchor
into the past on an EXISTING row and the timer still fires immediately: the row
was created before the instant it now wants. If the domain needs that case
disarmed too, gate it with `.onlyWhile`.

There is no default, and the contract declares the same choice in
`temporalRules[].whenAlreadyPast`. `marcel app verify` compares the two: a contract that
says `skip` while the code says `FireNow` is a hard mismatch, not a comment
somebody has to notice.

`.at` takes an `Instant` or `Option[Instant]` field, never a raw `Long` — an
`Option` field that is `None` simply means "no timer for this row now".

## `.withSystemWriteScope` is not optional

A timer has no user behind it, so it fires as system-originated work with the
budget the rule declares — and the builder's default budget is **empty**. A rule
that never calls `.withSystemWriteScope` compiles, schedules, fires, and then has
every single draft it emits refused with `ASYNC_WRITE_SCOPE_DENIED`. The reminder
simply never goes out, and nothing in the app is written to say so.

Two rules for sizing it:

- **Declare the whole chain, not just your own drafts.** The runtime narrows
  every downstream step to the INTERSECTION of the timer's budget with each
  handler's own. If the timer raises `TaskDueSoon` and that event's handler
  writes a `Notification` row and requests a `SendEmail` effect, the timer's
  budget must name the app event, the entity **and** the effect — otherwise the
  handler's writes are dropped mid-chain, which is far harder to see than an
  outright refusal.
- **Declare the smallest one that covers it.** The four namespaces
  (`entities`, `appEvents`, `effects`, `jobs`) are independent on purpose:
  permission to write an entity is not permission to enqueue a job.

A test that asserts `TemporalRules.desired(...)` proves the timer is *armed*, not
that it can *write*. Cover the fire path with a test that actually lets a timer
run.

## What the framework guarantees

- **Move the deadline → the timer moves.** Any commit that changes `dueAt`
  cancels the old timer and schedules a new one, in the same commit. No
  handler code.
- **Delete the row (directly or by cascade) → the timer is cancelled** in
  that commit.
- **`onlyWhile` turns false → the timer is disarmed.** Closing a ticket
  after "warn" fired silently cancels "breach" and "manager".
- **Exactly one active timer per `(row, rule, instant)`.** Duplicates are
  impossible — the identity is `(groupKey, runAt)`; a re-schedule of the same
  instant is a no-op.
- **Fire-time re-validation (belt and braces).** When a timer fires the
  framework re-reads the row: gone, condition now false, or the recomputed
  instant no longer matches → it succeeds as a no-op. Correctness never
  depends on the reconcile being perfect.
- **Replay-safe.** A fired timer is `Succeeded` in the log; replay never
  re-fires it and reconcile never reschedules it.

## The drafts fire from the FRESH row

The `.emit`/`Step` body receives the row **as it exists when the timer
fires**, not a frozen snapshot from scheduling time. So a reminder always
describes current state. For an internal domain consequence, emit an
**`AppEvent`** (`AppEvent.produced`). For a call unsafe to re-fire (email,
webhook delivery, a charge), emit a typed **`EffectRequested`**; its
`EffectHandler` performs the call through its effect port (`tracked-effect`).
A provider read or a write that may repeat (`ReadEffect`,
`IdempotentWriteEffect`) runs in the handler of an emitted `AppEvent`
(`app-events`). Do not emit framework-internal drafts from
a rule body.

## Never do this

<!-- compile-check-skip: the WRONG example is not meant to compile -->
```scala
// WRONG — imperative scheduling that the agent forgets to keep in sync.
class CreateTaskHandler ...:
  def handle(...) =
    Right(List(
      Task.create(...).draft,
      EventDraft.emitAt(TaskDueSoon(id).produced, dueAt.minusSeconds(86400))
    ))

// WRONG — the other half of the same hand-rolled rule: the due handler
// re-implements the condition. This .filter IS .onlyWhile, in the wrong place.
db.tasks.find(event.taskId).filter(_.status == TaskStatus.Open).map(...)
```

The `emitAt` timer is stale the moment `dueAt` is edited. If the reminder
instant derives from `dueAt`, or the obligation holds only while the task is
Open, both belong in the rule. The handler just writes
the fields; the rule owns the timer and the condition. (Before/after on
real generated code: the `scheduling` skill's hand-rolled-rule
anti-pattern.)
