---
name: "app-events"
description: "Use when a command, cron, delayed emission, or another event should trigger follow-up work — 'when X happens, do Y', report generation, import pipelines, retryable internal workflows, or any decoupled reaction that runs after the current transaction commits. Covers producing/consuming AppEvents (DomainEventHandler, .produced, eventHandlers registration), the every-event-needs-a-subscriber rule, choosing between AppEvent / EffectRequested / JobRequested, async authority (AsyncWriteScope / systemWriteScope), and the idempotency-key catalog for at-least-once handlers."
---

# app-events — Event is the default workflow primitive

Producing and consuming app domain events is a core framework primitive.
Use it for decoupled in-app workflows:

- `Command -> AppEvent`: command success records "request accepted" or
  "domain fact happened"; work runs after commit in an event handler.
- `Cron -> AppEvent`: app-level cron config emits an event; the cron
  itself only guarantees one trigger per schedule occurrence.
- `EventDraft.emitAt`/`emitAfter -> AppEvent`: schedule an event for the
  future (a state change that happens by itself at the instant, no code
  runs).
- `AppEvent -> DomainEventHandler -> EventDraft(s)`: handler can make
  reads and idempotent writes through its ports, create entities, update
  entities, emit more AppEvents, request Effects, or schedule more scheduled
  emissions.

Use AppEvent when the work is domain-level and can happen after the
current transaction commits: report generation, import requested,
invoice paid, account activated, search reindex requested, retryable
internal workflows.

Don't use AppEvent for synchronous decisions the user is waiting on in
the same command. If the command needs an answer now, read it through a
`CommandPorts` port; when the answer comes from a write, request a tracked
effect marked `.awaited(timeout)` (`tracked-effect`). Don't use AppEvent just to hide validation
or permission failures — reject the command before emitting anything.

## Shape

<!-- compile-check -->
```scala
// shared/Events.scala
case class GenerateReportRequested(reportId: RefTo[Report])
    extends AppEvent derives MarcelCodec
given AppEventMeta[GenerateReportRequested] =
  AppEvent.derived[GenerateReportRequested]

// jvm/Handlers.scala — the key identifies this subscription; keep it stable.
import marcel.events.EventCtx

class GenerateReportHandler
    extends DomainEventHandler[GenerateReportRequested]("generate-report"):
  // Limits writes in work a cron or temporal rule started ("Async authority").
  override def systemWriteScope = AsyncWriteScope.ofEntities(MarcelEntity.of[Report].name)

  def handle(event: GenerateReportRequested, ctx: EventCtx, ports: Ports)(using
      db: Db,
      cap: IdempotentWriteEffect
  ) =
    db.reports.find(event.reportId) match
      case None => Right(Nil)
      case Some(report) =>
        Right(List(report.update(_.copy(generatedAt = Some(ports.clock.now_!()))).draft))
```

A command handler emits it with `GenerateReportRequested(report.id).produced`
in its draft list, and `AppMain` registers the handler with
`override val eventHandlers = List(new GenerateReportHandler)`.

AppEvent case classes are past-tense/requested facts or intents
(`UserRegistered`, `GenerateReportRequested`, `InvoicePaid`).

**Every emitted event needs a subscriber.** Emitting an `AppEvent`
whose type has no handler registered in `eventHandlers` is rejected at
append with `APP_EVENT_UNHANDLED` — an unconsumed event would be
persisted and dispatched to nobody, so the work it requested would
silently never happen. Register the handler in the same change as the
first `.produced`. This applies inside delayed/cron templates too
(checked at enqueue, not at fire time). Workflow transitions without
`OnTransition` reactions are fine — reactions are optional.

## The scheduling decision rule

Apply it before scheduling anything:

| Need                                                          | Use                              |
|-----------------------------------------------------------------|-----------------------------------|
| Instant **derived from a row field** that can move ("24h before dueAt"), or an obligation valid **only while** the row is in a status ("expire while still Pending") | **Temporal rule** (`temporal-rules` skill) — the framework moves/disarms the timer with the row |
| A **one-shot instant with no mutable anchor and no status condition** ("email 10 min after signup", a retry backoff) | `EventDraft.emitAt(draft, instant)` / `emitAfter(draft, duration)` — schedule it ONCE, at the moment the instant becomes known |
| Same one-shot shape, but a job handler must EXECUTE a read or an idempotent write at fire time | `JobRequested.runAt(job, instant)` / `runAfter(job, duration)` |
| A **recurring sweep or maintenance task** with no target instant (nightly report, stale-row reaper, health check) | `Cron`/`AppCron` (see below) |

A cron with an interval under ~1h that exists to repeatedly ask "is it
time yet?" for a target you already know is **wrong design** — it adds
up to one full interval of latency, floods the event log with no-op sweep
events, and, on a platform that scales idle apps to zero, wakes the app
dozens of times a day for nothing. Schedule the one-shot emission instead,
at the moment the target instant is set — and when that instant derives from a row field that can
move, or the obligation holds only while a status does, declare a
temporal rule (`temporal-rules` skill), not an `emitAt`. See the
`scheduling` skill for the full decision table and the `AppCron` vs
handler-driven `Cron` split.

`Cron.every`/`Cron.startingAfter` and `AppCron.every` enforce a hard
floor: interval must be `>= 1.minute` (`require`s in the framework) —
that floor is the last line of defense, not a design target; genuine
polling loops should still justify why they're not event-driven.

**`AppCron`** (`marcel.jobs.AppCron`, wired via `override val crons` in
`AppMain.scala`) is for schedules that are static app configuration, not
born from user data: `AppCron.every(interval, key)(drafts*)`,
`AppCron.dailyAt(hour, minute, key)(drafts*)`,
`AppCron.weeklyOn(day, hour, minute, key)(drafts*)`. The runtime
reconciles crons at boot from this list — no handler enqueues them.
Recurrence that's born from user data/actions at runtime (per-subscription
billing day, a user-configured report schedule, "nag until resolved")
instead goes through `Cron.every`/`Cron.startingAfter` inside a handler,
one draft per dynamic recurrence.

## AppEvent vs EffectRequested vs JobRequested

**EffectRequested is a special case, not the default.** Use it when the
work makes a `NonIdempotentWriteEffect` call — email, webhook delivery, charges,
non-idempotent API writes. Work whose provider calls are reads and
idempotent writes (`ReadEffect` and `IdempotentWriteEffect`: status checks,
upserts, setting a value) runs in an AppEvent handler, mapping each call's
`Left` as `external-effect` shows. This is where a write a command decided
happens: the command emits the event, and its handler writes after the
command's batch commits.
Effects run on the same durable job substrate but expose a `TrackedEffect`
read model.
Every effect wire type chooses when provider input becomes
authoritative: `EffectRequested.captured[E](deliveryMode)` (the event
already carries the complete immutable provider input) or
`EffectRequested.materialized[E, Prepared](deliveryMode)` (`prepare`
reads `Db` once; every retry reuses the persisted payload — never
latest-at-each-attempt: changing an already-requested mutation is a new
intent). The provider-facing `execute` never receives `Db`;
`onSucceeded` returns domain result events; failure compensation lives
in the REQUIRED `onTerminalFailure` hook (return `Nil` consciously —
and never emit domain events for a `NotSent` failure the worker retries). Full
lifecycle, delivery modes, `localCompletionFailure`, and
reconciliation: the `tracked-effect` skill.

**JobRequested is advanced.** Use typed `JobRequested` only when the
app explicitly owns a durable background job that is not naturally "an
event happened" and not a call unsafe to re-fire — most app code should
prefer AppEvent. A job wire type and handler MUST select one mode:
`captured` (immutable request payload), `materialized` (`prepare` reads
once, retries reuse), or `latest` (fresh input per attempt — only for
explicitly convergent work). The generic `EffectHandler`, `JobHandler`,
and old `AppJobHandler` are not app extension points; jobs are
at-least-once and must emit a tracked `EffectRequested` instead of
calling a charge/send port inline. Details: the `scheduling` skill.

## Async authority

Every durable job persists its causal principal. Actor-originated work stores only
`Option[RefTo[User]]`; each attempt reloads that user and rebuilds the app's current auth context.
Revoked permissions apply immediately, and deleted or inactive users fail before the handler runs.
Anonymous work stays anonymous. Never copy or serialize an `AuthContext` into a job payload.

System-originated work is capability-bounded. App `JobHandler`, `EventHandler`, and `EffectHandler`
implementations default to no system writes. Declare the smallest output/delegation surface needed
by overriding `systemWriteScope`, as `GenerateReportHandler` does above. `AsyncWriteScope` has four
independent namespaces: `entities` (`MarcelEntity.of[Report].name`), `appEvents`
(`summon[AppEventMeta[E]].eventType`), `effects` (`summon[EffectRequestedMeta[E]].effectType`) and
`jobs` (`summon[JobRequestedMeta[J]].jobType`).

The runtime intersects this declaration with the persisted upstream scope, so a downstream handler
cannot widen its caller's authority. Cascade/nullify writes are checked entity by entity. Migrations
and webhooks that originate async work declare their source budget with `asyncWriteScope`;
`AppCron` uses `systemWriteScope`, and temporal rules call `.withSystemWriteScope(...)`. Omit these
to fail closed. Origin budgets must include the whole downstream surface (for example, both the
cron's app event and the entity/effect its handler may emit); each handler then declares its own
equal-or-narrower output surface. `ctx.principal` is available for correlation and branching, but
authorization stays in the runtime.

## Idempotency

Raw jobs and event/transition handlers are at-least-once: a crash
mid-run or a `Retryable` failure re-runs the handler. An ordinary exception
is a bug: the work ends `Failed` with none of its drafts and no retry-policy
retry, so return `Left(JobError.Retryable(...))` for a transient failure. An
interruption, an unreadable framework log read, or a JVM error such as running
out of memory still retries. When a concurrent write changes state the handler
read, Marcel re-runs it against current state, whether it threw or returned. A
`Retryable` failure retries under the handler's `retryPolicy`; `RetryPolicy.default`
makes 8 attempts whose scheduled waits add up to about 31 to 61.5 minutes,
attempt time and wake-up delay on top, before the work ends `Failed`, and
`override def retryPolicy` sets another budget (`tracked-effect`, "Retry
policy overrides"). Tracked effects
instead declare their crash-window delivery mode explicitly. The framework
mints a retry-stable key for every re-fireable surface — don't invent your own:

- event/transition handlers: `ctx.idempotencyKey` on `EventCtx`
  (per event+handler, same value on every attempt);
- provider-idempotent effect handlers: `ctx.providerIdempotencyKey` on
  `EffectCtx` (`Some(stableKey)`); at-most-once handlers receive `None`;
- raw job handlers: `ctx.idempotencyKey` on `JobCtx`.

An operator's retry of a `Failed` job runs a new job with the same key as
the job it retries, so the destination deduplicates it.

A port's `_!` body reads the same key from its named write capability:
`(using write: IdempotentWriteEffect)`, then `write.idempotencyKey`.

Command handlers get no key, and make no write: an idempotent write they
decide belongs in an event handler, and a charge, message or provider record
in a tracked effect (see `external-effect`).

Send a provider-idempotent effect's key as the `Idempotency-Key` header (or
the API's equivalent) on its one registered unsafe provider call. Never reuse one tracked
effect for multiple mutations: the key and retry decision identify one provider
operation. If the destination cannot
guarantee deduplication, declare `AtMostOnce`: definite-not-sent failures may
retry, but an unknown answer, a throw from the unsafe call itself, and crash
recovery park without a blind provider call. `onNeedsManualReconciliation` returns
pure domain drafts atomically with that operational state. Operators resolve
with `confirmedSucceeded`, `confirmedFailed`, or an explicit `refire` plus a
non-empty explanation; resolution is append-only and records the authenticated
admin. See the `tracked-effect` skill.

Event and raw-job keys do not make an unsafe provider call safe by themselves.
Those handlers hold `IdempotentWriteEffect`: they read and make idempotent
writes, and unsafe outbound work must be a tracked effect whose explicit
delivery mode owns the crash window. A retried write can land after a newer
one; when the last value set must win, write it from a latest job
(`scheduling` skill).
