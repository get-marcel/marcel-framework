---
name: "reactive-logic"
description: "Use when deciding whether a reaction runs in a command handler, in an event or effect handler after the commit, or on the page, and what a command handler may do. Covers calling ports from a handler, holding the response for an effect's result, and what makes a command run again."
---

# reactive-logic: where a reaction runs

Reactive behavior ("when X happens, do Y") can live in two places:

**Inside a command handler (backend — via effect ports).** When the
reaction is deterministic, doesn't need human input, and should work
for any client (web, mobile, direct API):
- "look up a provider catalog when the user searches" — the handler
  calls a read-only `_!` method through its typed port. An LLM completion
  belongs inline only when duplicate calls/cost are acceptable, because a
  handler conflict repeats the call and its cost; otherwise emit an
  `EffectRequested` (and use
  `.awaited(timeout)` if the response waits).
- "send email when order is created" — `CreateOrderHandler` emits an
  `EffectRequested`; an explicit captured/materialized effect handler sends it post-commit (see the
  `tracked-effect` skill).

`handle` returns `Either[OperationError, List[EventDraft]]` synchronously.
External interactions go through **effect ports** declared in
`CommandPorts` / `Ports` (see the `external-effect` skill — trait + `derives Effect`
Live + `_!`-suffixed IO methods + fake-by-extension). Handlers never
call SDKs / HTTP / disk / clock directly; they reach them via the
`ports: CommandPorts` parameter (`ports: Ports` in an async handler) so tests can substitute
fakes — via `appOptions.commandPorts.map(_.copy(...))` in a runtime test (`appOptions` from
`AppStartup.optionsIO(AppMain)`), via `test/AppPorts.scala`'s
`fakes` in a scenario. Blocking inside an `_!` body is fine — the runtime
invokes handlers on threads that may block. For
`Future`-returning libs, `scala.concurrent.Await.result(f, timeout)`
inline inside the port. **Never propagate `Future` / `IO` / `Task`
upward** — the `Effect` macro rejects async return types. If the
handler body throws, the runtime turns it into a `HANDLER_THREW`
rejection and persists nothing. The HTTP response carries the code and a
fixed generic message only — the exception class, message and stack go to
the app log and the incident feed, so debug a throw from those
(`inspect-app-log` skill), never from the browser's network tab. Every public `_!` call is traced
automatically (per-call log line + a record with args/result JSON that the
running app serves to `marcel:admin` holders; it lives on local disk, so a
host that discards the disk loses it on restart). A `_!` body reads its
retry-stable idempotency key from its named write capability
(`using write: NonIdempotentWriteEffect`, then `write.idempotencyKey`); a
command handler holds only `ReadEffect`, which carries none.

**An `EffectHandler` never talks to the outside world except through a
port** — a narrow trait per destination, received as a dependency (a
field of the `ports` registry the handler is handed), never an SDK
client built in the handler body or a global Live singleton. Only
handlers that call out need one; an effect that just writes rows needs
nothing. The reason has teeth: a scenario run substitutes a fake for
every registered port at boot and **refuses to start** naming any port
that has none, so the real handler runs, its DB writes land, and nothing
reaches the network. A destination reached outside the registry escapes
that substitution and really goes out.

Which calls each handler may make, and why only through its `ports`: the
`external-effect` skill, "Effect capabilities". What an effect's payload
carries: the `tracked-effect` skill, "Captured vs materialized".

When the user needs a write's result in the same response (checkout →
"declined"), mark the emission with `.awaited(15.seconds)`:
the server holds the HTTP response until that effect reaches terminal
status (per-emission timeouts; unmarked emissions never hold) and merges
the effect handler's events into the response patch.

**Command handlers may run more than once per command.** Handlers
execute outside the global writer lock against a state snapshot; if a
concurrent commit touches what the handler read, the runtime
re-evaluates it against fresh state (bounded, transparent — clients
never see a conflict error). A lookup by id reads that one row, even
when it finds none; any other read of rows (`all`, `where`, `count`,
`latest`, rows by reference) reads every row of the entity; a history
read conflicts with any commit. Every `_!` call made through the supplied
`ports` value runs again in each evaluation, and a discarded
evaluation's calls still happened: that is why a command holds only
`ReadEffect` and makes no write. The command's clock and random draws stay the same
across re-evaluations. After three conflicting evaluations the command
runs once more holding the writer lock, port calls included, so every
app write waits out its port latency; declare `serializationKey` on a
command that calls slow ports and writes a contended entity
(`external-effect` skill, "serializationKey").

**In the Tyrian frontend (transition in Model/update).** When the
reaction needs human input or is UX-specific:
- "open modal asking for a summary when the last task is checked"
- "highlight in red projects without a task for more than 7 days"
- "scroll to the last message when a new one arrives"

Derive visual conditions from the `TypedDb` supplied to the page view. For a
reaction to the app user's successful command, use `commandConfirmed` to
update the page model and return its `PageEffect`. Page subscriptions emit
`PageMsg` for time-driven local behavior. The shell owns synchronized views;
app code does not intercept its protocol messages or replace its database.
