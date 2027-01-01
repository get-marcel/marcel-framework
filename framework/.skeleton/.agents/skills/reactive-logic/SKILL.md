---
name: "reactive-logic"
description: "Use when deciding where 'when X happens, do Y' runs: a command handler, an event or effect handler, or the page. Covers effect ports, which calls each handler may make (ReadEffect, IdempotentWriteEffect, NonIdempotentWriteEffect), re-evaluated commands, and uploaded files."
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

**Effect capabilities.** Every public `_!` method declares one capability as
a contextual parameter, chosen by two questions. Does it read or write? A
read is a call whose only purpose is its answer (a GET, a query sent by
POST, an LLM call); every other call writes, a write to a fresh key
included. May the call happen twice? A read may, whatever it costs: `(using
ReadEffect)`. A write that may (an upsert, setting a value): `(using
IdempotentWriteEffect)`. A write that must not repeat (money, messages,
creating provider records): `(using NonIdempotentWriteEffect)`, which runs
only from a tracked effect that guards the call. Commands,
server queries, webhooks and migrations hold only `ReadEffect`: **a command
reads, decides and emits**, and a write the app authors happens only as a
consequence of a committed fact. Event and job handlers hold
`IdempotentWriteEffect`; a tracked effect handler holds
`NonIdempotentWriteEffect`; holding a write also grants a read. A write a
command decides goes in an event whose handler makes it, or in an
`EffectRequested` its tracked effect handler fires; an app user's file is a
declared upload, `StoredFileRef.upload`. Mirror state into another system
from a `LatestJobHandler`, whose port method takes `(using
ConvergentWriteEffect)` (the `scheduling` skill). A tracked effect may cross at most one unsafe
registered-port call per attempt — a second is rejected before it runs,
and the attempt follows the first call's recorded answer under the normal
settlement rules; it parks in `NeedsManualReconciliation` with `MultipleUnsafeCalls`
when the second call made that answer unrecordable.
Registered unsafe methods return `Either[PortFailure[Err], A]`
(compile-enforced; `Err` is the port's closed set of known errors), and the
effect's metadata explicitly chooses
`EffectDeliveryMode.ProviderIdempotent` or `AtMostOnce`. A spec holds
`ReadEffect` so `validate` can read its `clock`; other pure code
(projections, helpers) holds no capability at all;
`TestOnlyEffectCapabilities.given` is allowed only under `test/`.

**Effect payloads capture display facts at request time.** Every fact an
outbound message renders to a human (names, prices, times, codes) rides
in the `EffectRequested` payload, snapshotted when the command commits
(`EffectRequested.captured`); the handler's eligibility check
(`currentGuard`, or `prepare` for materialized effects) re-reads ONLY
liveness/authorization state — is the status still eligible? — never
display facts. If the handler joins back to the aggregate to build the
message body, a later edit rewrites what the customer was told; if no
handler re-checks status, a cancel landing before the attempt still
sends. `EffectRequested.materialized` is only for provider input that is
legitimately current-at-send (a payout goes to the payee's bank account on
file) or derived at execution start. Read the `tracked-effect` skill for the
snapshot/guard split, the handler shapes, and the retry semantics.

The boundary is a compile/publish-time fence, not a JVM sandbox — so
ALWAYS do IO through the supplied `ports` value, invoked
synchronously on the handler thread (never move `ports.port.call_!(...)`
into a `Future`/executor: the attempt guard is thread-local; a port may
await a Future-returning SDK internally). Global Live singletons,
captured SDK clients, and direct HTTP/disk/network calls bypass the
trace and fence and lose every guarantee. Fence details, the `derives
Effect` macro rules, and what the publish-time TASTy check does and
doesn't catch: the `external-effect` skill.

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
command that calls slow ports and writes a contended entity. The key
orders command evaluations only, not the handlers that make the writes a
command emits: an external read-modify-write (check vendor stock, then
decrement it) is one tracked effect. The worker runs one job at a time
per group, the first reference the request carries, counting `Option` and
`List` reference fields in declaration order: declare the contended
resource before every other reference-bearing field. See the
`external-effect` skill.

**File storage.** A file an app user uploads arrives as a `FileContent`
command field, kind `file-content` in the contract. The handler returns `StoredFileRef.upload(content)`'s `draft`
and stores its `file`, a `StoredFileRef`, on an entity in the same batch. The
framework picks the key and writes the bytes before the batch commits, and
deletes the file once nothing names it. A handler reads a stored file with
`ports.fileStorage.read_!(file)`; the app never writes or deletes one. App and
static assets go through `web/assets/` instead (the `app-assets` skill).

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
