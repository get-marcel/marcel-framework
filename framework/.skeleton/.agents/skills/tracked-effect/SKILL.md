---
name: "tracked-effect"
description: "Use whenever work makes a `NonIdempotentWriteEffect` call, one that must not happen twice: a provider write that is unsafe to re-fire (email send, webhook delivery, charge, non-idempotent API write), whether or not the user waits for its result. Also use it for a read too costly to repeat on a command re-run (an LLM call). Models the call as a durable intent the framework persists, retries per its delivery mode, and projects into a queryable status row — so the UI can show ✓/✗ next to a user, and a deadletter view surfaces failures. Async reads and idempotent writes (`ReadEffect`, `IdempotentWriteEffect` calls) run in an event handler or job (`app-events`); a read a command makes inline is documented in `external-effect`."
---

# tracked-effect — async effects with retry + status tracking

Does the call read or write, and may it happen twice? With when its
result is needed, that decides where it runs:

|  | **result needed in this response** | **result not needed now** |
|---|---|---|
| **read** (a GET, a search, an LLM call) | sync port: `ports.<port>.<method>_!(...)(using ReadEffect)` — see `external-effect`. Too costly to repeat on a command re-run: **`ProviderIdempotent` tracked effect + `.awaited(timeout)`**, its `retryPolicy` capping the attempts | event handler or job — see `app-events` |
| **write that may repeat** (an upsert, setting a value) | **`ProviderIdempotent` tracked effect + `.awaited(timeout)`**: re-firing it is safe; on timeout the response says `pending` without its result (below) | event handler or job, `(using IdempotentWriteEffect)` — see `app-events` |
| **write that must not happen twice** (money, messages, creating provider records) | **tracked effect + `.awaited(timeout)`** (below) | tracked effect |

A command only reads: it can be evaluated and never commit, so every write
happens after its batch commits, as a consequence of what it emitted.
Mirroring state into another system is none of these rows: it runs from a
`LatestJobHandler` with `ConvergentWriteEffect` (`scheduling` skill). A
command holds only `ReadEffect`, which carries no idempotency key; only a
`ProviderIdempotent` tracked effect deduplicates by key.

A tracked effect exists for its one `NonIdempotentWriteEffect` call, for a
write whose result the response awaits, or for a read too costly to repeat:
the durable intent, delivery mode and reconciliation guard the call a re-run
could duplicate. Other work whose calls are reads and idempotent writes
(status checks, provider reads, search reindex, upserts) runs in an event
handler or job, where a read conflict simply re-runs everything.

The read row's first cell belongs to `external-effect`, and the event handler
cells to `app-events`. Everything else is THIS skill — and routing is enforced, not
advisory: `(using NonIdempotentWriteEffect)` methods don't compile inside command,
event, or raw job handlers, because each may re-run before its outcome is
durable and a re-run must never double-charge.
`NonIdempotentWriteEffect` means "this call must not happen twice"; the
tracked effect guards the call, and its delivery mode is chosen separately.
The tracked-effect path commits the decision-to-fire
to the log first, exactly once with the command. Every effect wire type
explicitly selects `ProviderIdempotent` (safe re-fire with one stable provider
key) or `AtMostOnce` (unknown outcomes park for operator reconciliation).

Classic cases (re-firing-unsafe row):

- Welcome email after register
- Webhook delivery to a customer's URL
- Subscription renewal charge (cron-triggered)
- Card charge at checkout (`.awaited`)

SMTP down shouldn't fail the registration; a refused connection to a
customer's endpoint should be retried later. And for the "user is waiting
for the charge result" case —
checkout answering "declined" — `.awaited(timeout)` keeps the request-response
UX without giving up any of the durability (see its section below).

The framework gives you:

- A typed `EffectRequested` event the handler emits like any other event.
- A `TrackedEffect` system entity projected from the event stream — status,
  attempt history with errors, idempotency key.
- A background worker that dispatches to a registered `CapturedAsyncHandler` or
  `MaterializedAsyncHandler`
  with retry + backoff policy.
- A typed query API (`db.trackedEffects[E].forEntity(...)`) so the UI can
  show progress / success / failure without payload introspection.

## Captured vs materialized: the payload rule

The choice is mandatory per wire type, independent from delivery mode, and
has one decision rule:

**Facts the effect renders to a human — names, prices, times, addresses,
codes — are snapshotted into the effect payload at request time
(`EffectRequested.captured`). The handler re-reads ONLY liveness/
authorization state — does the row still exist, is its status still
eligible? — via `currentGuard`, never display facts.** Both halves bite
on their own:

- Snapshot without the eligibility re-check: a cancel landing between
  the request and the attempt still sends. The payload is *supposed* to
  be stale, so the guard is the only place that sees the cancel — and
  every channel of the same aggregate needs the same guard (a guarded
  email handler next to an unguarded WhatsApp sibling sending the same
  notice is the classic miss).
- Eligibility check without the snapshot (payload carries only ids and
  the handler joins back to build the message): a later edit rewrites
  what the customer was told. See Anti-patterns.

| Provider input | Metadata | Handler |
|---|---|---|
| Snapshotted at request — the default for anything a human reads | `EffectRequested.captured[E](deliveryMode)` | `CapturedAsyncHandler[E, Err, Result]` |
| Legitimately current-at-send: a liveness/authorization coordinate (a payout goes to the payee's bank account on file when it sends) or a value derived at execution start | `EffectRequested.materialized[E, Prepared](deliveryMode)` | `MaterializedAsyncHandler[E, Err, Prepared, Result]` |

A materialized handler reads `Db` once in `prepare`; its
`Preparation.Ready` value is appended to the log before the provider
boundary opens and every retry reuses it byte-for-byte. `Preparation.Skip`
is terminal success without a provider call; `Preparation.Fail(error)` ends
the effect with the known error `error: Err` before the provider call. `prepare` obeys the same rule: liveness/authorization
state only — the display facts its message renders still arrive in the
request payload.

Never read `Db` inside `execute`: it is intentionally unavailable — the
provider input is exactly the captured payload or the persisted prepared
value. A captured handler's `currentGuard` can only proceed or skip; it
cannot replace the payload. Effects deliberately have no
latest-at-each-attempt mode: changing an already-requested external
mutation is a new intent.

## Shape: case class + handler + register

### 1. Declare the effect (shared/)

<!-- compile-check: CI type-checks this canonical effect metadata against the current framework (framework/scripts/check-skill-snippets.sh). Keep it compiling. -->
```scala
// shared/effects/OnboardingEmailRequested.scala
package app

import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.values.*
import marcel.effects.EmailError

// The payload IS the provider input, frozen when the command commits: every fact
// the email renders (address, sign-in URL) rides in it, and retries reuse it
// unchanged. TYPED INPUTS only — never a rendered HTML string: the payload is
// persisted to the log, so markup (and anything embedded in markup, like a token)
// would be persisted with it. The body is built from these fields at send time.
case class OnboardingEmailRequested(user: RefTo[User], to: Email, signInUrl: String)
    extends EffectRequested[EmailError] derives MarcelCodec

given EffectRequestedMeta[OnboardingEmailRequested] =
  EffectRequested.captured[OnboardingEmailRequested](
    EffectDeliveryMode.ProviderIdempotent
  )
```

Conventions:

- **Suffix `Requested`** (past tense) — matches `UserCreated`, `FieldUpdated`,
  etc. The class name is the wire discriminator; renaming is a breaking
  change for replay.
- **Never start an effect type with `Marcel` and an uppercase letter**
  (`MarcelX…`): the prefix is framework-reserved (the password-reset email uses
  it). Boot refuses an app handler for such a type, and a write that requests
  one fails with `EFFECT_TYPE_RESERVED`.
- **`EffectRequested[Err]`** — `Err` is the effect's closed set of known
  errors: the error type of the port it calls (`EmailError` for
  `EmailSender`), an app enum with `derives MarcelCodec`, or `Nothing`.
  The framework persists a known error and hands it back to
  `onTerminalFailure` and the `trackedEffects` query.
- **`derives MarcelCodec`** — provides the encoder/decoder the macro picks
  up. Same rule as entities and command args.
- **`given EffectRequestedMeta[E]`** — one per effect type, with an explicit,
  immutable delivery mode, built only by `EffectRequested.captured` or
  `EffectRequested.materialized` (app code cannot construct one). Choose `ProviderIdempotent` only when the provider
  guarantees deduplication for Marcel's key; otherwise choose `AtMostOnce`.
  The macro reads the case
  class's fields at compile time to:
    - Set `effectType` to the simple class name.
    - Build the `context: List[Ref]` extractor by scanning `RefTo[?]`
      fields (also `Option[RefTo[?]]` and `List[RefTo[?]]`).
    - Capture the codec so the worker can decode payload back to `E`.
- **`RefTo[?]` fields auto-populate context**, which is what powers the
  `forEntity(user)` query. Add the refs the UI will ask about.

### 2. Emit the effect from a command handler (jvm/)

<!-- compile-check -->
```scala
import scala.language.implicitConversions

object OpenShopHandler extends Handler(OpenShopCommand):
  def handle(args: OpenShopCommand, actor: User, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, List[EventDraft]] =
    Right(List(
      Shop.create(NewShop(args.name)).draft,
      // ← just include the case class — the facts the email renders are
      //   snapshotted HERE, at request time
      OnboardingEmailRequested(actor.id, to = actor.email,
        signInUrl = "https://app.example.com/login")
    ))
```

The implicit conversion from `EffectRequested` to `EventDraft` lifts the
case class — no `.toDraft`, no `.enqueue`, no method call. **The case class
IS the event.**

The runtime mints the `TrackedEffect` row id inside the writer lock. In
`ProviderIdempotent` mode it also becomes the stable provider key; in
`AtMostOnce` mode no provider key is exposed.

### 3. Implement the handler (jvm/)

<!-- compile-check: CI type-checks this canonical CapturedAsyncHandler against the current framework (framework/scripts/check-skill-snippets.sh). Keep it compiling. -->
```scala
// jvm/effects/OnboardingEmailHandler.scala
package app

import marcel.async.*
import marcel.entity.*
import marcel.effects.*
import scalatags.Text.all.*

class OnboardingEmailHandler
    extends CapturedAsyncHandler[OnboardingEmailRequested, EmailError, Unit]:

  override def retryPolicy = RetryPolicy.exponential(maxAttempts = 5)

  // Eligibility ONLY — proceed or skip. The facts the email renders are already
  // frozen in `req`; the guard never rebuilds them from current rows.
  override def currentGuard(req: OnboardingEmailRequested)(using db: Db) =
    db.view[User].find(req.user) match
      case Some(user) if user.isActive => CurrentGuard.Proceed
      case Some(_) => CurrentGuard.Skip("account deactivated before the send")
      case None    => CurrentGuard.Skip(s"user ${req.user.value} no longer exists")

  def execute(req: OnboardingEmailRequested, ctx: EffectCtx, ports: Ports)(using cap: NonIdempotentWriteEffect) =
    val subject = "Welcome"   // English source; the catalog renders the reader's language
    ports.emailSender
      .send_!(
        to = req.to,
        subject = subject,
        html = EmailLayout(ctx.i18n.default.locale, subject)(
          p("Your account for ", b(req.to.value), " is ready."),
          p(a(href := req.signInUrl)("Sign in"))
        ),
        text = s"Your account for ${req.to.value} is ready. Sign in: ${req.signInUrl}"
      )
      .map(_ => ())

  def onSucceeded(req: OnboardingEmailRequested, ctx: EffectCtx, result: Unit)(using db: Db) = Nil
  def onSkipped(req: OnboardingEmailRequested, ctx: EffectCtx, reason: String)(using db: Db) = Nil

  // REQUIRED (abstract — won't compile without it). A welcome email has no
  // in-flight domain state to release, so Nil is the conscious opt-out.
  def onTerminalFailure(
      req: OnboardingEmailRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[EmailError]
  )(using db: Db) = Nil

  // REQUIRED. Unknown outcomes are not clean failures. Return pure drafts that
  // park any in-flight business state for investigation.
  def onNeedsManualReconciliation(
      req: OnboardingEmailRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using db: Db) =
    Nil
```

The explicit handler aliases live in `jvm/Handlers.scala`. Their common invocation parameters are:

- `req: E` — the decoded case class (framework decodes from opaque JSON via
  the codec).
- `ctx: EffectCtx` — carries `trackedEffectId`, cumulative `attemptNumber`,
  `startedAt`, `providerIdempotencyKey: Option[String]` and `i18n: I18nCatalogs`.
  Provider-idempotent effects receive the same key across retries/refires;
  at-most-once effects receive `None`. `ctx.i18n.default` is the renderer for the
  app's language — `ctx.i18n.default.locale` is what `EmailLayout` wants.
  `execute` and every `on*` hook receive it. `attemptNumber` and `startedAt`
  name the attempt the run acts on, which a recovery run may have inherited
  from an earlier run; when the run acts on no attempt (`onSkipped`,
  `onTerminalFailure` after `Preparation.Fail`), `attemptNumber` is the next,
  never-opened number and `startedAt` is when this run started.
- `ports: Ports` — the full ports registry (superset of the command
  handler's `CommandPorts`, adding async-only ports like `EmailSender`);
  read external state / call SDKs through it.

An effect requested by a command writes its hook drafts as that command's
actor. One requested by work a cron, temporal rule or webhook started
writes only inside `systemWriteScope`, which defaults to nothing: declare
it as the `app-events` skill's "Async authority" section shows.

`db: Db` exists only in `currentGuard`/`prepare` and the pure completion/failure hooks. `execute`
receives the captured or persisted prepared provider input and cannot observe newer projected data
accidentally.

The worker serializes exact `groupKey`s and runs different keys concurrently, up
to `AppMain.jobWorkerParallelism` (4 by default). Override that positive bound in
`AppMain` only when the app host and external destinations can safely absorb more
parallel calls. An empty key is still a real key, so all effects with `groupKey =
""` serialize globally.

### 4. Register in `AppMain`

Add the command handler to `AppMain`'s handler tuple, in both the
`MarcelApp` type parameter and the `handlers` value, and the effect handler
to `effectHandlers`:

<!-- compile-check-skip: AppMain is the app's one composition root, which the fixture declares -->
```scala
// jvm/AppMain.scala
object AppMain extends MarcelApp[Schema, AuthContext, CommandPorts, Ports, (OpenShopHandler.type, /* … */)]:
  val handlers = (OpenShopHandler, /* … */)

  override val effectHandlers: List[marcel.effects.EffectHandler[?, Ports, ?, ?]] =
    List(new OnboardingEmailHandler)  // ← here
```

`AppMain.effectHandlers` is empty by default, and accepting a request for an
unregistered effect type fails closed. The runtime registers the handlers
by `meta.effectType` at boot and starts the effect worker.

## Retry + outcome semantics

### Delivery contract

Marcel durably records one intent and every attempt, but it cannot atomically
commit its event log together with a remote provider. If the provider succeeds
and the process dies before `EffectAttemptSucceeded` is persisted, boot recovery
sees an unfinished attempt. Provider-idempotent delivery re-runs it and is therefore
at-least-once; at-most-once delivery parks it for operator reconciliation.

`ProviderIdempotent` is a promise about the destination: its
`NonIdempotentWriteEffect` call must forward the provider key (the port reads
`write.idempotencyKey` from its capability, the same value as
`ctx.providerIdempotencyKey`), and the provider must guarantee deduplication.
Marcel verifies its persisted key but cannot verify the remote provider honored
it. An effect whose only write may repeat (`IdempotentWriteEffect`), or that
only reads, declares `ProviderIdempotent` and need not forward the key:
re-firing it is already safe.

`AtMostOnce` makes the opposite tradeoff. `NotSent` failures may retry, but an
`OutcomeUnknown` from its `NonIdempotentWriteEffect` call or crash recovery transitions to
`NeedsManualReconciliation` without another provider call. Reconciliation is a lifecycle,
not a third delivery mode.

One `TrackedEffect` represents **one intended unsafe provider operation**. Inside one attempt you
may make any number of registered `_!` calls that require `ReadEffect` or
`IdempotentWriteEffect`, plus at most one registered public port call that requires
`NonIdempotentWriteEffect`. A second registered unsafe call is rejected before its provider delegate runs,
and the attempt follows the first call's recorded answer under the normal settlement rules: a
success makes the effect `Sent` with a `localCompletionFailure`, an unknown outcome parks or
retries by delivery mode, and a key conflict parks. The effect parks with cause
`MultipleUnsafeCalls` when the second call is what made the first call's outcome unrecordable. If the provider exposes a real atomic multi-step
transaction, hide it behind one `_!` port operation. Otherwise split the workflow into separate
`EffectRequested` intents, each with its own key and lifecycle.

This enforcement lives at the handler's supplied `ports` registry boundary; Marcel is not a JVM
sandbox. **Never** call a global Live singleton, retain a raw port/SDK client in the handler, or do
HTTP/disk/network IO directly. Arbitrary Scala can bypass registry wrapping, so those paths are
unsupported and outside the guarantee. The app's `Ports` type must be a concrete case class with
one field per port (`Unit` only for effect-less apps); other registry shapes fail compilation.
`marcel app verify` follows workspace helpers with statically known implementations. Pass the supplied
`ports` or an immutable alias to each helper that needs a port. See the `external-effect` skill
for the calls the gate checks and the forms that can escape inspection.
Marcel counts one guarded public port API call as one logical provider operation; it cannot count
independent SDK/network mutations hidden inside that method body. Keep each unsafe `_!` body to one
mutation or one genuinely atomic provider transaction.

Every registered unsafe `_!` method must return `Either[PortFailure[Err], A]` (the registry macro
rejects any other shape). The wrapper records the provider's answer before handler code sees it. A
handler cannot safely discard that result or relabel success or an unknown outcome as `NotSent`:
once a provider outcome is durably settled, rejected app-authored completion or compensation
drafts record `localCompletionFailure` without changing that authoritative `Sent`, `Failed`, or
`NeedsManualReconciliation` status or re-firing the provider.

`execute` returns `Either[PortFailure[Err], Result]`; `onSucceeded` converts a successful result
into domain events committed atomically with the outcome. To keep a file the provider returned,
`onSucceeded` returns `StoredFileRef.upload(content)`'s `draft` with the field change storing its
`file` (`app-assets` skill); no other hook of an effect handler can upload. Five outcomes drive
different worker behavior:

| Result | Status transition |
|---|---|
| `Right(result)` | `Sent(at = now)` — terminal; `onSucceeded` transforms `result` into domain event drafts that normally commit in the same transaction. If a concurrent write changes state it read, Marcel re-runs `onSucceeded` against current state, never `execute`. If current writer rules reject them or `onSucceeded` throws, Marcel preserves `Sent`, records `localCompletionFailure`, and does not retry the provider. |
| `Left(PortFailure.Known(error))` | `Failed(reason = error.toString, at = now)` — terminal, with `error` persisted. **Bypasses `retryPolicy`.** When an earlier attempt's outcome was unknown and no operator has resolved it since, only the `Known` answer of the attempt's `NonIdempotentWriteEffect` call, made under the provider key, ends it `Failed`; a `Known` returned without that answer (from a `ReadEffect` read or handler logic) parks it in `NeedsManualReconciliation`. |
| `Left(PortFailure.NotSent(detail))` | If `retryPolicy.nextRetryAt(attempt, now)` returns `Some(t)` → `Retrying(retryAt = t)`. Otherwise → `Failed(...)`; when an earlier attempt's outcome was unknown and no operator has resolved it since, → `AutoReconciling` if the handler declares `Reconciliation.automatic` (below) and the park cause allows a lookup (`ParkCause.canReconcileAutomatically`), and `NeedsManualReconciliation` otherwise. |
| `Left(PortFailure.OutcomeUnknown(detail))` | After the attempt's `NonIdempotentWriteEffect` call, `AtMostOnce` enters `AutoReconciling` when the handler declares `Reconciliation.automatic` (below), and otherwise parks immediately. `ProviderIdempotent` retries with the same key and then ends `Sent`, `Failed` when a later attempt's `NonIdempotentWriteEffect` call answers `Known`, or, on any other end such as retries running out on `NotSent` attempts, `AutoReconciling` under `Reconciliation.automatic` when the park cause allows a lookup, and `NeedsManualReconciliation` otherwise. In an attempt that made no `NonIdempotentWriteEffect` call (a `ReadEffect` read failed first), it retries like `NotSent`. |
| `Left(PortFailure.KeyConflict(detail))` | Parks immediately. The provider proved that the persisted logical-call key conflicts with the current payload; never mint a replacement key. |

Return a port's `PortFailure` from `execute` as is. When the port's `Err` differs from the
effect's, convert only the known error with `failure.mapKnown(...)` — never collapse a failure into
`NotSent`, since that would re-fire calls whose outcome is unknown. When the registered port
answered `NotSent`, the worker believes only `Known` or `NotSent` from the handler, retries any
other returned value, and fails an ordinary exception at once.

The provider key identifies the persisted intent, not a freshly built request body. A retry may
read newer projected state; ports must still forward the same key. If the provider rejects that key
because the payload changed, the port's `KeyConflict` parks the row for reconciliation. For
every provider, model each distinct mutation/send as its own `EffectRequested` intent rather than
calling unsafe `_!` methods multiple times in one handler.

When the registered port answered `Known`, `execute` must return that answer as `Known`, its
`Err` mapped if needed. Returning `Right` or another `PortFailure`, or throwing, ends the effect as
`TerminalFailure.Unrunnable`, and the provider is never called again for it.

Any other throwing `execute` keeps what the registered port observed. After a confirmed provider
success it settles `Sent` with `localCompletionFailure`. After a `NotSent` answer, or before any
`NonIdempotentWriteEffect` call, nothing reached the provider, so an ordinary exception fails the
effect at once as `TerminalFailure.Unrunnable`, never retried, or parks it when an earlier
attempt's outcome was unknown and no operator has resolved it since. An interruption or a JVM error
such as running out of memory retries instead. After an unknown answer, or when the
`NonIdempotentWriteEffect` call itself throws or starts and records no result, the outcome is
unknown: provider-idempotent mode retries with the same key and at-most-once mode parks.

### `onTerminalFailure` — the failure-compensation hook (required)

Whenever a row reaches terminal `Failed` — a known error, an exhausted
retry chain, or a throw from `execute` — the worker calls the handler's `onTerminalFailure(req, ctx,
failure)` and commits the returned events atomically with the failure
outcome. The method is abstract: every captured/materialized async handler must declare its
failure path or it doesn't compile.
`failure: TerminalFailure[Err]` is one of `Known(error)` (the port or `prepare` answered with a
known error), `RetriesExhausted(lastDetail)` once the retry policy gives up, or
`Unrunnable(detail)` when `execute` threw before anything reached the provider, the framework
cannot read the effect's stored input, or `execute` did not return the port's `Known` answer, or
`ConfirmedByOperator(explanation)` when a person confirmed on the jobs page that the call failed. Every
case also has `failure.attempts`, the number of provider attempts the effect made. An unknown outcome never enters this hook; it goes to
`onNeedsManualReconciliation`. Until an operator resolves it, every later attempt that ends the effect
goes there too, except the `Known` answer of a `NonIdempotentWriteEffect` call under the provider key. If
a concurrent write changes state the hook read, Marcel re-runs the hook against current state.

### `onNeedsManualReconciliation` — unknown-outcome recovery (required)

When Marcel cannot prove whether the provider committed, it calls
`onNeedsManualReconciliation(req, ctx, required)` and commits those pure drafts atomically
with `EffectNeedsManualReconciliation`. The hook has no effect capability and must not
perform IO. Use it to move `Charging` to `NeedsReview`, for example. If a
concurrent write changes state it read, Marcel re-runs it against current state. If it
throws or returns invalid drafts, Marcel still persists the operational state.

`required.parkReason` says why the effect parked: `ManualParkReason.Unconsultable(cause)` when
no lookup ran, with `cause` one of `NoAnswer` (an `AtMostOnce` call got
no answer), `CrashedMidAttempt`, `RetriesEndedAfterNoAnswer`, `KeyConflict` (the request changed
under its provider key), `MultipleUnsafeCalls` (a second unsafe call hid the first call's
outcome), or `CannotRunHandler`; `AutomaticGaveUp(cause, why)` when automatic reconciliation
(below) gave up. `ParkCause.Unrecorded` appears only in the status of
a replayed park that was stored without a cause; the hook never receives it. `required.reason` is the framework's English diagnostic for operators,
`required.attempts` the provider attempts made, and `required.deliveryMode` the effect's mode.

This is the framework's "rollback": forward recovery via compensating
events. If the requesting command parked a row in an in-flight state, the
hook is where the state machine moves forward:

<!-- compile-check -->
```scala
import scala.language.implicitConversions

class ChargePaymentHandler
    extends CapturedAsyncHandler[ChargePaymentRequested, PaymentError, ChargeId]:
  override def currentGuard(req: ChargePaymentRequested)(using db: Db) =
    db.payments.find(req.payment) match
      case Some(payment) if isSettleable(payment.status) => CurrentGuard.Proceed
      case _ => CurrentGuard.Skip("payment is no longer awaiting this charge")

  def execute(req: ChargePaymentRequested, ctx: EffectCtx, ports: Ports)(using
      cap: NonIdempotentWriteEffect
  ): Either[PortFailure[PaymentError], ChargeId] =
    ports.payments.charge_!(req.amountCents)

  def onSucceeded(req: ChargePaymentRequested, ctx: EffectCtx, chargeId: ChargeId)(using
      db: Db
  ): List[EventDraft] =
    db.payments.find(req.payment) match
      case Some(payment) if isSettleable(payment.status) =>
        List(
          payment.update(_.copy(status = PaymentStatus.Paid)).draft,
          ReceiptEmailRequested(payment.id, req.receiptTo, req.amountCents)
        )
      case _ => Nil

  def onSkipped(req: ChargePaymentRequested, ctx: EffectCtx, reason: String)(using db: Db) = Nil

  def onTerminalFailure(
      req: ChargePaymentRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[PaymentError]
  )(using db: Db) =
    db.payments.find(req.payment) match
      case Some(payment) if isSettleable(payment.status) =>
        List(payment.update(_.copy(status = statusAfter(failure))).draft)
      case _ => Nil // someone already moved it — don't stomp

  private def isSettleable(status: PaymentStatus): Boolean =
    status == PaymentStatus.Charging || status == PaymentStatus.NeedsReview

  private def statusAfter(failure: TerminalFailure[PaymentError]): PaymentStatus =
    failure match
      case TerminalFailure.Known(PaymentError.CardDeclined) => PaymentStatus.Declined
      case TerminalFailure.Known(PaymentError.AmountTooSmall) => PaymentStatus.BelowMinimum
      case TerminalFailure.Known(PaymentError.Other(_)) | TerminalFailure.RetriesExhausted(_) |
          TerminalFailure.Unrunnable(_) | TerminalFailure.ConfirmedByOperator(_) =>
        PaymentStatus.Failed

  def onNeedsManualReconciliation(
      req: ChargePaymentRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using db: Db) =
    db.payments.find(req.payment) match
      case Some(payment) if payment.status == PaymentStatus.Charging =>
        List(payment.update(_.copy(status = PaymentStatus.NeedsReview)).draft)
      case _ => Nil
```

The receipt is emitted from `onSucceeded`, so it exists only if the charge did.
`currentGuard` and every hook run against current state, so each one acts
only on a row still in a state this effect's own flow put it in. One effect
can pass through several of them: `onNeedsManualReconciliation` moves `Charging` to
`NeedsReview`, an operator `refire`s, `currentGuard` runs again, and the new
attempt ends in `onSucceeded` or `onTerminalFailure`. So `currentGuard` and
the terminal hooks accept the in-flight state AND the review state this
handler's own parking hook sets (`isSettleable`). A check on `Charging` alone
skips the refired attempt in `currentGuard`, or leaves a charged payment in
`NeedsReview` forever in a terminal hook. The parking hook accepts only the
in-flight state. Any other state means someone else moved the row: skip in
`currentGuard`, return `Nil` from a hook. Domain events only —
re-firing-unsafe `_!` calls don't compile here; a follow-up effect is still
expressible by returning another `EffectRequested` draft.

Hooks can run long after the call: during automatic reconciliation, or days
later when a person confirms the outcome. When the app lets a person retry
(a new effect on the same row), a late hook of the old effect would find the
row in the same in-flight state. No handler writes when an attempt starts,
so the command that requests the effect owns the fence: it stores a fresh
token on the row and puts the same token in the request. Every hook acts
only while the row's token still equals `req.token`.

### Automatic reconciliation

Every `AtMostOnce` handler declares `reconciliation`, even when it is
`Reconciliation.Manual`, the default: every unknown outcome parks for a
person. Declare `Reconciliation.automatic` when the provider lets you find
out what became of this one call:

| The provider offers | The lookup |
| --- | --- |
| A free field it stores (metadata, external id) and searches by | Searches by `ctx.callReference` |
| A free field without search, but a listing | Lists recent records and filters by the reference |
| A webhook that echoes the free field | Reads the answer the webhook stored on the row |
| No free field, but a request datum unique per call | Searches by it, only when the domain allows one call per row; otherwise a false match |
| An idempotency key | Nothing: make the effect `ProviderIdempotent`; a retry resends safely |
| Nothing observable | Stay `Reconciliation.Manual` |

The effect then enters `AutoReconciling`, and a reconciliation job runs the
lookup up to `policy.maxAttempts` times (8 over about an hour by default)
before parking it with `ManualParkReason.AutomaticGaveUp`. The first lookup
runs at once. A concurrent write that changes what the lookup read ends that
lookup's attempt, and the attempt still counts. Only a park whose cause names one call admits a lookup: a key
conflict, a second unsafe call, or a handler that cannot run always goes to a
person.

<!-- compile-check -->
```scala
import scala.language.implicitConversions

class CardChargeHandler
    extends CapturedAsyncHandler[ChargePaymentRequested, PaymentError, ChargeId]:
  def execute(req: ChargePaymentRequested, ctx: EffectCtx, ports: Ports)(using
      cap: NonIdempotentWriteEffect
  ): Either[PortFailure[PaymentError], ChargeId] =
    ports.payments.charge_!(req.amountCents, ctx.callReference)

  override def reconciliation =
    Reconciliation.automatic() { (req, ctx, ports) =>
      summon[Db].payments
        .find(req.payment)
        .flatMap(_.charge)
        .filter(_.reference == ctx.callReference)
        .flatMap(recorded => outcomeOf(recorded.charge)) match
        case Some(stored) => Right(Some(stored))
        case None => ports.payments.findCharge_!(ctx.callReference).map(_.flatMap(outcomeOf))
    }

  private def outcomeOf(
      charge: ProviderCharge
  ): Option[ReconciledOutcome[PaymentError, ChargeId]] =
    charge.state match
      case ChargeState.Paid => Some(ReconciledOutcome.Succeeded(charge.id))
      case ChargeState.Declined(error) => Some(ReconciledOutcome.Failed(error))
      case ChargeState.Pending => None

  def onSucceeded(req: ChargePaymentRequested, ctx: EffectCtx, chargeId: ChargeId)(using
      db: Db
  ) = Nil
  def onSkipped(req: ChargePaymentRequested, ctx: EffectCtx, reason: String)(using db: Db) = Nil
  def onTerminalFailure(
      req: ChargePaymentRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[PaymentError]
  )(using db: Db) = Nil
  def onNeedsManualReconciliation(
      req: ChargePaymentRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using db: Db) = Nil
```

- Mark the call with `ctx.callReference` and look it up by the same value.
  It is the provider key when the effect has one, and otherwise the effect id
  and attempt number. A call made without it cannot be found.
- The lookup only reads: it holds `ReadEffect` and the `Db`. A webhook may
  have stored this call's answer on the row: use it only when it is final
  and carries the same reference, and otherwise ask the provider, since a
  stored pending answer can be stale.
- Answer `Right(None)` while the provider has no record yet or the call is
  still pending, and `Left` when the lookup failed; both look again. Only a
  finding settles: `Succeeded` runs `onSucceeded` with the provider's
  result, `Failed` runs `onTerminalFailure` with `TerminalFailure.Known`.
  Never answer `Failed` for "not found" or "pending": the call may still
  land.
- A late provider success that arrives during the lookups settles the
  effect `Sent` and ends the reconciliation job.
- The person sees `pending` the whole time, up to an hour. Show it as "we
  are confirming with the provider", not as a spinner.

### The last hop: what the person sees

A known error is worth carrying only when it reaches the person who can act
on it. The port's author decided who can resolve each `Err` case
(`external-effect`, "Known errors"); the handler turns that decision into
three things:

- **A domain state** that names the outcome. `statusAfter` moves the payment
  to `Declined` or `BelowMinimum`, never one generic `Failed` for every
  reason; screens and rules read the domain row.
- **Copy** for that state, written for the person who sees it (`i18n`
  skill): "Your card was declined." for the payer, "This price is below the
  card minimum." for the admin who sets prices.
- **A next action** for whoever can resolve it: "Use another card" for the
  payer, a link to the price settings for the admin. A `Failed` payment
  says what is left: contact support, with the provider's code when there
  is one. The domain row does not hold that code; the page reads it from
  the tracked effect row's `knownError`, as the onboarding label in
  "Reading status from a query / UI" does.

Offer a retry only when it can change the answer. The worker never retries
a `Known` error, and a "Try again" that repeats the same charge with the
same card gets the same refusal. A retry helps after a new input (another
card) or after time (`RetriesExhausted` during an outage).

Match `failure` with no wildcard, as `statusAfter` does: a new case in the
port's `Err` then fails compilation (the build runs with `-Werror`) until
someone decides what the person sees. Test each known error's state
directly:

<!-- compile-check -->
```scala
// test/effects/ChargePaymentHandlerSpec.scala
package app

import marcel.async.JobPrincipal
import marcel.core.*
import marcel.entity.*
import marcel.values.*
import marcel.effects.{EffectCtx, TerminalFailure, TrackedEffect}
import marcel.testkit.*
import munit.FunSuite

import java.time.Instant

class ChargePaymentHandlerSpec extends FunSuite:
  private val ctx = EffectCtx(
    trackedEffectId = RefTo[TrackedEffect]("te-charge"),
    attemptNumber = 1,
    startedAt = Instant.EPOCH,
    principal = JobPrincipal.unprivilegedSystem,
    providerIdempotencyKey = None,
    i18n = marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
  )
  private val payment = Payment(
    RefTo("payment-1"),
    Instant.EPOCH,
    Instant.EPOCH,
    MoneyCents.unsafe["USD"](1500L),
    Email.unsafe("ana@x.com"),
    PaymentStatus.Charging
  )
  private val request = ChargePaymentRequested(payment.id, payment.amountCents, payment.receiptTo)

  test("a declined card leaves the payment Declined"):
    given Db = TestDb.of[Schema](row(payment))
    assertEquals(
      new ChargePaymentHandler().onTerminalFailure(
        request,
        ctx,
        TerminalFailure.Known(PaymentError.CardDeclined)(attempts = 1)
      ),
      List(payment.update(_.copy(status = PaymentStatus.Declined)).draft)
    )
```

### Which `PortFailure` does a port return?

- **Known(error)** — a definitive answer the port declares in its `Err`:
  the provider refused, or a local check failed before any provider call,
  and nothing took effect, so retrying cannot help. Examples:
  - A card decline or an amount below the provider's minimum.
  - "Malformed email address" (the provider rejected the destination).
  - An unset or unreadable setting (`EmailError.NotConfigured`).
- **NotSent(detail)** — transient failure where re-firing cannot
  double-fire: the call DEFINITELY did not execute. Examples:
  - Connection refused, DNS resolution failure, TLS handshake failure.
  - HTTP 429 rate limit (rejected before processing; retry with backoff).
- **OutcomeUnknown(detail)** — the call MAY have executed. Examples:
  - Response timeout or connection reset AFTER the request was written.
  - Any 5xx (a 500 can fire mid-processing after the side effect landed;
    502/504 mean "upstream state unknown") — unless the destination
    documents stronger guarantees.
  - A 2xx whose body the port cannot parse.
  For the attempt's `NonIdempotentWriteEffect` call, the worker uses the effect
  type's persisted delivery mode; callers cannot change semantics per error
  or per request. A `ReadEffect` call that fails this way before any
  `NonIdempotentWriteEffect` call is retried like `NotSent`: nothing unsafe ran.
- **KeyConflict(detail)** — the provider proved that automatic retry
  cannot safely converge: a persisted idempotency key already accepted
  with a different payload. The worker parks immediately; never change the
  key to escape the conflict.

`PortFailure.exchange` and `PortFailure.fromHttp` classify an HTTP
exchange this way; the `http-request` skill shows them.

If unsure whether the call EXECUTED, prefer `OutcomeUnknown` — collapsing
an unknown outcome into `NotSent` is exactly the double-fire bug. If the
failure is clearly pre-execution and just transient, prefer `NotSent` —
the policy will exhaust attempts and the row terminates anyway, but you
preserve the option of recovery.

### Operator reconciliation

An authenticated administrator resolves a parked effect with
`POST /__marcel/admin/effects/:id/reconcile` and a non-empty explanation:

- `confirmedSucceeded` on a handler with `Reconciliation.automatic`, for a
  park whose cause names one call → `AutoReconciling` for one lookup. A
  found success runs `onSucceeded` with the provider's result. A found
  failure ends the effect `Failed` and runs `onTerminalFailure` with
  `TerminalFailure.Known`: the provider's answer wins over the person's.
  Finding nothing settles it `Sent` with a local repair mark and runs no
  hook, and so does a lookup that cannot run because the declaration or the
  stored request throws, even for a `Unit` result. For any other park, or on a `Manual` handler, a `Result` of `Unit`
  settles `Sent` and runs `onSucceeded`.
  When `Result` carries data (a charge id), a person cannot supply it:
  `Sent` with a local repair mark, and the row stays in its review state.
  Give the app an admin command that resolves that state.
- `confirmedFailed` → `Failed`, and `onTerminalFailure` runs with
  `TerminalFailure.ConfirmedByOperator(explanation)`.
- `refire` → `Queued` plus a fresh execution job atomically. The effect keeps
  its original delivery mode/key and cumulative effect-attempt history, while
  the fresh carrier job receives a fresh retry budget. The resolution settles
  the attempts made so far: a captured handler's `currentGuard` runs again
  before the next attempt, and when every later attempt ends `NotSent`, the
  effect ends `Failed` and `onTerminalFailure` receives `RetriesExhausted`.
  Unless a concurrent write moved it, the row is still in the review state
  `onNeedsManualReconciliation` set, so both `currentGuard` and the terminal hook's
  status check must accept that state to run and settle the refired attempt
  (`isSettleable` in the payment example above).

The runtime persists the authenticated admin as `resolvedBy`; a request body
cannot spoof the actor. Resolution is compare-and-set from
`NeedsManualReconciliation`, so stale/double decisions are rejected.

### Retry policy overrides

Default: `RetryPolicy.default`, 8 attempts. After each failure the worker
waits up to 30 s, then 1, 2, 4, 8, 16 and 30 minutes, each wait drawn
between half its delay and the whole of it, so the scheduled waits add up
to about 31 to 61.5 minutes; attempt time and wake-up delay come on top.
This budget covers definite retryable failures (`NotSent`); an unknown
outcome follows the delivery-mode rules in "Delivery contract" above.
Override per-handler when:

- **`RetryPolicy.none`** — schedule no retry after a definite recorded failure.
  Delivery-mode rules still govern ambiguous/crash-open attempts.
- **`RetryPolicy.fixed(N, delayMs)`** — constant cadence. Use for poll-loop
  integrations where exponential interacts badly with the upstream's rate
  windows.
- **`RetryPolicy.exponential(maxAttempts = N)`** — the default curve with
  another budget: `maxAttempts = 3` schedules at most a minute and a half of
  waits. Most common override.
- **`RetryPolicy.exponential(N, baseDelayMs, maxDelayMs)`** — another curve:
  the delay starts at `baseDelayMs` and stops growing at `maxDelayMs`, both
  applied before jitter. A cap below the base throws.

`exponential(N, jitter = false)`, `exponential(N, baseDelayMs = …)` and
`exponential(N, maxDelayMs = …)` do not compile: pass both delays, or use
`exponential(N)`.

## Reading status from a query / UI

<!-- compile-check -->
```scala
// shared/repositories/OnboardingRepository.scala
object OnboardingRepository:
  def latestEmail(user: RefTo[User])(using
      db: Db
  ): Option[TrackedEffectRecord[OnboardingEmailRequested]] =
    db.trackedEffects[OnboardingEmailRequested].forEntity(user).latest
```

Then the view matches on it. A row that failed with a known error says why,
and what the reader can do about it. Without one, the row does not say why:
retries ran out, the effect could not run at all (no attempt), an operator
recorded the failure, or the stored known error no longer decodes because
`Err` has changed since. The label then states only what the row
records and suggests nothing. In a real app the labels are `Copy`
definitions (`i18n` skill):

<!-- compile-check -->
```scala
def onboardingEmailLabel(user: RefTo[User])(using db: Db): String =
  OnboardingRepository.latestEmail(user) match
    case None => "— no email scheduled"
    case Some(email) =>
      email.status match
        case _: EffectStatus.Sent                      => "✓ welcome email sent"
        case _: EffectStatus.Failed                    => failedEmailLabel(email)
        case _: EffectStatus.NeedsManualReconciliation => "⚠ provider outcome needs review"
        case _: EffectStatus.Skipped                   => "— welcome email skipped"
        case EffectStatus.Queued | EffectStatus.Attempting | _: EffectStatus.Retrying =>
          "⏳ sending welcome email"
        case _: EffectStatus.AutoReconciling => "⏳ confirming with the provider"

// An admin reads this list, so each known error names what an admin can do.
def failedEmailLabel(email: TrackedEffectRecord[OnboardingEmailRequested]): String =
  email.knownError match
    case Some(EmailError.NotConfigured(setting, problem)) =>
      s"✗ email is not set up: $setting ($problem)"
    case Some(EmailError.QuotaExceeded) => "✗ email quota used up: raise it, then resend"
    case Some(EmailError.Other(code, message)) => s"✗ the provider refused it ($code): $message"
    case None => s"✗ welcome email not sent (${email.attempts.size} attempts)"
```

The query layer hides the opaque JSON payload — `.latest` returns
`TrackedEffectRecord[OnboardingEmailRequested]` with the decoded case
class in `.value` and, on a `Failed` row, the decoded known error in
`.knownError`.

Other available query methods on `db.trackedEffects[E].forEntity(ref)`:

- `.all` — every matching row, oldest first.
- `.latest` — most recently updated row (handy for "show the last
  attempt").
- `.succeeded` — rows in terminal `Sent`.
- `.failed` — rows in terminal `Failed` (this is the deadletter view).
- `.needsManualReconciliation` — rows parked for an operator decision.
- `.localCompletionFailures` — rows whose provider outcome is already settled but whose
  app-authored completion or compensation drafts were rejected. They retain their authoritative
  `Sent`, `Failed`, or `NeedsManualReconciliation` status; repair local state through an audited command
  and never re-fire the provider.
- `.pending` — rows still in flight (`Queued` / `Attempting` /
  `Retrying` / `AutoReconciling`).

## `.awaited(timeout)`: request-response UX over the async core

When the user IS waiting for a re-firing-unsafe effect's result — checkout
must answer "declined" in the same response — mark the EMISSION in the
command handler (import `scala.concurrent.duration.*`):

<!-- compile-check -->
```scala
import scala.concurrent.duration.*
import scala.language.implicitConversions

object CheckoutPaymentHandler extends Handler(CheckoutPaymentCommand):
  def handle(args: CheckoutPaymentCommand, actor: User, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, List[EventDraft]] =
    db.payments.findOrReject(args.paymentId, "UNKNOWN_PAYMENT").map(payment =>
      List[EventDraft](
        payment.update(_.copy(status = PaymentStatus.Charging)).draft,
        ChargePaymentRequested(payment.id, payment.amountCents, payment.receiptTo)
          .awaited(15.seconds),
        PaymentWebhookRequested(payment.id)
      )
    )
```

Only the charge holds the response; the merchant webhook delivery is
fire-and-forget and independent of the charge outcome. (The receipt email is
NOT here — it depends on the charge succeeding, so it's emitted from
`ChargePaymentHandler`'s success branch. See Anti-patterns.)

`POST /__marcel/commands/CheckoutPaymentCommand` then holds the HTTP response until every
`.awaited` emission reaches an automatic terminal outcome (`Sent`, `Failed`,
`NeedsManualReconciliation`, or provider `Sent` with a rejected local completion) or outlives its own
timeout — per-emission timeouts, so a fast fraud-check and a slower charge can each get their own
budget. Unmarked emissions never hold the response. The response gains an `effects` array
(`[{id, effectType, status: "sent"|"skipped"|"failed"|"needsManualReconciliation"|"localCompletionFailed"|"pending", error?}]`,
awaited emissions only) and its `patch` already includes the domain
events the effect handler produced — success events from `execute` followed by `onSucceeded`,
compensation events from `onTerminalFailure`, or investigation-state events from
`onNeedsManualReconciliation` — so "declined → order marked failed" reaches the client in one request-response, while the
charge itself still runs post-commit with retries and idempotency keys.

`localCompletionFailed` is only the awaited-response rendering for provider `Sent` whose local
completion failed: `onSucceeded` threw or its returned drafts were rejected. Its `error` is that
reason. A row-level `localCompletionFailure` marker is broader: it can also accompany `Failed` or
`NeedsManualReconciliation` when their compensation or reconciliation drafts were rejected. Treat every
marker as local repair work, not as permission to retry the provider.

Timeout is a soft landing: still 200, unfinished effects report
`pending`, and the UI converges through the normal commits stream.

**Pending reaches the user AS STATE, not as a special response.** On
timeout the patch shows the in-flight domain state (`Charging`) — which
is the truth, and which the UI must be able to render anyway: the same
state is what a refresh, a second tab, or another device sees while the
worker runs. Four rules make this a non-event:

1. Model the in-flight status as an **enum + workflow** (`Charging →
   Paid | Failed`, see `workflow-state-machine`) and `match` on it in
   the view — the compiler then forces the "processando…" branch to
   exist.
2. `validate` rejects a duplicate intent while in flight ("payment
   already in progress") so a user staring at pending can't double-charge
   by resubmitting.
3. Pick the timeout well above the destination's p99 (15s for a ~2s
   charge) — pending should be the rare tail, not the normal path.
4. The timeout ends the wait, not the effect. Under the default
   `retryPolicy` an effect whose provider keeps refusing (`NotSent`) keeps
   the row in its in-flight state through about 31 to 61.5 minutes of
   scheduled waits, plus attempt time and wake-up delay, before it ends
   `Failed`; an unknown outcome follows "Delivery contract". When
   the user is waiting for the answer and the product would rather give up
   early, declare a shorter `retryPolicy` on the handler
   (`RetryPolicy.exponential(maxAttempts = 3)` schedules at most a minute
   and a half of waits).

Leave fire-and-forget effects (a welcome email, a webhook delivery)
unmarked: awaiting them only slows the response down.

## When to use this skill vs `external-effect`

| Scenario | Skill | Why |
|---|---|---|
| User submits form, waits for the result on-screen, the call only reads | `external-effect` (sync `ports.<port>.<method>_!`) | `ReadEffect` + coupled — fail the command if the external call fails. |
| **Any email send** (welcome, receipt, …) | `tracked-effect` + `email-sender` | Duplicate email is unsafe AND the user reading it is a separate session. `send_!` takes `(using NonIdempotentWriteEffect)`, so sync email doesn't compile in a command handler; the stable key deduplicates only because Resend honors idempotency. The body is a ScalaTags `Frag` built in `execute` from the payload's typed inputs — never persisted markup. |
| Webhook delivery to a customer's URL | `tracked-effect` (with `http-request` for the underlying call) | Decoupled, retry-friendly, destination might be slow. |
| Reindex search after a bulk operation | `app-events` (event handler) | An idempotent write; a re-run after a read conflict is harmless. |
| Check a provider's status for pending orders | `app-events` (one event or job per order) | Reads only; map each call's `Left` as `external-effect` shows. |
| Stripe charge at checkout | `tracked-effect` + `.awaited(timeout)` on the emission | Unsafe to re-fire inline (never callable sync); Stripe must deduplicate the stable key, while the user still gets "declined" in the same response. |
| Stripe subscription renewal (cron-triggered) | `tracked-effect` | Decoupled — cron tries again next day if it fails. |
| LLM chat completion the user is reading on-screen | `external-effect` only when duplicate cost/result is acceptable; otherwise `tracked-effect` + `.awaited(timeout)` | The user is waiting, but that does not make re-firing safe. Use `ReadEffect` only when the product explicitly accepts duplicate calls and their cost. |

## The port rule

**An effect handler never talks to the outside world except through a
port** — a narrow trait per destination, received as a dependency (a
field of the `ports` registry `execute` is handed), never an SDK
client constructed in the handler body, a global Live singleton, or a
captured client.

That is what makes an effect testable end to end: a scenario run
substitutes a fake for every registered port at boot and refuses to
start when one has none, so the real handler runs, its DB writes land,
and nothing reaches the network. A destination reached outside the
registry escapes that substitution and really goes out. See the
`external-effect` skill for declaring a port and installing its fake.

The corollary for assertions: a scenario asserts that the effect
EXECUTED and what it produced — the `EffectRequested` payload in
`trace.requestedEffects`, and the rows the handler's success events
wrote. What a message SAYS is handler logic: unit-test it by calling the
handler directly with a fake port.

## Anti-patterns

- **Don't ship an id-only payload and have `prepare` join back to the
  aggregate to build the message body** — a later edit rewrites what the
  customer was told. From a real benchmarked app:

  <!-- compile-check-skip: the WRONG example is not meant to compile -->
  ```scala
  // WRONG: the intent carries only the id; prepare re-reads mutable display facts
  case class AppointmentReminderRequested(appointment: RefTo[Appointment])
      extends EffectRequested[Nothing] derives MarcelCodec
  // ...inside prepare:
  professionalName = appointment.professional.map(_.name.value)  // live join at send time
  ```

  Rename the professional and every pending reminder tells the customer a
  name they never booked. Right shape — the request snapshots what the
  message states; the guard keeps only the eligibility re-check:

  <!-- compile-check -->
  ```scala
  case class AppointmentReminderRequested(
      appointment: RefTo[Appointment],  // for the guard + status queries
      to: PhoneNumber,
      customerName: String,
      serviceName: String,
      professionalName: String,
      startAt: Instant
  ) extends EffectRequested[Nothing] derives MarcelCodec
  // currentGuard: Proceed only while the appointment is still Confirmed
  ```

- **Don't reflexively return `Nil` from `onTerminalFailure` when the
  requesting flow has an in-flight domain state.** If checkout moved the
  order to `Charging` and the charge fails for good, a `Nil` hook leaves
  the order stuck in `Charging` FOREVER — the `TrackedEffect` row knows
  it failed, but the domain row lies. The compiler forces you to write
  the method; it cannot force the right compensation. Ask "did the
  command that emitted this effect park any row in an in-flight state?"
  — if yes, the hook must move that state machine forward (see the
  `onTerminalFailure` section above). The command's events are never
  un-inserted (the log is append-only, and the external world was never
  in your transaction).
- **Don't emit an effect from the command when it depends on ANOTHER
  effect's outcome.** Both effects of one command commit get independent
  lifecycles — a receipt email emitted next to the charge fires even
  when the card is declined. Emit dependent effects from the success
  branch of the effect they depend on (`ChargePaymentHandler.onSucceeded`
  above returns the `ReceiptEmailRequested` next to the `Paid` update) or
  from an `OnTransition` on the state change.

  Rule: in the command commit, only effects UNCONDITIONAL on each other.
- **Don't perform two unsafe provider operations in one effect handler.** One tracked intent owns
  one provider key and one retry decision. The runtime rejects a second registered-port call, and
  the attempt follows the first call's recorded answer under the normal settlement rules; it parks
  with `MultipleUnsafeCalls` when the second call made that answer unrecordable. Wrap a genuinely atomic remote
  transaction behind one port method, or return a follow-up `EffectRequested` draft after the first
  operation succeeds so the next mutation gets its own durable identity.
- **Don't bypass the supplied `ports` value.** A global Live singleton, captured raw port/SDK
  client, or direct HTTP/disk/network call is outside Marcel's registered-port fence. The
  capability prevents unsafe calls in re-fireable handler kinds; it is not receiver provenance or
  a JVM sandbox.
- **Don't move the wrapped port call onto another thread.** Call `ports.port.method_!(...)`
  synchronously on the handler thread. `Future { ports.port.method_!(...) }` and custom executors
  lose the thread-local attempt guard. A synchronous port may await its SDK's Future internally.
- **Don't hide multiple independent provider mutations inside one unsafe `_!` body.** The guard
  counts public registered-port calls, not arbitrary SDK/network operations. One method may wrap a
  real atomic provider transaction; otherwise expose/schedule separate tracked intents.
- **Don't read pending TrackedEffects to decide "is this user already
  enqueued for an onboarding email?"** in a hot path — the projected
  state is eventually consistent. If you genuinely need at-most-once-per-
  user semantics for the *intent*, use a uniqueness constraint on a
  domain entity (e.g. `WelcomeEmailMarker { userId: RefTo[User]
  @uniqueKeys("userId") }`) and emit the effect only if you successfully
  create the marker in the same batch.
- **Don't put long-running compute in `handle`** — the worker dispatches
  one effect at a time per `groupKey`. A 30-second handler stalls every
  other effect with the same group. If the work is genuinely long,
  consider breaking it into multiple effect types or moving the heavy
  lifting to a separate process.
- **Don't bypass `PortFailure` by throwing for control flow** — an ordinary exception from
  `execute` before its `NonIdempotentWriteEffect` call fails the effect at once, with no retry, and
  a throw after it keeps the port's answer. Return `Left(PortFailure.NotSent(...))` for a transient failure that
  should retry and `Left(PortFailure.Known(...))` for a definite one. Throw only on a bug.
- **Don't share state across attempts in a class-level `var`** —
  attempts can be interleaved with other effects of the same type. Keep
  handler state in `EffectCtx` (which the framework provides per
  attempt) or in the projected DB.

## Don't add these without a reason

Some shapes look tempting but break the model:

- **Multiple handlers for the same effect type**: 1:1 only. If you want
  pub/sub-style fan-out, emit one effect per consumer (`OnboardingEmailRequested`
  + `OnboardingWebhookRequested`) — each becomes its own
  TrackedEffect row with its own status.
- **Cross-handler dependencies** ("A must complete before B"): not
  built-in. Emit B from a handler that observes A's terminal `Sent`
  status (typically a cron, or a separate command triggered by an admin
  UI watching the deadletter view).
- **Cancelling a queued effect**: not built-in. If the underlying
  business reason for the effect goes away (booking canceled, user
  deleted), the eligibility check — `currentGuard` (captured) or
  `prepare` (materialized) — detects it and returns
  `CurrentGuard.Skip`/`Preparation.Skip`: the row terminates cleanly as
  `Skipped`.

## When NOT to use this skill

- **Async reads and idempotent writes** (provider reads, status checks,
  reconciliation sweeps, upserts) — use an event handler or job
  (`app-events`). A tracked effect is for a `NonIdempotentWriteEffect` call,
  for a write whose result the response awaits, or for a read whose result
  the response awaits and that costs too much to repeat when the command
  re-runs.
- **A read coupled to command success** — use `external-effect` and call
  the port inline. The tracked-effect machinery is overhead when the result
  must arrive before the command returns.
- **In-app notifications** — model as a `Notification` entity; the UI
  reads it directly. No external destination, no need for the worker.
- **Pure data transformation** (no external call) — write it in the
  command handler. The worker is for side effects on the outside world.
