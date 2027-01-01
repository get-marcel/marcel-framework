# Outcomes, retries and reconciliation

Part of the `tracked-effect` skill. Read it before writing a handler: `execute` and
every hook depend on these rules.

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
  "Reading status from a query / UI" (`SKILL.md`) does.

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
