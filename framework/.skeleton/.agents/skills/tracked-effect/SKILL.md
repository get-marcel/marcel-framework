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

**Read `references/outcomes.md` before writing a handler.** It has the delivery
contract, both required hooks (`onTerminalFailure` and `onNeedsManualReconciliation`)
with a whole payment handler, automatic reconciliation, "The last hop: what the
person sees", "Which `PortFailure` does a port return?", operator reconciliation and
retry policy overrides.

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
   `Failed`; an unknown outcome follows "Delivery contract"
   (`references/outcomes.md`). When the user is waiting for the answer and
   the product would rather give up early, declare a shorter `retryPolicy`
   on the handler (`RetryPolicy.exponential(maxAttempts = 3)` schedules at
   most a minute and a half of waits).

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
  customer was told. For example:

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
  `onTerminalFailure` section of `references/outcomes.md`). The command's events are never
  un-inserted (the log is append-only, and the external world was never
  in your transaction).
- **Don't emit an effect from the command when it depends on ANOTHER
  effect's outcome.** Both effects of one command commit get independent
  lifecycles — a receipt email emitted next to the charge fires even
  when the card is declined. Emit dependent effects from the success
  branch of the effect they depend on (`ChargePaymentHandler.onSucceeded`
  in `references/outcomes.md` returns the `ReceiptEmailRequested` next to the `Paid` update) or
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
