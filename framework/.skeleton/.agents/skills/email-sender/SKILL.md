---
name: "email-sender"
description: "Use whenever the app needs to send transactional email — signup confirmation, receipt, welcome message, anything (password reset is framework-owned; never build it). Covers the framework-shipped `EmailSender` effect port (Resend-backed), how email bodies are written as ScalaTags `Frag`s (never hand-written HTML strings), and how the port is wired ONLY into the async worker path: emails are ALWAYS sent from inside a captured/materialized effect handler via `tracked-effect`, never sync from a command handler. Read `external-effect` for the IO-port pattern in general, and `tracked-effect` for the async-effect machinery this port plugs into."
---

# Sending email — the framework's only path is async via tracked-effect

> **An app never writes HTML by hand: email bodies are ScalaTags `Frag`s. If
> you are typing `<p>` inside a string, stop.**

**Email is always async in Marcel.** The user reading the email is, by
definition, a separate session from the one that triggered the send;
the HTTP response can (and should) return before SMTP entry. SMTP being
slow / down for a minute must not fail the originating command.

Concretely: `EmailSender` lives in `Ports` (the worker view), NOT in
`CommandPorts` (the command-handler view). Writing
`ports.emailSender.send_!(...)` inside a command handler's `handle` body
**does not compile** — the agent's nudge to emit an `EffectRequested` event
instead and put the SMTP call inside the corresponding
`CapturedAsyncHandler[E, Err, Result]` or `MaterializedAsyncHandler[E, Err, Prepared, Result]`.

The framework ships:

  - The trait `marcel.effects.EmailSender` and its Resend-backed live
    impl `ResendEmailSender(apiKey, from)` — both are `Secret`
    declarations, resolved at send time. It posts through one shared
    `HttpClient`; leave the optional `httpClient` argument alone.
  - `FakeEmailSender` for tests — captures sends to a queue (with the
    body already rendered), never touches the network.
  - `EmailLayout` — the one HTML shell: `EmailLayout(locale, title)(content*)`
    wraps your ScalaTags content in a 600px, inline-styled,
    dark-mode-safe document and sets `<html lang>`.
  - The async wiring via `tracked-effect` (see that skill for the
    full pattern).

## Trait

<!-- compile-check-skip: quotes the framework's own marcel.effects.EmailSender -->
```scala
trait EmailSender:
  def send_!(
      to: Email,
      subject: String,
      html: scalatags.Text.Frag,   // built with ScalaTags — never a String
      text: String,                // required plain-text twin
      from: Option[Email] = None
  )(using NonIdempotentWriteEffect): Either[PortFailure[EmailError], EmailMessageId]
```

`send_!` is unsafe to re-fire (sending twice = two emails), so it takes
`(using NonIdempotentWriteEffect)` — which makes it physically uncallable from a
command handler. Only tracked effect handlers receive the token, so only
they can send; the tracked effect guards the call, and its delivery mode,
not the capability, decides whether delivery is at most once.

Failures come back as a `PortFailure[EmailError]`, classified by retry
safety: `Known(EmailError.NotConfigured(setting, problem))`,
`Known(QuotaExceeded)` or `Known(Other(code, message))` when Resend
refused the message (never retried),
`NotSent` (connection refused, DNS, rate limit — retry cannot
double-send), `OutcomeUnknown` (response timeout, 5xx — the email MAY
have gone out), or `KeyConflict` (the stable key was already accepted
with a different payload). Return it from `execute` as is and the worker
does the right thing: provider-idempotent unknown outcomes retry under
the persisted delivery contract; a key conflict parks in
`NeedsManualReconciliation` instead of changing the key and risking a
duplicate.

**Idempotency is automatic.** The Live impl sends Resend an
`Idempotency-Key` equal to the tracked effect's persisted provider key.
It never derives the key from the current email body: a crash retry may
read newer entity state, but it must still identify the original send.
You never construct or pass a key.
Resend's deduplication is what closes the crash window; the Marcel worker
itself is at-least-once.

**One `EffectRequested` intent = one email.** Do not call `send_!` twice
inside one async handler: both calls would correctly carry the same
logical-operation key, and different payloads would park as a conflict.
Emit two effect intents when the product needs two distinct emails; each
intent receives its own durable key.

`to` and `from` are the typed `marcel.values.Email` (opaque type around
String) — the caller can't pass an unvalidated address into the wire
payload. `from` defaults to the `MAIL_FROM` secret configured on the
`ResendEmailSender` instance; override per call when you need to.
`MAIL_FROM` takes a bare address (`noreply@acme.com`) or one with a
display name (`Acme <noreply@acme.com>`); a per-call `from` is a bare
address only.

## The body: a ScalaTags `Frag`, plus a required text twin

`html` is a `scalatags.Text.Frag`. Build it with the ScalaTags
vocabulary — tags are functions, attributes use `:=`:

<!-- compile-check -->
```scala
import scalatags.Text.all.*

def shippedNoticeBody(customerName: String, orderNumber: String, trackingUrl: String): Frag =
  div(
    p("Hi ", b(customerName), ", order ", b(orderNumber), " is on its way."),
    p(a(href := trackingUrl)("Track your package"))
  )
```

Every value you pass is escaped as text, so a customer name holding `<`
or `&` renders as those characters and never as markup. `raw(...)` is the
one opt-out — don't reach for it.

`EmailLayout(locale, title)(content*)` is an optional shortcut for the outer
shell, so you don't have to think about the document around your content.
`locale` is the language the body is written in — pass
`ctx.i18n.default.locale`, the app's own language. **Every word in an email is
user-visible copy**, so the title and the body go through the app's catalog
(`ctx.i18n.default`) exactly like page copy — see the `i18n` skill. The
sentences are definitions in `shared/Copy.scala`:
`orderShipped = copy("Your order shipped")` and
`orderIsOnItsWay = copy("Hi {name}, order {number} is on its way.")`.

<!-- compile-check -->
```scala
import marcel.effects.{EffectCtx, EmailLayout}
import scalatags.Text.all.*

def shippedEmail(ctx: EffectCtx, customerName: String, orderNumber: String) =
  val m = ctx.i18n.default
  EmailLayout(m.locale, m(Copy.orderShipped))(
    p(m(Copy.orderIsOnItsWay, "name" -> customerName, "number" -> orderNumber))
  )
```

It produces a complete document with a 600px card, inline styles, a
system font stack and dark-mode-safe colors, sets the document `lang` from
`locale`, and uses `title` as both the document `<title>` and the card's
heading. Take it when the default look is fine. Skip it and build the whole
document yourself when the email wants its own design — `html` accepts any
`Frag`. If you do, remember what mail clients allow: inline styles only
(`<style>` blocks get stripped, external CSS never loads), tables for layout,
and an explicit background AND text color on anything that carries text.

`text` is **required**. HTML and text ship as one `multipart/alternative`
message; clients that refuse HTML, screen readers, and spam filters read
the text part. Resend will synthesize one from the HTML when it's missing,
but that derived version is consistently worse (chrome, inline URLs, no
line breaks), so the port asks you to write the twin — usually two lines:

<!-- compile-check -->
```scala
def shippedNoticeText(customerName: String, orderNumber: String, trackingUrl: String): String =
  s"Hi $customerName, order $orderNumber is on its way. Track it: $trackingUrl"
```

**Build the body at send time.** A materialized effect appends its
prepared payload to the event log before the send, so that payload holds
typed inputs (`Email`, order numbers, names) and the `Frag` is built in
the handler that does the sending. Markup put in the payload is markup in
the log forever — and a link with a token in it is a credential in the
log forever. The example below shows the shape.

## Wire it into `Ports` — NOT `CommandPorts`

<!-- compile-check-skip: the fixture declares the app's one Ports -->
```scala
// jvm/Ports.scala
import marcel.effects.{Clock, EmailSender, FileStorage, ResendEmailSender, SystemClock}

case class Ports(
    fileStorage: FileStorage = FileStorage.fromEnv(),
    clock: Clock = SystemClock,
    emailSender: EmailSender = ResendEmailSender(
      apiKey = AppSecrets.resendApiKey,
      from = AppSecrets.mailFrom
    )
)
```

Pass the `AppSecrets` declarations straight in — both are resolved at
send time, so there's no resolved string to fumble (no
`.value.getOrElse("")`) and no hardcoded sender to leave stale.

The corresponding `CommandPorts` (in `jvm/CommandPorts.scala`)
**does not declare `emailSender`**. That's the compile-time gate: a
command handler's `handle` body that tries `ports.emailSender.send_!(...)` fails
with "value `emailSender` is not a member of `CommandPorts`". The
error message hints at the right move: emit an `EffectRequested` event
and put the SMTP call inside a captured/materialized effect handler.

Declare both in `jvm/AppSecrets.scala` (`Secret` is JVM-only — it does
NOT go in `shared/`):

Declare them **from the framework constants** so the canonical env-var
names (`RESEND_API_KEY`, `MAIL_FROM`) are pinned by the framework, not
hand-typed — those names are the join key Marcel's managed-integration
catalog matches on (a typo silently disables the Marcel-provided path):

<!-- compile-check-skip: the fixture declares the app's one AppSecrets -->
```scala
object AppSecrets extends AppSecretsBase:
  val resendApiKey = ResendEmailSender.apiKey   // = Secret("RESEND_API_KEY", ...)
  val mailFrom = ResendEmailSender.from         // = Secret("MAIL_FROM", ..., masked = false)
```

Declare them on `AppMain` with
`override def declaredSecrets: List[Secret] = AppSecrets.all` (the
`secrets` skill) so both show up in the Secrets tab + `/__marcel/schema`. Nothing crashes boot if they're unset
— instead they surface in the missing-secret banner, and `send_!`
short-circuits to `Known(EmailError.NotConfigured(setting, problem))`
(no network), which names the unset secret and what is wrong with it.

**Marcel provides Resend by default (managed mode).** Resend is a managed
integration: in deployed environments Marcel injects its own Resend
credential, so a brand-new app sends email out of the box — **do NOT tell
the user to set up a Resend account or bind `RESEND_API_KEY`/`MAIL_FROM`**.
The Secrets tab shows a Resend card where they can switch to their own
key. (Local dev has no platform key, so managed isn't available there —
bind `MAIL_FROM = onboarding@resend.dev` + a dev key in the Secrets tab,
Resend test mode, zero DNS.)

## Without a verified domain (dev)

Resend accepts `onboarding@resend.dev` as the sender out of the box —
no DNS setup. Deliveries are restricted to the email registered on
your Resend account (so it's safe for development without leaking
test sends to real users). Bind `MAIL_FROM = onboarding@resend.dev` in
the Secrets tab; when you verify a domain in the Resend dashboard, swap
that binding to your domain's address. There is no hardcoded sender —
the value is always an explicit, visible binding.

## Use it via tracked-effect

The command handler emits the intent. The async handler does the send.
The email's sentences are definitions in `shared/Copy.scala` (the `i18n` skill):
`orderConfirmed = copy("Order confirmed")`,
`helloName = copy("Hello {name}")` and
`orderConfirmedBody = copy("Your order {number} is confirmed.")`.

<!-- compile-check -->
```scala
// 1. shared/effects/OrderConfirmationEmailRequested.scala — declare the intent
case class OrderConfirmationEmailRequested(
    to: Email,
    customerName: NonEmptyString,
    orderNumber: NonEmptyString
)
    extends EffectRequested[EmailError] derives MarcelCodec

case class PreparedOrderConfirmationEmail(
    to: Email,
    customerName: NonEmptyString,
    orderNumber: NonEmptyString
)
    derives MarcelCodec
given EffectRequestedMeta[OrderConfirmationEmailRequested] =
  EffectRequested.materialized[OrderConfirmationEmailRequested, PreparedOrderConfirmationEmail](
    EffectDeliveryMode.ProviderIdempotent
  )

// 2. jvm/Handlers.scala — emit from the command (no SMTP call here!)
import scala.language.implicitConversions

object PlaceOrderHandler extends Handler(PlaceOrderCommand):
  def handle(args: PlaceOrderCommand, actor: User, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, List[EventDraft]] =
    Right(List(
      Order.create(NewOrder(args.orderNumber, args.customerName, args.email)).draft,
      OrderConfirmationEmailRequested(args.email, args.customerName, args.orderNumber)
    ))

// 3. jvm/effects/OrderConfirmationEmailHandler.scala — do the actual send
import marcel.effects.EmailLayout
import scalatags.Text.all.*

class OrderConfirmationEmailHandler
    extends MaterializedAsyncHandler[
      OrderConfirmationEmailRequested,
      EmailError,
      PreparedOrderConfirmationEmail,
      Unit
    ]:
  def prepare(req: OrderConfirmationEmailRequested)(using db: Db) =
    Preparation.Ready(
      PreparedOrderConfirmationEmail(req.to, req.customerName, req.orderNumber)
    )

  def execute(email: PreparedOrderConfirmationEmail, ctx: EffectCtx, ports: Ports)(using
      cap: NonIdempotentWriteEffect
  ) =
    // The app's language, resolved from the catalog — never a hardcoded string.
    val m = ctx.i18n.default
    val subject = m(Copy.orderConfirmed)
    ports.emailSender.send_!(
      to = email.to,
      subject = subject,
      html = EmailLayout(ctx.i18n.default.locale, subject)(
        p(m(Copy.helloName, "name" -> email.customerName.value)),
        p(m(Copy.orderConfirmedBody, "number" -> email.orderNumber.value))
      ),
      text = s"$subject: ${email.orderNumber.value}"
    ).map(_ => ())

  def onSucceeded(
      req: OrderConfirmationEmailRequested,
      ctx: EffectCtx,
      email: PreparedOrderConfirmationEmail,
      result: Unit
  )(using db: Db) = Nil
  def onSkipped(req: OrderConfirmationEmailRequested, ctx: EffectCtx, reason: String)(using db: Db) = Nil

  // Required compensation hook — an email has no in-flight domain state,
  // so Nil is the conscious opt-out (see the tracked-effect skill).
  def onTerminalFailure(
      req: OrderConfirmationEmailRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[EmailError]
  )(using db: Db) = Nil

  def onNeedsManualReconciliation(
      req: OrderConfirmationEmailRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using db: Db) = Nil
```

Register the async handler in `AppMain.effectHandlers = List(new OrderConfirmationEmailHandler)`.

The command returns immediately (no SMTP wait); the framework's worker
dispatches the email asynchronously, retrying transient failures under
`RetryPolicy.default` (8 attempts whose scheduled waits add up to about 31
to 61.5 minutes, attempt time and wake-up delay on top), and surfaces
terminal `Failed` as a deadletter row queryable via
`db.trackedEffects[OrderConfirmationEmailRequested]`.
`ProviderIdempotent` is correct for this canonical Resend path because
`ResendEmailSender` forwards Marcel's persisted key and Resend honors it;
do not reuse that mode for an email provider that does not guarantee
deduplication for the supplied key.

Resend latencies are typically ~200–500ms inside the worker fiber, on
the virtual-thread blocking pool — fine; the user is checking their
email client, not staring at a spinner.

## Test with `FakeEmailSender`

A scenario proves the use case: the command ran, the worker delivered, and the
email went to the right person. `AppPorts.fakes` already binds a
`FakeEmailSender`, and `world.ports.emailSender` is that fake.

<!-- compile-check -->
```scala
// test/OrderEmailScenarioSpec.scala
package app

import marcel.values.*
import marcel.simulator.*
import munit.CatsEffectSuite

class OrderEmailScenarioSpec extends CatsEffectSuite:

  private def placedOrder = Scenario
    .of(AppMain, AppPorts.fakes)
    .register("ana@example.com", as = "ana")
    .command(
      "ana",
      PlaceOrderCommand(
        orderNumber = NonEmptyString.unsafe("A-123"),
        customerName = NonEmptyString.unsafe("Alice"),
        email = Email.unsafe("alice@x.com")
      )
    )
    .drainEffects()
    .expect("the confirmation went to the customer")(world =>
      assertEquals(world.ports.emailSender.sent.map(_.to.value), List("alice@x.com"))
    )

  test("placing an order sends the confirmation email"):
    placedOrder.run().map(trace => assertEquals(trace.rejections, Nil))
```

What the message says is the handler's logic: call `execute` directly with a
fake sender and read what it recorded.

<!-- compile-check -->
```scala
// test/effects/OrderConfirmationEmailHandlerSpec.scala
package app

import marcel.async.*
import marcel.core.*
import marcel.effects.*
import marcel.values.*
import marcel.effects.{EffectCtx, FakeEmailSender}
import marcel.effects.TestOnlyEffectCapabilities.given
import munit.FunSuite

import java.time.Instant

class OrderConfirmationEmailHandlerSpec extends FunSuite:

  private val ctx = EffectCtx(
    trackedEffectId = RefTo[TrackedEffect]("te-order"),
    attemptNumber = 1,
    startedAt = Instant.EPOCH,
    principal = JobPrincipal.unprivilegedSystem,
    providerIdempotencyKey = None,
    i18n = marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
  )

  test("the confirmation greets the customer by name and carries the order number"):
    val sender = new FakeEmailSender
    val email = PreparedOrderConfirmationEmail(
      to = Email.unsafe("alice@x.com"),
      customerName = NonEmptyString.unsafe("Alice"),
      orderNumber = NonEmptyString.unsafe("A-123")
    )
    val outcome = new OrderConfirmationEmailHandler().execute(email, ctx, Ports(emailSender = sender))
    assert(outcome.isRight, outcome.toString)
    sender.sent match
      case single :: Nil =>
        assertEquals(single.subject, "Order confirmed")
        assert(single.html.contains("Hello Alice"), single.html)
        assert(single.text.contains("A-123"), single.text)
      case other => fail(s"expected exactly one send, got ${other.size}")
```

`FakeEmailSender` records every send into an internal queue and
returns a `Right("fake-<uuid>")`, never touching the network.
`SentEmail.html` is the **rendered** markup — the fake renders the `Frag`
exactly like the live impl, so asserting on escaping in a test sees what
Resend would receive. The fake replaces the whole Resend transport, so
there is nothing to test there: the framework tests request building and
response and exception classification itself.

## Don't do this

- **Don't try to send email from a command handler.** It doesn't
  compile (the gate is real — `EmailSender` is not in `CommandPorts`).
  If the design feels like it needs sync email, the design is wrong —
  re-read the "email is always async" rationale at the top of this
  skill.
- **Don't call `HttpClient.send` against Resend directly from a
  handler.** Use the port. Inline IO is un-fakeable.
- **Don't ship the API key in source.** Always `AppSecrets.resendApiKey`.
- **Don't hardcode the sender address.** It's the `MAIL_FROM` secret
  (`masked = false`) — never `Email.unsafe("...")` a literal `from` in
  `Ports`. For dev, bind `onboarding@resend.dev` in the Secrets tab.
- **Don't use the production domain `from` address before verifying it
  in Resend.** Resend rejects unverified senders with 403; deliveries
  silently fail. `onboarding@resend.dev` is the only address that
  works pre-verification.
- **Don't write HTML as a string.** No `s"<p>...</p>"`, no
  `escapeHtml` helper of your own, no string concatenation of tags.
  Bodies are ScalaTags `Frag`s; escaping is the library's job.
- **Don't put rendered HTML in the effect payload.** Everything a
  materialized effect prepares is appended to the event log. Carry typed
  inputs there (`Email`, order numbers, names, `Instant`s) and build the
  `Frag` in the handler that sends.
- **Don't reach for `raw(...)`.** It is the one escape hatch ScalaTags
  offers and it re-opens exactly the hole `Frag` closes. If a body
  seems to need it, it doesn't.
- **Don't `send_!` from inside a loop without batching considerations.**
  Each email must be a distinct tracked-effect intent (and Resend free
  tier is 100 emails/day). Burst tests with a real key exhaust quota
  fast. Use `FakeEmailSender` in tests.

## When NOT to use this skill

- **Marketing / broadcast email** — Resend's transactional tier is
  not built for it; the deliverability model assumes 1:1 sends.
  Different product, different infra.
- **In-app notifications** — model as an entity (`Notification`) and
  read from the UI. Email is for out-of-band reach.
- **Webhooks / outbound HTTP that isn't email** — see the
  `http-request` skill. Same port pattern, different trait.
