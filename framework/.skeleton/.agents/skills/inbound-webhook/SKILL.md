---
name: "inbound-webhook"
description: "Use when an EXTERNAL provider must call INTO the app — Stripe/payment callbacks, GitHub pushes, WhatsApp/Meta messages, Slack event subscriptions, Mercado Pago notifications, Resend delivery events, any 'configure this URL in the provider dashboard' integration. Covers the WebhookHandler primitive: a POST /webhooks/<name> route with framework-run signature verification (WebhookVerifier catalog), the registration challenge handshake providers like Meta and Slack require before they accept the URL (WebhookChallenge catalog), durable redelivery dedupe via the provider's event id, and a synchronous handler that converts the payload into event drafts. NOT for outbound calls the app makes (use external-effect / tracked-effect) and NOT for user-facing endpoints (users go through commands/queries)."
---

# inbound-webhook — provider callbacks that land in the event log

An **inbound webhook** is a provider-facing HTTP endpoint: the external
service POSTs a delivery to `/webhooks/<name>` and your handler records the
external fact as events. Direction matters — this is the *inbound* twin of
the outbound effect ports (`external-effect`, `tracked-effect`).

## Provider setup — include it in your final reply

When adding or changing webhook setup, your final reply lists the setup steps
left for the user, in execution order:

- The provider dashboard area where they register the endpoint, and the
  environment or mode that matches the app's configuration.
- The complete endpoint URL in one copyable value: the app's public address
  plus the registered webhook path, preserving any base path. The app's
  declared paths are listed in `/__marcel/schema` under `webhooks`.
- The exact event types or subscriptions the implemented handlers need, when
  the provider requires a selection.
- Where to obtain or create each signing secret or verify token, and the
  declared secret name it is bound under (`secrets` skill, "Binding the
  values"). Refer to secret names, never secret values.

Follow the provider's setup order. For Stripe, create the event destination
in Workbench in the matching environment. Specify the event source (your
account or connected accounts) and Snapshot or Thin payload format that match
the implemented handler before selecting its exact event types; a handler
reading a Checkout Session from `data.object` needs Snapshot events. Save
the complete endpoint URL. Then reveal that destination's signing secret
and bind it under the declared secret name.

For a local-only address, use the provider's supported forwarding tool.
Stripe Dashboard destinations require publicly reachable HTTPS. For local
Stripe forwarding, first give complete mode-appropriate commands with their
provider scope and event selection. For TEST/sandbox, when no complete
command is available, give `stripe listen --events <implemented-event-types>
--forward-to <complete-local-endpoint-URL>` with actual values only for one
event type or multiple event types known to share one payload format. One
forwarding URL cannot combine Snapshot and Thin events; for mixed or unknown
formats, give the tool, exact URL and event names separately. The signing
secret to bind is the one the listener prints; keep the listener running
while testing. Use a complete mode-appropriate command for LIVE; when the mode
is unknown, ask the user to confirm it before giving a command.

A secret takes effect when the app restarts, so the restart comes before the
test.

When the mode or the public address is unknown, say what the user must
confirm; for a missing public address, give the registered path and explain
how to combine it with the app's address. Keep the other setup steps
actionable.

## The pieces

### 1. Signing secret — `jvm/AppSecrets.scala` (see the `secrets` skill)

Nearly every provider signs deliveries with a shared secret. Declare it:

<!-- compile-check-skip: a member of the app's AppSecrets object -->
```scala
val stripeWebhookSecret = Secret("STRIPE_WEBHOOK_SECRET", "Stripe webhook signing secret (whsec_...)")
```

### 2. Handler — `jvm/Webhooks.scala` (or alongside your handlers)

<!-- compile-check -->
```scala
// shared/repositories/BillingInvoiceRepository.scala
/** Root aggregate: BillingInvoice. */
object BillingInvoiceRepository:
  def ofStripeInvoice(stripeInvoiceId: String)(using db: Db): Option[BillingInvoice] =
    db.billingInvoices.where(_.stripeInvoiceId == stripeInvoiceId).headOption

// jvm/Webhooks.scala
object StripeWebhook extends AppWebhook("stripe"):
  def verify = WebhookVerifier.stripe(AppSecrets.stripeWebhookSecret)

  override def dedupeKey(req: WebhookRequest) =
    req.bodyJson.toOption.flatMap(_.hcursor.get[String]("id").toOption)

  def handle(req: WebhookRequest, ports: CommandPorts)(using db: Db) =
    req.bodyJson.map { payload =>
      payload.hcursor.get[String]("type").toOption match
        case Some("invoice.paid") =>
          val stripeInvoiceId =
            payload.hcursor.downField("data").downField("object").get[String]("id").toOption
          stripeInvoiceId
            .flatMap(BillingInvoiceRepository.ofStripeInvoice)
            .map(_.update(_.copy(isPaid = true)).draft)
            .toList
        case _ =>
          Nil
    }
```

Returning `Nil` acknowledges an event type the app does not handle.

### 3. Registration — `jvm/AppMain.scala`

Add it to `override def webhooks = List(StripeWebhook)`.

## Verification — REQUIRED, pick from the catalog

`verify` is abstract: you must decide. The framework runs it over the **raw
request bytes** before your handler; an unverified delivery never reaches
`handle`. Pick the provider's scheme:

| Provider | Verifier |
|---|---|
| Stripe | `WebhookVerifier.stripe(secret)` |
| GitHub | `WebhookVerifier.github(secret)` |
| Meta / WhatsApp / Instagram | `WebhookVerifier.meta(secret)` (+ a `metaHub` challenge — see below) |
| Slack | `WebhookVerifier.slack(secret)` (+ the `slackUrlVerification` challenge — see below) |
| Shopify | `WebhookVerifier.shopify(secret)` |
| Resend (or anything Svix-based) | `WebhookVerifier.resend(secret)` / `.svix(secret)` |
| Mercado Pago | `WebhookVerifier.mercadoPago(secret)` |
| Generic HMAC header | `WebhookVerifier.hmacSha256("X-Signature", secret)` (also `hmacSha1`; `encoding`/`prefix` params) |
| Shared token in a header | `WebhookVerifier.secretToken("X-Webhook-Token", secret)` |
| Shared token in the URL | `WebhookVerifier.secretTokenQuery("token", secret)` — LAST RESORT: the secret rides the query string, which leaks into access/proxy/CDN logs. Only when the provider can't set headers; use a dedicated token you can rotate, never a reused credential |
| Anything else | `WebhookVerifier.custom(req => ...)` |
| Provider signs nothing | `WebhookVerifier.none` — explicit, deliberate opt-out |

Never reimplement HMAC by hand and never verify inside `handle` — the
catalog exists so verification is one declared line.

## Registration handshake — one line, when the provider demands one

Some providers refuse to *save* the URL until it answers a challenge call.
That call is not a delivery, so the framework answers it for you: declare
the scheme next to `verify` and nothing else changes — the handshake never
reaches `handle`, never gets a dedupe key, and never appends to the log.

| Provider | Challenge | What the provider does |
|---|---|---|
| Meta / WhatsApp / Instagram | `WebhookChallenge.metaHub(verifyTokenSecret)` | UNSIGNED `GET ?hub.mode=subscribe&hub.verify_token=…&hub.challenge=…`; the framework compares the token constant-time and echoes the challenge as `text/plain` (403 on mismatch) |
| Slack (Events API) | `WebhookChallenge.slackUrlVerification` | SIGNED `POST {"type":"url_verification","challenge":…}`; verified first (an unsigned one is 401), then echoed (a signed one with no challenge value is 400) |
| Everyone else | `WebhookChallenge.none` (default) | nothing — the URL is saved without being called |

`/__marcel/schema` reports each webhook's `handshake`, which tells you what the
provider dashboard will do.

The Meta verify token is a value the **user creates** — Meta does not
issue it. In the setup steps, tell them to generate a long random
string (32+ chars, e.g. `openssl rand -hex 32`), bind it under the app's
declared secret name and restart the app, before submitting or verifying the
callback URL with the same token in the Meta dashboard's "Verify token" field. The **app secret** is
different: Meta issues it (App dashboard → Settings → Basic → App secret)
and it signs deliveries,
not the handshake. After saving the URL the user must
still **subscribe to the `messages` field** on the WhatsApp Business Account
— a verified endpoint with no field subscribed receives nothing.

Full WhatsApp example:

<!-- compile-check-skip: members of the app's AppSecrets object -->
```scala
// jvm/AppSecrets.scala
val whatsappAppSecret = Secret("WHATSAPP_APP_SECRET", "Meta app secret (signs deliveries)")
val whatsappVerifyToken = Secret("WHATSAPP_VERIFY_TOKEN", "Verify token pasted into the Meta dashboard")
```

<!-- compile-check -->
```scala
// jvm/Webhooks.scala
object WhatsAppWebhook extends AppWebhook("whatsapp"):
  def verify = WebhookVerifier.meta(AppSecrets.whatsappAppSecret)
  override def challenge = WebhookChallenge.metaHub(AppSecrets.whatsappVerifyToken)

  // The event this commit emits; widen it to every row its handler writes.
  override def asyncWriteScope =
    AsyncWriteScope(appEvents = Set(summon[AppEventMeta[WhatsAppMessageReceived]].eventType))

  // WhatsApp's per-message id, stable across redeliveries. Status callbacks
  // (delivered/read) carry no `messages[]`, so fall back to `statuses[].id`.
  override def dedupeKey(req: WebhookRequest) =
    req.bodyJson.toOption.flatMap { payload =>
      val value = payload.hcursor
        .downField("entry").downArray
        .downField("changes").downArray
        .downField("value")
      value.downField("messages").downArray.get[String]("id").toOption
        .orElse(value.downField("statuses").downArray.get[String]("id").toOption)
    }

  def handle(req: WebhookRequest, ports: CommandPorts)(using db: Db) =
    req.bodyJson.map(payload => List(WhatsAppMessageReceived(payload).produced))
```

The two secrets gate different things. Only the **verify token** gates
"Verify and save": while it is unbound the handshake answers 500
(misconfiguration, so the dashboard's retry succeeds once you bind it), and a
token that doesn't match what the user typed answers 403. The **app secret**
gates deliveries — an endpoint can verify and save with the app secret still
unbound, and then every real delivery answers 500 until it is bound.

## Idempotency — return the provider's event id

Providers redeliver: on timeouts, on 5xx, sometimes spuriously. Override
`dedupeKey` with the provider's unique event/delivery id (Stripe `evt_...`,
GitHub `X-GitHub-Delivery` header, Svix `svix-id`, ...). The framework maps
it to a durable dedupe key: a redelivery replays the original commit —
same response, no double-processing — even across app restarts.

`dedupeKey` can read headers too: `req.header("x-github-delivery")`.

## Outcome semantics — get these right

- `Right(drafts)` → **200**. The drafts commit atomically (same write path
  as commands: validation, invariants, one fsync).
- `Left(error)` → **400, PERMANENT**. Persisted as a rejection; the provider
  must not retry, and redeliveries replay the same 400. Use for "this
  payload can never be processed".
- **throw** → **500, TRANSIENT**. Nothing is persisted; the provider's retry
  re-runs the handler. So let exceptions from flaky external calls
  propagate — do NOT catch-and-`Left` them, or a transient failure becomes
  a permanently rejected event.

Rare providers have bespoke semantics (e.g. retry-forever-unless-200).
Override the response mapping only then:

<!-- compile-check-skip: overrides that compile only inside the app's webhook object -->
```scala
override def rejected(errors: List[OperationError]) =
  WebhookResult(200, Json.obj("ok" -> Json.False))   // this provider must always see 200
override def accepted = WebhookResult(200, Json.obj("received" -> Json.True))
```

## Keep the handler fast

Providers time out in seconds and their dashboards flag slow endpoints. The
webhook body should verify → record the fact → 200. When real work follows
(LLM call, fan-out, sending email), emit an AppEvent and do the work in a
`DomainEventHandler` (durable, retried, off the request path). Name that
event and everything its handler writes in `asyncWriteScope`; the handler
also names what it writes in its own `systemWriteScope` (`app-events` skill,
"Async authority"):

<!-- compile-check -->
```scala
object PaymentProviderWebhook extends AppWebhook("payments"):
  def verify = WebhookVerifier.hmacSha256("X-Signature", AppSecrets.paymentsWebhookSecret)

  override def asyncWriteScope = AsyncWriteScope(
    entities = Set(MarcelEntity.of[BillingInvoice].name),
    appEvents = Set(summon[AppEventMeta[PaymentEventReceived]].eventType)
  )

  def handle(req: WebhookRequest, ports: CommandPorts)(using db: Db) =
    req.bodyJson.map(payload => List(PaymentEventReceived(payload).produced))
```

## Testing (see the `tests` skill)

Bind the secret and POST raw bytes through the routes; assert both the
response and the persisted state. For HMAC schemes, compute the signature in
the test with `javax.crypto.Mac` over the exact body string. For token
schemes it's one header. Also cover: wrong signature → 401 + nothing
persisted; redelivery of the same event id → no double-append.

## Gotchas

- The handler runs with **framework authority** (no logged-in user): no
  row-level write rules, no scope grants, system entities stay off-limits.
  If a delivery must be attributed to an app user, resolve the user from
  the payload (e.g. by the provider's customer id ↔ a field on your entity)
  inside the handler.
- `asyncWriteScope` bounds every app event, effect and job the handler
  emits, and every row their handlers write (`app-events` skill, "Async
  authority"). Its default `AsyncWriteScope.none` refuses them with
  `ASYNC_WRITE_SCOPE_DENIED`, a permanent 400 that redeliveries replay.
  Rows the handler itself writes need no scope.
- Dedupe replay compares the delivery body: if a provider regenerates
  payload contents between redeliveries (rare), the replay answers a
  fixed 409 `CLIENT_REQ_ID_CONFLICT` instead of a silent replay — still
  no double-processing, and the `rejected` override does NOT apply (it's
  a framework integrity signal, not a handler outcome).
- Bodies are capped at 1 MB (413 beyond it).
- `req.bodyJson` is `Left(INVALID_JSON)` for non-JSON bodies and for JSON nested
  more than 256 levels deep; form-encoded providers should parse `req.bodyString`.
