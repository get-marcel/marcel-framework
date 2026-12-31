---
name: "http-request"
description: "Use whenever a handler needs to make an outbound HTTP call (GET to fetch, POST/PUT/PATCH/DELETE to mutate). Applies the `external-effect` port pattern to the JDK's built-in `java.net.http.HttpClient` (synchronous, no extra deps). Defines one port per API whose `_!` methods classify every answer with `PortFailure.exchange` and `PortFailure.fromHttp`, wires it into `CommandPorts`, and shows the handler/test pattern with a real example reading an API key from `AppSecrets`. Read `external-effect` first."
---

# HTTP requests from handlers

Handlers are synchronous (`def handle(args, actor: User, ports: CommandPorts)(using db: Db):
Either[OperationError, List[EventDraft]]`). Wrap outbound HTTP in an
**effect port** — never call `HttpClient.send` directly from a handler.
The port pattern (see the `external-effect` skill) makes the network
call fake-able in tests with a one-line override and pushes all the
pure work (URL building, JSON parsing, header construction, error
mapping) into `final` helpers that get full coverage for free.

Uses the JDK's built-in `java.net.http.HttpClient` (Java 11+, available
on JDK 25). No extra deps, no IO/Future ceremony.

## Define one port per API

In `jvm/effects/shipping.scala`: one trait per API the app calls, with just
the methods its handlers use. The port, not the handler, decides what each
status means: the effect worker records the port's answer as the provider's
outcome, so a 4xx handed back as `Right` would read as a success. The Live
class holds a single `HttpClient` instance (connection pool inside it) and is
`derives Effect` so the rule check fires.

The API's refusals become the port's known errors (`external-effect`, "Known
errors"). This one documents its 4xx body as
`{"error": {"code": "unknown_zip"}}`. The app user can fix `UnknownZip` by
checking the ZIP code, an app admin fixes `InvalidApiKey` by rebinding
`SHIPPING_API_KEY`, and nobody in the app can fix `Other`: support reads its
code.

<!-- compile-check -->
```scala
// shared/ShippingError.scala
enum ShippingError derives MarcelCodec:
  case UnknownZip
  case InvalidApiKey
  case Other(code: String)
```

<!-- compile-check -->
```scala
//> using target.platform jvm

package app

import io.circe.Decoder
import io.circe.parser.decode
import marcel.core.Effect
import marcel.effects.{HttpAnswer, ReadEffect, PortFailure}

import java.net.{URI, URLEncoder}
import java.net.http.{HttpClient, HttpRequest}
import java.nio.charset.StandardCharsets
import java.time.Duration

case class ShippingRate(priceCents: Int) derives Decoder

case class ShippingRefusalCode(code: String) derives Decoder
case class ShippingRefusalBody(error: ShippingRefusalCode) derives Decoder

trait ShippingApi:
  def rate_!(zip: String, apiKey: String)(using
      ReadEffect
  ): Either[PortFailure[ShippingError], ShippingRate]

class ShippingApiLive extends ShippingApi derives Effect:
  // Single shared client. Thread-safe; connection pool reuses sockets across calls.
  private val client: HttpClient = HttpClient.newBuilder()
    .connectTimeout(Duration.ofSeconds(10))
    .build()

  // --- pure helpers ---
  final def buildRateRequest(zip: String, apiKey: String): HttpRequest =
    val encodedZip = URLEncoder.encode(zip, StandardCharsets.UTF_8)
    HttpRequest.newBuilder()
      .uri(URI.create(s"https://shipping.example.com/rates?zip=$encodedZip"))
      .timeout(Duration.ofSeconds(20))
      .header("Authorization", s"Bearer $apiKey")
      .GET()
      .build()

  final def refusal(answer: HttpAnswer): PortFailure[ShippingError] =
    val documentedCode = decode[ShippingRefusalBody](answer.body).toOption.map(_.error.code)
    (answer.status, documentedCode) match
      case (408, _) => PortFailure.NotSent("HTTP 408: the API never read the request")
      case (401, _) => PortFailure.Known(ShippingError.InvalidApiKey)
      case (_, Some("unknown_zip")) => PortFailure.Known(ShippingError.UnknownZip)
      case (status, code) => PortFailure.Known(ShippingError.Other(code.getOrElse(s"http_$status")))

  // A 2xx the port cannot read proves nothing, so it is never Known.
  final def readRate(answer: HttpAnswer): Either[PortFailure[ShippingError], ShippingRate] =
    decode[ShippingRate](answer.body).left
      .map(error => PortFailure.OutcomeUnknown(s"unreadable ${answer.status} body: ${error.getMessage}"))

  // --- IO leaf ---
  def rate_!(zip: String, apiKey: String)(using
      ReadEffect
  ): Either[PortFailure[ShippingError], ShippingRate] =
    PortFailure
      .exchange(client)(buildRateRequest(zip, apiKey))
      .flatMap(answer => PortFailure.fromHttp(answer)(refusal))
      .flatMap(readRate)

object ShippingApiLive extends ShippingApiLive
```

`PortFailure.exchange` builds the request and sends it. A request that fails
to build, such as an API key with a line break that no header can carry, and a
failure to connect are `NotSent`; any other exception is `OutcomeUnknown`,
since the request may have reached the API. Build the request inside
`exchange`'s argument, as `rate_!` does: built before the call, a building
failure in a `NonIdempotentWriteEffect` method reads as a call that may have taken
effect.
`PortFailure.fromHttp` passes a status below 400 through, answers 429 with
`NotSent` and 5xx with `OutcomeUnknown`, and hands every other 4xx to
`refusal`. Each body is decoded once, into a case class with a derived
`Decoder`. `refusal` returns `Known` only for a 4xx that proves nothing took effect: a 408 says the API
never read the request, so it is `NotSent`.

`HttpClient.send` blocks the calling thread. The runtime invokes
handlers on threads that may block, so other requests go on during a
20-second wait. The wait holds one platform thread, so set a timeout.
**You don't need `IO.blocking`.**

A call that must not happen twice (create a label, start a payout) has
the same shape with `(using NonIdempotentWriteEffect)`: callable only from a tracked effect handler,
which sends `ctx.providerIdempotencyKey` as its `Idempotency-Key` header
(see Idempotency below). Its `refusal` also answers the provider's
reused-key error (Resend's is a 409 `invalid_idempotent_request`) with
`PortFailure.KeyConflict(answer.describe)` before the catch-all: the first
request with that key may have taken effect, so it is never `Known`.
`answer.describe` is the status and the start of the body, short enough to
persist with every retry. Like the framework's Resend port, it accepts only a
2xx as success: `fromHttp` passes a 3xx through, so the port answers it with
`PortFailure.NotSent(answer.describe)`. When a specific POST is semantically a query
(search endpoint, GraphQL read, rate quote), declare it with
`(using ReadEffect)` and a name that says what it fetches. Add one
method per endpoint as the app needs it.

## Wire the port into `CommandPorts`

<!-- compile-check-skip: the fixture declares the app's one CommandPorts -->
```scala
// jvm/CommandPorts.scala
case class CommandPorts(
    fileStorage: FileStorage = FileStorage.fromEnv(),
    clock: Clock = SystemClock,
    shippingApi: ShippingApi = ShippingApiLive
)
```

The `ShippingApiLive` companion is a singleton; one shared `HttpClient`
lives inside, reused across handlers. A second API gets its own port, with
its own known errors.

## Use it from a handler

<!-- compile-check -->
```scala
import marcel.effects.PortFailure

object FetchShippingRateHandler extends Handler(FetchShippingRateCommand):
  def handle(args: FetchShippingRateCommand, actor: User, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, List[EventDraft]] =
    for
      apiKey <- AppSecrets.shippingApiKey.value
      rate <- ports.shippingApi.rate_!(args.zip, apiKey).left.map(rateRejection)
    yield List(Quote.create(NewQuote(zip = args.zip, priceCents = rate.priceCents)).draft)

  private def rateRejection(failure: PortFailure[ShippingError]): OperationError =
    failure match
      case PortFailure.Known(ShippingError.UnknownZip) => Errors.unknownZip
      case PortFailure.Known(ShippingError.InvalidApiKey) => Errors.shippingNotConfigured
      case PortFailure.Known(ShippingError.Other(code)) => Errors.shippingRefused(code)
      case PortFailure.NotSent(_) | PortFailure.OutcomeUnknown(_) | PortFailure.KeyConflict(_) =>
        Errors.shippingApiError(failure.toString)
```

`AppSecrets.<name>.value: Either[OperationError, String]` — a missing
secret short-circuits the handler with a `MISSING_SECRET` rejection before
any HTTP call. `rateRejection` names every case with no wildcard, so a new
`ShippingError` case fails compilation until someone decides what the
person sees: `Errors.unknownZip` asks the app user to check the ZIP code,
`Errors.shippingNotConfigured` says an admin must connect the service, and
`Errors.shippingRefused(code)` puts the provider's code in the message the
person reads, with "contact support". A `detail` never reaches the person,
so a code kept only there is lost:

<!-- compile-check-skip: members of Copy and Errors, which the fixture declares -->
```scala
// shared/Copy.scala
val shippingRefused =
  copy("The shipping service refused this request (code {code}). Contact support with this code.")

// shared/Errors.scala
def shippingRefused(code: String): OperationError =
  OperationError.Form("SHIPPING_REFUSED", Message(Copy.shippingRefused, "code" -> code))
```

## Idempotency

For mutating calls that may be retried (boot recovery, agent retries),
include a stable `Idempotency-Key` header — never a fresh UUID per
call. The framework mints a retry-stable key for you; use it instead
of deriving one from business state:

- in event/transition or job handlers: `ctx.idempotencyKey` (same value
  on every attempt of the same logical work);
- in tracked effect handlers: `ctx.providerIdempotencyKey`, present only
  for `ProviderIdempotent` effects (`tracked-effect` skill);
- inside the port's `_!` body: `write.idempotencyKey` from its named write
  capability (`using write: NonIdempotentWriteEffect`), the same key with no
  extra parameter.

A command handler gets no key and makes no write, a write to a fresh key
included. A write that may repeat belongs in an event handler or job, one
that charges, sends a message or creates a provider record in a tracked
effect, and one that mirrors app state into another system in a
`LatestJobHandler` (`external-effect` skill).

Stripe-style services dedupe via this header automatically; others
ignore it harmlessly.

A mutation whose API honors no idempotency key belongs in a tracked
effect with `EffectDeliveryMode.AtMostOnce`: an unknown outcome parks for
reconciliation instead of re-firing (`tracked-effect` skill).

## Test it

Pure helpers on Live: one assertion per known error, and one per answer
that must not be `Known`:

<!-- compile-check -->
```scala
// test/effects/ShippingApiLiveSpec.scala
package app

import marcel.effects.{HttpAnswer, PortFailure}
import munit.FunSuite

class ShippingApiLiveSpec extends FunSuite:
  test("buildRateRequest attaches the bearer key"):
    val request = ShippingApiLive.buildRateRequest("12345", "abc")
    assertEquals(request.headers.firstValue("Authorization").orElse(null), "Bearer abc")

  test("refusal reads the API's documented code"):
    assertEquals(
      ShippingApiLive.refusal(HttpAnswer(400, """{"error":{"code":"unknown_zip"}}""")),
      PortFailure.Known(ShippingError.UnknownZip)
    )

  test("refusal reads a 401 as an invalid API key"):
    assertEquals(
      ShippingApiLive.refusal(HttpAnswer(401, "")),
      PortFailure.Known(ShippingError.InvalidApiKey)
    )

  test("refusal keeps an undocumented code in Other"):
    assertEquals(
      ShippingApiLive.refusal(HttpAnswer(422, """{"error":{"code":"zone_closed"}}""")),
      PortFailure.Known(ShippingError.Other("zone_closed"))
    )

  test("refusal reads a 408 as never sent"):
    assertEquals(
      ShippingApiLive.refusal(HttpAnswer(408, "")),
      PortFailure.NotSent("HTTP 408: the API never read the request")
    )

  test("readRate reads the quoted price"):
    assertEquals(
      ShippingApiLive.readRate(HttpAnswer(200, """{"priceCents":1234}""")),
      Right(ShippingRate(1234))
    )

  test("a 200 body the port cannot read is OutcomeUnknown, never Known"):
    ShippingApiLive.readRate(HttpAnswer(200, "<html>maintenance</html>")) match
      case Left(PortFailure.OutcomeUnknown(_)) => ()
      case other => fail(s"expected OutcomeUnknown, got $other")
```

The whole flow with a fake, including the refusal the person sees:

<!-- compile-check -->
```scala
// test/ShippingRuntimeSpec.scala
package app

import cats.effect.IO
import marcel.boot.*
import marcel.core.*
import marcel.runtime.*
import marcel.effects.{ReadEffect, PortFailure}
import marcel.i18n.Arg
import marcel.testkit.*
import munit.CatsEffectSuite

import java.nio.file.Files
import java.util.UUID

class FakeShipping(answers: Map[String, Either[PortFailure[ShippingError], ShippingRate]])
    extends ShippingApiLive:
  override def rate_!(zip: String, apiKey: String)(using
      ReadEffect
  ): Either[PortFailure[ShippingError], ShippingRate] =
    answers.getOrElse(zip, Left(PortFailure.NotSent(s"no canned answer for $zip")))

class ShippingRuntimeSpec extends CatsEffectSuite:
  val rt = ResourceFunFixture(
    for
      path <- IO(Files.createTempFile("marcel-test-", ".db")).toResource
      appOptions <- AppStartup.optionsIO(AppMain).toResource
      runtime <- Runtime.create(
        appOptions.copy(
          dbPath = path,
          secrets = Map(AppSecrets.shippingApiKey.name -> "test-key"),
          commandPorts = appOptions.commandPorts.map(_.copy(shippingApi =
            FakeShipping(
              Map(
                "12345" -> Right(ShippingRate(1234)),
                "00000" -> Left(PortFailure.Known(ShippingError.UnknownZip)),
                "99999" -> Left(PortFailure.Known(ShippingError.Other("zone_closed")))
              )
            )
          ))
        )
      )
    yield runtime
  )

  rt.test("FetchShippingRateCommand persists the quoted price"): runtime =>
    for
      ana <- RuntimeUsers.register(runtime, "ana@example.com")
      _ <- runtime.invoke(
        FetchShippingRateHandler,
        FetchShippingRateCommand(zip = "12345"),
        actor = Some(ana),
        clientReqId = ClientReqId(UUID.randomUUID().toString)
      )
      db <- runtime.currentDb
    yield
      val quote = db.as[Schema].expectOnly[Quote]
      assertEquals((quote.zip, quote.priceCents), ("12345", 1234))

  rt.test("an unknown ZIP is rejected with UNKNOWN_ZIP and saves no quote"): runtime =>
    for
      ana <- RuntimeUsers.register(runtime, "ana@example.com")
      outcome <- runtime
        .invoke(
          FetchShippingRateHandler,
          FetchShippingRateCommand(zip = "00000"),
          actor = Some(ana),
          clientReqId = ClientReqId(UUID.randomUUID().toString)
        )
        .attempt
      db <- runtime.currentDb
    yield
      outcome match
        case Left(rejected: CommandRejectedError) =>
          assertEquals(rejected.errors.map(_.code), List("UNKNOWN_ZIP"))
        case other => fail(s"expected the UNKNOWN_ZIP rejection, got $other")
      assertEquals(db.as[Schema].quotes.all, Nil)

  rt.test("an undocumented refusal shows the person the provider's code"): runtime =>
    for
      ana <- RuntimeUsers.register(runtime, "ana@example.com")
      outcome <- runtime
        .invoke(
          FetchShippingRateHandler,
          FetchShippingRateCommand(zip = "99999"),
          actor = Some(ana),
          clientReqId = ClientReqId(UUID.randomUUID().toString)
        )
        .attempt
    yield outcome match
      case Left(rejected: CommandRejectedError) =>
        assertEquals(
          rejected.errors.map(error => (error.code, error.message.args)),
          List(("SHIPPING_REFUSED", Map("code" -> Arg.Text("zone_closed"))))
        )
      case other => fail(s"expected the SHIPPING_REFUSED rejection, got $other")
```

This is a runtime test, not a scenario: the handler reads
`AppSecrets.shippingApiKey.value` before it reaches the port, a scenario starts
with no app secret bound, and `secrets = Map(...)` binds a dummy one.
`commandPorts.map(_.copy(shippingApi = FakeShipping(...)))` swaps the fake in when the
runtime is created. `RuntimeUsers.register` mints the user the command acts as
(`tests` skill, Layer 2).

## Don't do this

- **Don't call `HttpClient.send` directly from a handler.** Always go
  through the API's port (see `external-effect` for why).
- **Don't create a `HttpClient` per call.** The port keeps one shared
  client; reuse the singleton.
- **Don't import any http4s / cats-effect HTTP client.** The framework
  used to ship `HttpGet`/`HttpMutate` over http4s; both were removed
  in favor of this direct JDK approach.
- **Don't return `Future` from a port method.** JDK 11's `HttpClient`
  has both a sync `send` and an async `sendAsync` returning
  `CompletableFuture`. Use `send` (sync) — the runtime threads
  handlers on threads that may block, so blocking is fine and the macro
  rejects `Future`/`CompletableFuture` return types anyway (rule 3).

## When NOT to use this skill

- **Calling an LLM** — see the `llms` skill: a port around the framework's
  `marcel.llm.LlmClient`, never raw HTTP to the provider.
- **Vendor SDKs with their own client classes** (Stripe, Twilio, AWS).
  Add the dep via `app-deps.scala` and wrap the SDK's synchronous API
  in a port. The shape is identical to this one — see `external-effect`
  for the worked Files example.
- **Streaming responses** — `PortFailure.exchange` reads the full body
  into memory. For large or chunked responses use
  `BodyHandlers.ofByteArrayConsumer` / `ofInputStream`. Extend the port
  with a streaming method when the app needs one; it calls `client.send`
  itself and classifies as `exchange` does: a failure to connect is
  `NotSent`, any other failure `OutcomeUnknown`.

## Reminders

- **Reuse one `HttpClient`** per Live instance. The port handles it for
  you — don't add a second `HttpClient` field.
- **Set both timeouts**: `connectTimeout` on the client and `timeout`
  on each request. The request timeout caps the whole call.
- **Classify in the port, render in the handler.** The port turns each
  answer into `Right` or a `PortFailure[Err]`; the handler maps each
  case to the `Errors.foo` the person sees.
