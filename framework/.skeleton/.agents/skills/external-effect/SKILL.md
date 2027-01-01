---
name: "external-effect"
description: "Use whenever a handler needs to touch the outside world — call a third-party SDK (LLM, Stripe, AWS), make raw HTTP, read a local file, ask the clock, or generate randomness. Covers the canonical port pattern: trait + Live `derives Effect` + `_!`-suffixed IO methods + fake-by-extension, and how to register the port in `CommandPorts` (or the async-only `Ports`) so handlers reach it via `ports`. This is the entry skill for testability and replay determinism around external interactions."
---

# external-effect — the IO port pattern

Every external interaction a handler performs (third-party SDK call, raw
HTTP, file IO, clock, randomness, anything that touches the world
outside your event log) is modeled as an **effect port**. The port is a
narrow `trait` that the handler depends on, a `class FooLive extends
Foo derives Effect` that does the real thing, and a test fake that
extends `FooLive` and overrides only the IO method(s). Handlers call
the port via the `ports: CommandPorts` parameter — they never construct the
SDK client or call the network directly.

This pattern is the framework's testability story. Without it, the only
way to test a handler that calls an LLM (or pays Stripe, or reads disk)
is to either hit the real service in tests (slow, flaky, costs money)
or skip happy-path coverage entirely (silent gaps in the test suite).
With it, fakes are one-line overrides and every pure transformation
around the IO call gets full coverage for free.

## Shape: trait + Live + fake

The port declares its failures as `PortFailure[Err]` ("Known errors" below).
Here the Live class wraps the framework's `LlmClient`, whose `LlmError`
already names the provider's refusals (`llms` skill):

<!-- compile-check-skip: the llms skill declares ChatLlm -->
```scala
// jvm/effects/chatLlm.scala
package app

import marcel.core.Effect
import marcel.effects.{PortFailure, ReadEffect}
import marcel.llm.{LlmClient, LlmError, LlmTurn}

// === The narrow contract handlers depend on ===
trait ChatLlm:
  def complete_!(history: List[ChatMessage], userMsg: String)(using
      ReadEffect
  ): Either[PortFailure[LlmError], String]

// === The real impl. `derives Effect` runs the rule check at compile time. ===
class ChatLlmLive(llm: LlmClient) extends ChatLlm derives Effect:

  // --- pure helpers (final, no `_!`, fully testable on the Live instance) ---
  final def instructions: String = "You are concise."

  final def turns(history: List[ChatMessage]): List[LlmTurn] =
    history.map(message =>
      message.role match
        case ChatRole.User => LlmTurn.User(message.content)
        case ChatRole.Assistant => LlmTurn.Assistant(message.content)
    )

  // --- the IO leaf. ONE line of real network. ---
  def complete_!(history: List[ChatMessage], userMsg: String)(using
      ReadEffect
  ): Either[PortFailure[LlmError], String] =
    llm.complete(instructions, userMsg, turns(history))
```

The handler then calls it via `ports`, and tells the person what happened
with `LlmRejections.of`, the mapping from every failure to an app error that
the `llms` skill defines ("Map failures to app errors"):

<!-- compile-check: CI type-checks this block against the current framework (framework/scripts/check-skill-snippets.sh). Keep it compiling. -->
```scala
// shared/repositories/ChatMessageRepository.scala
/** Root aggregate: ChatMessage. */
object ChatMessageRepository:
  def history(using db: Db): List[ChatMessage] = db.chatMessages.all

// jvm/Handlers.scala
object SendChatMessageHandler extends Handler(SendChatMessageCommand):
  def handle(args: SendChatMessageCommand, actor: User, ports: CommandPorts)
      (using db: Db): Either[OperationError, List[EventDraft]] =
    ports.chatLlm.complete_!(ChatMessageRepository.history, args.content.trim) match
      case Right(reply) =>
        Right(List(
          ChatMessage.create(NewChatMessage(role = ChatRole.User, content = args.content.trim)).draft,
          ChatMessage.create(NewChatMessage(role = ChatRole.Assistant, content = reply)).draft
        ))
      case Left(failure) => Left(LlmRejections.of(failure))
```

The fake extends Live and overrides only the IO leaf. All pure helpers
run real. A test substitutes it by `.copy`-ing the registry:

<!-- compile-check -->
```scala
// test/RuntimeSpec.scala
import marcel.llm.{LlmClient, LlmModel}

object CannedChatLlm
    extends ChatLlmLive(LlmClient(LlmModel.OpenAi("gpt-6-luna"), AppSecrets.openAiKey)):
  override def complete_!(history: List[ChatMessage], userMsg: String)(using ReadEffect) =
    Right("behold the fizzing moon")

val cannedLlmOptions = AppStartup.optionsIO(AppMain).map(appOptions =>
  appOptions.copy(commandPorts = appOptions.commandPorts.map(_.copy(chatLlm = CannedChatLlm)))
)
```

That's the whole pattern: trait, Live with pure helpers + thin `_!`
leaves, fake by extension. One file per port (or a few related ones
grouped) under `jvm/effects/`.

## Effect capabilities: does it read or write?

Every public `_!` method takes exactly one **effect capability** as a
contextual parameter. The compiler uses it to keep each call out of the
contexts that must not make it:

<!-- compile-check -->
```scala
import marcel.effects.{IdempotentWriteEffect, NonIdempotentWriteEffect, ReadEffect, PortFailure}

case class StripeCustomer(id: String, email: String)
case class StripeCharge(id: String)

enum StripeError derives MarcelCodec:
  case CardDeclined
  case AmountTooSmall
  case Other(code: String)

trait Stripe:
  def getCustomer_!(id: String)(using ReadEffect): Either[PortFailure[StripeError], StripeCustomer]
  def setCustomerEmail_!(id: String, email: String)(using IdempotentWriteEffect): Either[PortFailure[StripeError], Unit]
  def charge_!(cents: Long)(using NonIdempotentWriteEffect): Either[PortFailure[StripeError], StripeCharge]
```

Two questions decide it:

1. **Does it read or write?** A read is a call whose only purpose is its
   answer and that stays harmless when the evaluation that made it is
   discarded: a GET, a search, a query sent by POST, an LLM completion.
   Every call that changes the outside world is a write, a record created
   under a fresh UUID key included. Classify by what the call does, not by
   its HTTP verb: a one-time-token redeem sent as a GET is a write.
2. **May the call happen twice?** A read may, whatever it costs: **yes →
   `(using ReadEffect)`.** A read too costly to repeat on a command re-run
   (an LLM call) keeps `ReadEffect` and runs from a tracked effect (`llms`
   skill).
   Setting a value, an upsert, a delete by key: running it twice leaves
   what running it once leaves. **Yes → `(using IdempotentWriteEffect)`.**
   A write that must not repeat (money, messages, creating provider
   records): **No → `(using NonIdempotentWriteEffect)`**, which
   means "this call must not happen twice"; the method runs only from a
   tracked effect, which guards the call. Mirroring state
   into another system (keeping a CRM contact or a calendar entry in step
   with a row) takes `(using ConvergentWriteEffect)` instead, from a
   `LatestJobHandler` (`scheduling` skill). A write that may repeat can
   still land after a newer one, when its failed attempt retries. When the
   last value set must win, use the latest job: every attempt reads the
   current state, and `sourceVersion` lets the destination reject an older
   one.

Who holds what (holding a write also grants a read, and holding a
non-idempotent write also grants an idempotent one):

| Context | Holds |
| --- | --- |
| command, server query, webhook, data migration | `ReadEffect` |
| event handler, job handler (crons, temporal rules and scheduled emissions reach app code through them) | `IdempotentWriteEffect` |
| tracked effect handler | `NonIdempotentWriteEffect` |
| `LatestJobHandler.execute` | `ConvergentWriteEffect` |

**A command reads, decides and emits.** It can be evaluated and never
commit: it re-runs after a conflicting commit, its own later checks can
reject it, the writer validates its batch after it returns, and the process
can crash before the commit. A write made during such an evaluation has no
committed fact behind it, and idempotency does not help: it makes retrying
safe, not giving up. So the outside world changes only as a consequence of
a committed fact. The command emits an event whose handler makes an
idempotent write (`app-events`), or an `EffectRequested` whose effect
handler makes a non-idempotent one (`tracked-effect`), marked
`.awaited(timeout)` when the response must wait for its result. An app
user's file is a declared upload, `StoredFileRef.upload` (`app-assets`).

A tracked effect in `ProviderIdempotent` mode still calls a
`NonIdempotentWriteEffect` method: the call itself must not repeat, and the
stable key Marcel sends is what makes the provider deduplicate a retry.

The tracked intent may use its token for at most one unsafe call through
its supplied registered-port value per attempt; a second registered call is
blocked before reaching the provider, and the attempt follows the first
call's recorded answer under the normal settlement rules (an unknown outcome
parks or retries by delivery mode, a key conflict parks). It parks with
`MultipleUnsafeCalls` when the second call made that answer unrecordable. Keep a real atomic remote transaction
behind one port method, or split independent mutations into separate
tracked intents. Delivery is at-least-once across crashes, so a stable key
is effective only when the destination honors idempotency; otherwise the
integration needs reconciliation.

The operation fence applies to the concrete `Ports` case-class registry handed to a handler.
Marcel is not a JVM sandbox: global Live singletons, separately captured raw ports/SDK clients, and
direct HTTP/disk/network calls bypass that boundary and are unsupported in handlers. Always call IO
through the supplied `ports` parameter. Non-case registry types fail app compilation (`Unit`
is reserved for effect-less apps) rather than silently receiving a no-op wrapper.
`marcel app verify` checks command, webhook, event, job, and effect callbacks and workspace helpers
with statically known implementations. Pass `ports`, `ports.port`, or an immutable alias to a helper
so the gate can verify the receiver of each `_!` call. It rejects recognized async hops and direct
IO. Dynamic dispatch, opaque function values, unknown SDKs, reflection, and retained values can
escape inspection. Server queries keep their documented external-read contract.
Provider calls must be initiated synchronously on the handler thread. Do not move the wrapped call
itself into `Future { ports.port.call_!(...) }` or another executor: the attempt scope is
thread-local. A port may await a Future-returning SDK internally, as long as the
port method is invoked on the handler thread and returns its synchronous `Either` there.
The guard counts one public port API call as one logical provider operation; it cannot inspect SDK
or network mutations inside the Live method body. An unsafe `_!` implementation must perform one
mutation or one genuinely atomic provider transaction, never fan out into independent mutations.
Its exact return shape is `Either[PortFailure[Err], A]` (compile-time enforced, rule 9 below). Do
not return `Either[String, A]` or a bare value: the registered wrapper must record provider
success, not-sent, unknown outcome or key conflict before handler code can classify its local
outcome. In the handler, return that failure as is.

One port per vendor: mixed methods on one trait are fine, each declaring
its own capability.

A spec holds `ReadEffect` so that `validate` can read its `clock`. Other pure
code (projections, shared helpers) holds NO capability: calling any port there,
even directly via the Live singleton, is a compile error. Unsafe effects happen only in
tracked effect handlers.

In tests under `test/`, import the grants:
`import marcel.effects.TestOnlyEffectCapabilities.given`.
Never import them in `shared/`, `jvm/`, or `js/`: the production build rejects that symbol.
App sources also may not declare the framework-owned `marcel` package to reach package-private
grants. The grants are testing ergonomics, not a production capability or security boundary —
capabilities steer code and catch mistakes, not hostile bytecode/reflection.

## Known errors: the provider's "no"

A provider that refuses (a declined card, an amount below its minimum, an
address it cannot ship to) has answered. The person waiting must learn what
happened and what to do next, not "failed". Design that answer with the
port, before its Live class:

1. **Read the provider's error reference**: its error-codes page, or the
   4xx table of each endpoint the port calls. List every refusal the
   operation can return.
2. **Declare the port's `Err`**: a closed enum with `derives MarcelCodec`,
   in `shared/` (the effect type and the views that name it live there).
   Give a case to each refusal the app treats differently, plus a
   mandatory `Other(code: String)` that keeps the provider's own code for
   the rest. For each case decide **who can resolve it**: the app user (fix
   the input, use another card), an app admin (bind a secret, change a
   price), or nobody in the app (`Other`: support reads the code).
   `StripeError` above is the shape: the app user resolves `CardDeclined`
   with another card, an app admin resolves `AmountTooSmall` by changing
   the price, and support reads `Other`'s code. That decision becomes the
   domain state, the Copy and the next action at the last hop
   (`tracked-effect`, "The last hop").
3. **Return a refusal as `Left(PortFailure.Known(error))`, never inside
   `Right`.** `Right` is the happy path only. The effect worker records a
   `Right` as the provider's success, so a `Right(Declined)` settles
   `Sent`, `onTerminalFailure` never runs, and the refusal never reaches
   the person. `Known` promises that nothing took effect; an answer that
   cannot promise it is `OutcomeUnknown`: a 5xx, a timeout, or a 2xx whose
   body the port cannot read.

Only a port whose destination never refuses (local disk, as `Files` below)
declares `PortFailure[Nothing]`. A provider whose reference documents any
refusal gets an `Err`, with at least `Other(code)`. An HTTP port classifies
each answer with `PortFailure.exchange` and `PortFailure.fromHttp`
(`http-request` skill). An SDK port classifies the SDK's error in one pure
function, unit-tested case by case, such as this one for an SDK that reports
a refusal code:

<!-- compile-check -->
```scala
// jvm/effects/stripe.scala
object StripeRefusals:
  def fromCode(code: String): StripeError = code match
    case "card_declined" => StripeError.CardDeclined
    case "amount_too_small" => StripeError.AmountTooSmall
    case other => StripeError.Other(other)
```

## Failures of reads and idempotent writes

When a `ReadEffect` or `IdempotentWriteEffect` method returns a
`Left(failure: PortFailure[Err])`, map it into the failure type of the
handler that makes the call:

- command handler (reads only): an `OperationError`, as
  `SendChatMessageHandler` does above;
- event or job handler: `JobError.Retryable`, which the worker retries under
  the handler's `retryPolicy`;
- tracked effect `execute`: return the `PortFailure` as is before the effect's
  provider write; the worker retries it like `NotSent`, an `OutcomeUnknown`
  included, since nothing unsafe ran (`tracked-effect`, "Which `PortFailure`
  does a port return?").

Over raw HTTP the port classifies each status itself (`PortFailure.fromHttp`,
`http-request` skill), so `Right` carries only a parsed provider answer.

<!-- compile-check -->
```scala
import marcel.events.EventCtx
import marcel.jobs.JobError

case class CatalogDigestRequested(term: NonEmptyString) extends AppEvent derives MarcelCodec
given AppEventMeta[CatalogDigestRequested] = AppEvent.derived[CatalogDigestRequested]

class CatalogDigestHandler extends DomainEventHandler[CatalogDigestRequested]("catalog-digest"):
  override def systemWriteScope = AsyncWriteScope.ofEntities(MarcelEntity.of[ChatMessage].name)

  def handle(event: CatalogDigestRequested, ctx: EventCtx, ports: Ports)(using
      db: Db,
      cap: IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]] =
    ports.catalog.search_!(event.term)
      .left.map(failure => JobError.Retryable(failure.toString))
      .map(rows =>
        val names = rows.map(_.name).mkString(", ")
        List(ChatMessage.create(NewChatMessage(role = ChatRole.Assistant, content = names)).draft)
      )
```

Give each item its own event or job, so each one retries and settles on its
own. When one unit must check several items, compute one
`Either[PortFailure[Nothing], Answer]` per item: the `Left` is a failed call, and `Answer` is
the parsed provider answer, including one that settles nothing yet
(`StillOpen`). If any item's call failed, return `JobError.Retryable`: the retry
re-checks every item, which is harmless because the calls are reads, and
`Retryable` carries no events, so nothing is written. Return `Right` with
outcomes for only the answered items when a recurring sweep (`AppCron`)
re-checks the unsettled ones.

## serializationKey: things that must not interleave share a key

Command handlers run concurrently and may re-run on conflict, port calls
included (`reactive-logic` skill, "Command handlers may run more than once"). When
commands contend on one hot aggregate and queueing beats re-running,
declare a `serializationKey` on the spec:

<!-- compile-check -->
```scala
case class CheckoutCartCommand(cartId: String) derives MarcelCodec

object CheckoutCartCommand extends Authed[CheckoutCartCommand]:
  def access = AccessRule.authenticated[Schema, CheckoutCartCommand]
  def validate(args: CheckoutCartCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: CheckoutCartCommand, db: Db) = Nil

  override def serializationKey(args: CheckoutCartCommand): Option[String] =
    Some(s"cart:${args.cartId}")
```

Invocations whose args derive the SAME key execute strictly one at a
time, FIFO, handler body included — no interleaving, no re-runs against
each other. Different keys (and the default `None`) stay fully parallel.
The key is derived from args and acquired once, up front, before the
handler runs — there is no nesting, so keyed commands cannot deadlock.

Keep keys NARROW (`cart:<id>`, not `cart`): a key serializes everything
that shares it, so a too-broad key queues a 30-second LLM call behind
another.

A command's key orders its evaluations only, not the handlers that make
the writes it emits. An external read-modify-write (read the stock, then
decrement it) is one tracked effect that makes both calls, since a
decrement must not repeat. The worker runs one job at a time per group:
the first reference the event or effect request carries, counting
`Option` and `List` reference fields, in declaration order, or one shared
group when it carries none. Declare the contended resource as a plain
`RefTo` field before every other reference-bearing field.

## The rules (enforced by `derives Effect`)

The macro checks the Live class at compile time and rejects with a
multi-line error message naming the rule violated, the offending method,
and a concrete fix. The rules:

1. **Methods ending in `_!` are non-final.** Fakes need to override
   them. A `final _!` makes the effect untestable.
2. **Methods NOT ending in `_!` are `final`.** They're pure helpers,
   not part of the substitution surface. Fakes inherit them.
3. **No method returns an async wrapper** (`Future`, `IO`, `Task`, ZIO,
   etc.). If a library returns `Future`, `Await.result(f, timeout)`
   inline in the `_!` body and return a synchronous `Either`. Never
   propagate async upward — it defeats both replay determinism and the
   fake-substitution story.
4. **At least one `_!` method is overridable** (public or `protected`).
   `private` `_!` helpers are allowed for decomposition (small leaf
   calls composed by a public `_!`); the contract surface that fakes
   replace must be visible to subclasses.
5. **No `var`** at the effect level. Mutable state breaks replay
   determinism and fake substitutability. If state must persist, model
   it as an entity and emit events. If state is scoped to a single
   `_!` call, use a local `val`.
6. **Pure (final) methods don't transitively call `_!`** — direct call,
   call via `this.foo_!()`, call inside a lambda (`xs.map(x =>
   proc_!(x))`), or call to an inherited `_!` method. The `_!` suffix
   propagates upward: if you call IO, your name carries `_!`.
   **Enforced by the typechecker via rule 8**: every `_!` needs a
   capability given, pure methods can't declare one, so a pure→`_!`
   call fails with "no given instance of ReadEffect". If you hit
   that error in a helper, the fix is the rename — your helper does IO,
   so its name carries `_!` (and the capability clause).
7. **`_!` suffix is well-formed**: exactly one `_!` at the end. No
   `__!`, no `_!_`, no mid-name `_!`.
8. **Every `_!` declares its effect discipline — public AND private**:
   exactly one of `(using ReadEffect)`, `(using IdempotentWriteEffect)`,
   `(using NonIdempotentWriteEffect)` or `(using ConvergentWriteEffect)` as a
   contextual parameter (see the capabilities section above). For private decomposition leaves the capability
   flows from the public `_!` caller's clause — just repeat the
   `using`. Conversely, a non-`_!` method must NOT declare a
   capability; that would let a pure-named method call IO.
9. **A `_!` method that can fail returns `Either[PortFailure[Err], A]`**,
   and every `NonIdempotentWriteEffect` method returns one. `Err` is a closed
   enum the port declares with `derives MarcelCodec`, or `Nothing` when
   the port has no known errors; a `String`, a primitive or raw JSON is
   refused. So is a result narrower than `Either` (a `Left[...]` or
   `Right[...]`, declared or inferred from the body): declare it as
   `Either[PortFailure[Err], A]`.

## Magreza: the leaf rule

**The `_!` method body should ideally be one line — the chained
external call.** Everything around it (build the config / payload,
parse the response, validate, format, map library errors to your
domain `OperationError`) goes into separate **pure, final** methods that
the macro forbids from being faked.

Why: every line you push out of `_!` into a `final` helper is a line
that gets fully exercised in the runtime test (via the real Live
implementation around the faked leaf). The narrower the IO surface,
the better the actual coverage of the orchestration logic.

If your `_!` ends up with 8 lines of preparation and 1 line of network
call, refactor: lift `buildPayload`, `parseResponse`, `mapError` etc.
out. For reads and idempotent writes, distinct external calls may be split into narrow
`_!` leaves and composed deliberately. A `NonIdempotentWriteEffect` public method
must not hide multiple independent provider mutations: use one genuinely
atomic remote transaction or split the work into separate tracked intents.

## Registering the port in `CommandPorts`

A sync port a command handler calls directly is just a field on the
app's `CommandPorts` case class (async-only ports like `EmailSender`
go on `Ports` instead — see `CommandPorts.scala` / `Ports.scala`):

<!-- compile-check-skip: the fixture declares the app's one CommandPorts -->
```scala
// jvm/CommandPorts.scala
case class CommandPorts(
    fileStorage: FileStorage = FileStorage.fromEnv(),
    clock: Clock = SystemClock,
    chatLlm: ChatLlm = ChatLlmLive(LlmClient(LlmModel.OpenAi("gpt-6-luna"), AppSecrets.openAiKey))
)
```

The skeleton's `AppMain` already exposes the default instance as
`override val commandPorts: CommandPorts = CommandPorts()`.

Registration is also where the port gets validated: `MarcelApp`
summons an `EffectRegistry` over each ports case class at the
`AppMain` declaration, running these rules against every field's
trait. A sloppy port — missing `_!` suffix, async return, no
capability clause — fails the app compile even if you forgot
`derives Effect` on the Live class. Field types must be ports (the
trait, not the Live); config values belong in port constructors, not
as registry fields.

**A ports registry holds side-effecting ports and nothing else**,
and the compiler enforces it: every field's declared type must expose
at least one public `_!` method, or the app does not compile. A
bang-less field is one of two mistakes, and they have opposite fixes.
If it is **pure** — a config value, a formatter, a lookup table — it is
not an effect: pass it where it is used, or make it a constructor
parameter of the port that needs it. If it is **effectful but does not
carry the convention** — a third-party client you don't control, an
`OpenAIClient` parked straight in the registry — that is the dangerous
one: it reaches the network while looking pure to every check the
framework has, so it takes no trace and no fake, and a scenario
run would call the real service without ever demanding one. Wrap it in
a port trait of your own and register the trait.

Both registry types must be **non-generic case classes** (`Unit` only for an effect-less app).
Marcel reconstructs them with wrappers: `CommandPorts` traces registered calls and gives each
command evaluation the command's clock and random draws; `Ports` also fences unsafe tracked calls.
A trait, singleton, generic applied case class, or other registry shape fails compilation rather
than silently receiving a no-op wrapper.

These are registered-port boundaries, not JVM sandboxes. In a command handler, a global Live
singleton, captured raw port/SDK client, or direct HTTP/disk/network call bypasses the registry:
it runs again on every stale optimistic evaluation like a registered call, but leaves no trace. In an
async handler, the same bypass is invisible to the one-operation fence. Always perform IO through
the supplied `ports` value; arbitrary bypassed IO has no Marcel serializability/delivery guarantee.

After a framework upgrade, if a `_!` body fails with
`value idempotencyKey is not a member of object marcel.effects.EffectCall`,
or a `CommandPorts` method declared `ReadEffect` charges, sends or creates
something: a method that holds a write capability names it and reads
`write.idempotencyKey`; for a `CommandPorts` method, follow
`UPGRADING-COMMAND-PORT-KEYS.md` beside this skill.

After a framework upgrade, if `IdempotentEffect`, `AtMostOnceEffect` or
`ConvergentEffect` no longer compiles, a call fails with "this call writes",
or an event handler, `OnTransition` reaction or job handler that takes
`ReadEffect` no longer implements its base class, follow
`UPGRADING-WRITE-CAPABILITIES.md` beside this skill.

`CommandPorts` is a case class, so a test substitutes fakes with `.copy`
(the `cannedLlmOptions` example above): pass real `clock` + fake `chatLlm`,
or vice versa.

## Ports and the simulator: fakes are installed, not optional

A registry field typed as a port trait IS a **port** — the framework's
name for one substitutable external destination. A scenario run rebuilds
both registries with a fake per port before the app boots, and **refuses
to start** when a port has none, naming it:

<!-- compile-check-skip: the fixture declares the app's one AppPorts with this shape -->
```scala
// test/AppPorts.scala — TEST scope, never annotated
object AppPorts:
  val fakes = PortFakes.forApp(AppMain.ports).withPort[WhatsApp](FakeWhatsApp())

// every scenario
Scenario.of(AppMain, AppPorts.fakes)
```

`withPort[P]` names the port TRAIT — the field's declared type — never
the Live class or the fake's own type. The fake's OWN type is inferred
and remembered, which is what makes `world.ports.whatsApp` typed as
`FakeWhatsApp` inside an `.expect`. The framework's own ports need no
entry: the simulator puts its movable clock over `Clock`, a seeded
`Random`, a `FakeEmailSender` over `EmailSender`, and an
`InMemoryFileStorage` over `FileStorage`. `Clock` is the one port a
scenario must NOT bind a fake for — the simulator owns it, and time moves
only through `.advance(...)` / `.advanceTo(...)`; a `.withPort[Clock](...)`
is refused before the run starts.

The refusal is the point. An effect handler writes rows and calls its
destination in the same body, so running it against a Live adapter
either sends for real or dies on an unbound secret and loses the
handler's writes with it. With a fake installed, the real handler runs,
the DB writes land, and nothing reaches the network.

What a scenario may assert about a send (it EXECUTED, and what it wrote
to the DB) and what belongs in a direct handler unit test instead (what
the message says): the `tests` skill.

## Worked example — `Files` port (the canonical small case)

The simplest non-trivial port: read UTF-8 files from local disk. A
command never writes a file; an app user's upload goes through
`StoredFileRef.upload` (the `app-assets` skill). Mirrors the shape
exactly:

<!-- compile-check -->
```scala
// jvm/effects/files.scala
package app

import marcel.core.Effect
import marcel.effects.{ReadEffect, PortFailure}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files as JFiles, Path, Paths}

trait Files:
  def readUtf8_!(path: String)(using ReadEffect): Either[PortFailure[Nothing], String]

class FilesLive extends Files derives Effect:
  final def normalizePath(p: String): Path = Paths.get(p.trim.stripPrefix("./")).toAbsolutePath
  final def parseError(t: Throwable): String = s"${t.getClass.getSimpleName}: ${t.getMessage}"

  def readUtf8_!(path: String)(using ReadEffect): Either[PortFailure[Nothing], String] =
    try Right(JFiles.readString(normalizePath(path), StandardCharsets.UTF_8))
    catch case t: Throwable => Left(PortFailure.OutcomeUnknown(parseError(t)))

object FilesLive extends FilesLive
```

Class + companion object: the class is what `derives Effect` checks
(macro runs on a class, not a bare object); the companion exposes the
singleton apps wire into `CommandPorts`. Fake in tests:

<!-- compile-check -->
```scala
class FakeFiles(canned: Map[String, String]) extends FilesLive:
  override def readUtf8_!(path: String)(using ReadEffect): Either[PortFailure[Nothing], String] =
    canned.get(path).toRight(PortFailure.NotSent(s"not found: $path"))
```

The fake's `normalizePath` and `parseError` come from `FilesLive` —
inherited, `final`, untouched by the test. Adding a path-injection bug
to `normalizePath` would be caught by both the real-Live spec AND every
test that uses `FakeFiles` (because the fake delegates through it).

## Testing

A port's `_!` is executed by the app's **scenario tests**
(`test/ScenarioSpec.scala`): a scenario installs a fake for every declared
port, runs the use case end to end, and asserts the effects it requested and
the rows it wrote. That is the port's end-to-end coverage. Two further test
files carry what a scenario does not reach:

1. **`test/effects/FooLiveSpec.scala`** — unit tests for every non-`_!`
   method (the pure helpers), called directly on the `Live` singleton or
   the pure object that holds them (`StripeRefusals`), including one
   assertion per `Err` case of the function that reads the provider's
   refusals. No fakes needed; these methods are pure.

   <!-- compile-check -->
   ```scala
   // test/effects/FilesLiveSpec.scala
   package app

   import munit.FunSuite

   class FilesLiveSpec extends FunSuite:
     test("normalizePath strips ./ and resolves to absolute"):
       val p = FilesLive.normalizePath("./foo.txt")
       assert(p.isAbsolute && p.toString.endsWith("/foo.txt"))
     test("parseError formats class name and message"):
       val msg = FilesLive.parseError(new RuntimeException("oops"))
       assertEquals(msg, "RuntimeException: oops")
   ```

2. **`test/ImportRuntimeSpec.scala`** — one command's own behavior, when THAT
   is the whole question (a persistence detail a scenario does not read).
   The fake substitutes the leaf when the runtime is created; the rest of the
   orchestration (which uses the pure helpers from Live) runs real.
   `RuntimeUsers.register` mints the user the command acts as (`tests` skill,
   Layer 2).

   <!-- compile-check -->
   ```scala
   // test/ImportRuntimeSpec.scala
   package app

   import cats.effect.IO
   import marcel.boot.*
   import marcel.core.*
   import marcel.runtime.*
   import munit.CatsEffectSuite

   import java.nio.file.Files as JFiles
   import java.util.UUID

   class ImportRuntimeSpec extends CatsEffectSuite:
     val rt = ResourceFunFixture(
       for
         path <- IO(JFiles.createTempFile("marcel-test-", ".db")).toResource
         appOptions <- AppStartup.optionsIO(AppMain).toResource
         runtime <- Runtime.create(
           appOptions.copy(
             dbPath = path,
             commandPorts = appOptions.commandPorts.map(
               _.copy(files = FakeFiles(Map("./data.csv" -> "a\nb\nc")))
             )
           )
         )
       yield runtime
     )

     rt.test("ImportFromFileCommand persists rows from the file content"): runtime =>
       for
         ana <- RuntimeUsers.register(runtime, "ana@example.com")
         _ <- runtime.invoke(
           ImportFromFileHandler,
           ImportFromFileCommand("./data.csv"),
           actor = Some(ana),
           clientReqId = ClientReqId(UUID.randomUUID().toString)
         )
         db <- runtime.currentDb
       yield
         val rows = db.as[Schema].rows.all
         assertEquals(rows.map(_.text).sorted, List("a", "b", "c"))
   ```

Each known error the app maps to its own state, Copy or rejection also
gets a test that hands it to the code that maps it (`tests` skill, "Known
errors").

**Don't write a unit test for `_!`.** It's the network/disk leaf; the
only useful test for it would either hit the real service (slow,
flaky) or assert that you called the SDK with specific args (testing
the mock, not the code). The `_!` is exercised end-to-end by the app's
scenario tests, through the fake the scenario installs for its port — and,
where one command's behavior is the whole question, by a runtime test.

## Built-in ports (Clock, Random)

The framework ships `marcel.effects.{Clock, Random}` with Live impls
(`SystemClock`, `SecureRandomPort`) and test helpers (`FrozenClock(at)`,
`SeededRandom(seed)`). When you need non-deterministic time or
randomness in a handler, add the port to `CommandPorts` and call it via
`ports`. See the `clock-and-random` skill for usage and substitution
patterns.

The skeleton's `CommandPorts` and `Ports` already wire `clock` and
`fileStorage` (`marcel.effects.FileStorage`), which reads the files the app
stores and builds their URLs. A handler stores an app user's upload with
`StoredFileRef.upload` (the `app-assets` skill). `EmailSender` is async-only and goes on `Ports`
(`email-sender` skill). Raw HTTP is an app port: the `http-request` skill
has it, same `external-effect` shape plus the JDK client glue.

## Effect tracing (automatic)

Every public `_!` call made from a command handler is traced by the
framework: a per-call `effect.call` log line (duration + outcome), and
one record per command evaluation, rejected ones included, carrying each
call's args and result as best-effort JSON. The running app serves these
records to a signed-in `marcel:admin` at `GET /__marcel/admin/effect-traces`.
They live on the app's local disk only, so a host that discards the disk
starts with none after a restart.
You get this for free — no registration, no code.
Two things worth knowing:

- **Type registry fields as the port trait** (`chatLlm: ChatLlm =
  ChatLlmLive`), never as a concrete class with constructor params —
  the tracing wrapper subclasses the declared field type and fails
  compile otherwise.
- **The idempotency key is on the write capability.** Name it and read
  `idempotencyKey` in the `_!` body:
  `def charge_!(cents: Long)(using write: NonIdempotentWriteEffect)` then
  `write.idempotencyKey`. It is the retry-stable key of the running event
  handler or job, or a `ProviderIdempotent` tracked effect's provider key
  (`None` under `AtMostOnce`). Pass it to destinations that honor idempotency
  keys (e.g. Stripe's `Idempotency-Key` header). `ReadEffect` carries no key,
  so a command's calls have none.

## Don't do this

- **Don't construct the SDK / open the file / call the network
  directly in `handle`.** Always go through a port. Inline IO is
  un-fakeable; the whole point of this skill is to make that mistake
  impossible to ship.
- **Don't propagate `Future` / `IO` / `Task` upward.** If a lib returns
  `Future`, `Await.result(f, timeout)` inside the `_!` body and return
  `Either`. Async return types fail rule 3 of the macro check.
- **Don't `derives Effect` on a `case class` with constructor params.**
  The macro is meant for the Live class. Configurable state (API key,
  base URL, model name) is fine as constructor params; data fields
  belong on entities.
- **Don't put the trait + Live in `shared/`.** Effect ports are
  JVM-only (they touch JDK APIs, SDK clients). `shared/` is for pure
  cross-platform types.
- **Don't keep mutable state (`var`) in the port.** Persistent state
  belongs in the event log. Per-call state belongs in a local val.
- **Don't reach into the port's internals from the handler.** Handlers
  see the trait, not the Live class. If the trait is missing a method
  the handler needs, add it to the trait (and implement it in Live)
  rather than casting / pattern-matching.

## When NOT to use this skill

- **Pure transformations** (parse a string, format JSON, derive a
  ref) — no external interaction, no port. Just a `final def` or a
  helper object in `shared/` or `jvm/`.
- **Reading the typed db** (`db.view[User].find(...)`) — `db` is already
  injected as a contextual parameter. Not an external effect.
- **Emitting events** — that's the handler's return value, not an
  effect.

If unsure, the test is "does this call need a fake to be testable
without network / disk / clock?" If yes → port. If no → just a function.
