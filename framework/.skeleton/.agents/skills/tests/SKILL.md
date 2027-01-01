---
name: "tests"
description: "Use when adding or modifying tests, when finishing the implementation of any use case, or when a scenario or unit test fails and you have to read the compile error. Covers the six test layers, the scenario DSL and its port fakes, and where each assertion belongs."
---

# tests

Every implemented use case must have tests. Producing code without
tests is incomplete.

Two questions, two kinds of test:

- **"does the use case work?"** — a **scenario test** (Layer 0). It runs the
  whole app: the real command pipeline, the real writer, the real projection,
  the real jobs and effects, on a clock the test moves. This is what proves a
  use case, and it is the test that matters most.
- **"is this piece right?"** — a **unit test** (Layers 1-5). Validation rules,
  optimistic hints, page updates, the pure helpers around a port's `_!`, and
  the specific reasons a rule rejects an operation.

The test files are seeded by the framework skeleton with a starter placeholder
and a comment block showing the canonical pattern. **Read the comments at the
top of `test/ScenarioSpec.scala`, `test/CommandsSpec.scala`,
`test/RuntimeSpec.scala`, and `test-js/HomePageSpec.scala`** before writing —
they ARE the templates.

## How to run

`marcel build` runs every test, with the other checks, and prints only what
failed. Run it when the work is ready, not after each edit. Page tests need Node:
without it, the build skips them and says so.

To repeat one platform's tests while you fix a failure, from the app workspace:

```bash
marcel scala-cli test . --platform jvm
marcel scala-cli test . --platform scala-js
```

Run that way, page tests that render UI components need the framework's UI
runtime preloaded in Node. A platform may supply it. Otherwise preload the SDK's:

```bash
NODE_OPTIONS="--require=\"$(dirname "$(command -v marcel)")/framework/jvm/resources/marcel-ui/runtime.js\"" \
  marcel scala-cli test . --platform scala-js
```

(`test` compiles first internally — don't run standalone `compile`
before `test`, you'll wait through the same compile twice.)

⚠️ **Never finish with a red test.** `marcel build` must pass before the work is
done. If a test still fails after your best effort, or the page tests could not
run, say so explicitly instead of implying success.

## Layer 0 — Scenario tests (`test/ScenarioSpec.scala`)

`MarcelSimulator` boots a real, throwaway, in-process instance of THIS app and
drives it through a scenario. Everything the app decides is the real thing —
args validation, the access rule, `validate`, the handler, the writer's policies
and invariants, the projection, the temporal rules, the crons, the effect
worker. Only three things are replaced: the event log (a temp file), the job
schedule (the scenario fires jobs by hand), and every **port** (a fake).

A scenario is inert data — a value you build and then run. Declare it as a
`private def`, never a `private val`: an `.expect` closure calls the suite's own
`assertEquals`, and `-Wsafe-init` refuses that capture from a field initializer.

<!-- compile-check -->
```scala
// test/ChatScenarioSpec.scala
package app

import marcel.simulator.*
import munit.CatsEffectSuite

import java.time.Instant
import scala.concurrent.duration.DurationInt

class ChatScenarioSpec extends CatsEffectSuite:

  private val t0: Instant = Instant.parse("2026-01-01T09:00:00Z")

  private def conversation = Scenario
    .of(AppMain, AppPorts.fakes)
    .startingAt(t0)
    .register("ana@example.com", as = "ana")
    .command("ana", StartChatThreadCommand("Support"), creates = "thread".as[ChatThread])
    .command(
      "ana",
      SendChatMessageCommand(ref("thread"), "how do I cancel?"),
      creates = "messages".asAllOf[ChatMessage]
    )
    .advance(1.hour)
    .fireDue()      // run whatever the clock just made due (timers, crons)
    .drainEffects() // deliver the tracked effects already requested
    .expect("the thread keeps the title it was opened with")(world =>
      assertEquals(world.entityFor("thread").title, "Support")
    )

  test("a question in a thread is stored with the assistant's answer"):
    conversation.run().map { trace =>
      assertEquals(trace.rejections, Nil)
      assertEquals(trace.createdRefs[ChatMessage].size, 2)
    }
```

### The steps

| Step | What it does |
|---|---|
| `Scenario.of(AppMain, AppPorts.fakes)` | binds the scenario to THIS app: its schema, its ports, and the fakes `test/AppPorts.scala` declares for them |
| `.startingAt(instant)` | the scenario's clock starts here (omitted: `Scenario.DefaultStart`) |
| `.withPort[P](fake)` | replaces the fake bound for one port, over the app-level one |
| `.register("a@b.com", as = "ana")` | mints an app user and binds `"ana"` to it — the fixture primitive for an actor |
| `.command(actor, Args(...))` | runs a command that must succeed; `actor` is `Anonymous` or a name that ACTS |
| `.command(actor, Args(...), creates = "x".as[E])` | the same, binding the ONE `E` the command creates to `"x"` |
| `.command(actor, Args(...), creates = "xs".asAllOf[E])` | binds ALL the `E` rows it creates (any number, including none) |
| `.commandExpecting(actor, Args(...), expecting = ExpectedOutcome.RejectedWith("CODE"))` | a refusal that is the point of the test — exactly one error, carrying that code |
| `.query(actor, QueryArgs(...), as = "name")` | runs a server query as `actor` and binds its decoded result to `"name"` |
| `.queryExpecting(actor, QueryArgs(...), expecting = …)` | a query refusal that is the point — binds nothing |
| `.queryWith(actor, as = "name")(world => QueryArgs(...))` / `.queryWithExpecting(actor, expecting = …)(…)` | the same, with args the APP computed |
| `.watch(actor, Spec, Args(...), as = "name")` | reads a live query's current result as `actor` and binds it to `"name"` |
| `.watchExpecting(actor, Spec, Args(...), ExpectedOutcome.Rejected)` | checks that the app denies this actor access to the live query |
| `world.value("name")` | inside an `.expect`: what a name is bound to — a ref from `creates`/`register`, a query's result, a captured value |
| `.capture("name")(world => …)` | binds a value read off the world AT THIS POINT, for a later step to compare against |
| `.commandWith(actor)(world => Args(...))` | a command whose payload is built WHEN THE STEP RUNS, from what the app computed by then (see below) |
| `.commandWithExpecting(actor, expecting = …)(world => Args(...))` | the same, for a refusal that is the point |
| `ref("x")` | inside a command payload: the ref an earlier step bound to `"x"` |
| `.advance(2.hours)` | moves the clock forward (never backwards) |
| `.advanceTo(instant)` | moves the clock TO a named instant; a backwards target is refused |
| `.fireDue()` / `.fireDue(creates = …)` | runs every job time has made due, to quiescence |
| `.drainEffects()` / `.drainEffects(creates = …)` | runs only the pending effect deliveries |
| `.expect("label")(world => …)` | asserts against the rows as they read at that point |
| `world.db` | inside an `.expect`: the whole projection as the app's own `Db` — the read for rows no name is bound to |
| `world.ports.<port>` | inside an `.expect`: the FAKE this run used, typed as the fake (`world.ports.emailSender.sent`) |
| `world.viewedBy(actor)` | inside an `.expect`: the same rows as ONE viewer may read them, through the app's read routes and `AppReadPolicy` |
| `.pipe(fragment)` | composes a reusable piece of scenario (see below) |

`fireDue` answers "time passed — what fired?"; `drainEffects` answers "did the
effects this scenario already requested deliver?". A step that fails —
an unexpected rejection, a job that failed, an `expect` that did not hold, a
`creates` that bound nothing — fails the whole run with the step named.

Names are checked **at compile time**: `ref("thred")`, an actor that was never
registered, a name bound twice, a `ref` of the wrong entity type are all compile
errors, not runtime surprises.

Only two steps make a name ACT: `.register(..., as = "ana")` and a command's
`creates = "ana".as[User]`. A `RefTo[User]` that a `.capture` or a
`.query(..., as = ...)` bound is a value — `world.value` and `ref(...)` read it,
`.command("ana", ...)` and `world.viewedBy("ana")` do not compile for it.

### `commandWith` — when the APP computed the value

A plain `.command` payload is built before the run starts, and `ref("x")` covers
only entity references. When a later command must carry a value the **app**
produced during the run — a confirmation code it generated, an instant it
stamped, a total it calculated — the payload has to be a function of the world:

<!-- compile-check -->
```scala
// test/ReservationScenarioSpec.scala
package app

import marcel.simulator.*
import munit.CatsEffectSuite

class ReservationScenarioSpec extends CatsEffectSuite:

  private def cancelWithMintedCode = Scenario
    .of(AppMain, AppPorts.fakes)
    .register("cliente@example.com", as = "cliente")
    .command("cliente", MakeReservationCommand("Corte"), creates = "reservation".as[Reservation])
    .commandWith("cliente")(world =>
      CancelReservationCommand(
        world.value("reservation"),
        world.entityFor("reservation").confirmationCode
      )
    )
    .expect("the reservation is cancelled")(world =>
      assertEquals(world.entityFor("reservation").status, ReservationStatus.Cancelled)
    )

  test("a reservation is cancelled with the code the app minted for it"):
    cancelWithMintedCode.run().map(trace => assertEquals(trace.rejections, Nil))
```

The closure runs immediately before the command is invoked, against the rows as
they read at that point, and its names are compile-checked exactly like
`.expect`'s. `ref(...)` is neither available nor needed inside it — the world
holds the real refs.

⚠️ **Use it only for that, and for a `Patch`** (next section). Every other step
that feeds the run is plain data; this one's payload is a closure, so it cannot
be printed, shrunk or generated the way the rest can (`.expect` also holds a
closure, but it only observes). `ref` and plain values wherever they suffice;
`commandWith` only when a value the app computed must enter the payload. And the
value comes from
`world.entityFor(...)` — persisted state. A value that never reaches the DB is
reachable only through the port that received it (`world.ports.<port>`, see the
scenario/unit split below), not through `world.entityFor`.

### An edit through a `Patch` — two people, one field

A `Patch` needs the row the person saw, so an edit is a `commandWith` whose
payload is `Patch.fromRow`. When the command answers a conflict with `Reject`, prove
it with two people: `.capture` the row while both look at it, let one save, and
send the other's edit from the captured row. It is refused with `EDIT_CONFLICT`.
The same edit built from the row as it stands now is the second save, which
confirms it:

<!-- compile-check -->
```scala
// test/ThreadTitleConflictScenarioSpec.scala
package app

import marcel.core.FrameworkErrors
import marcel.entity.Patch
import marcel.simulator.*
import munit.CatsEffectSuite

class ThreadTitleConflictScenarioSpec extends CatsEffectSuite:

  private def renamed(seen: ChatThread, title: String): RenameChatThreadCommand =
    RenameChatThreadCommand(Patch.fromRow[ChatThreadTitle](seen).set(_.title, title))

  private def twoRenames = Scenario
    .of(AppMain, AppPorts.fakes)
    .register("ana@example.com", as = "ana")
    .register("bruno@example.com", as = "bruno")
    .command("ana", StartChatThreadCommand("Support"), creates = "thread".as[ChatThread])
    .capture("bothSee")(world => world.entityFor("thread"))
    .commandWith("ana")(world => renamed(world.value("bothSee"), "Billing"))
    .commandWithExpecting(
      "bruno",
      expecting = ExpectedOutcome.RejectedWith(FrameworkErrors.EditConflict)
    )(world => renamed(world.value("bothSee"), "Refunds"))
    .expect("the refused rename stored nothing")(world =>
      assertEquals(world.entityFor("thread").title, "Billing")
    )
    .commandWith("bruno")(world => renamed(world.entityFor("thread"), "Refunds"))
    .expect("saving again confirms it")(world =>
      assertEquals(world.entityFor("thread").title, "Refunds")
    )

  test("a rename over someone else's newer title is refused until it is confirmed"):
    twoRenames.run().map(trace => assertEquals(trace.rejections.size, 1))
```

A scenario cannot say what a person saw in a form of plain arguments, so there
a second save always overwrites; do not write a conflict scenario for it.

### Server queries — `.query`

A `ServerQuery` (an `external-query` use case) answers through the server: a
lookup in an external service, a read that needs a secret. No row stands behind
it, so a query step is the only way a scenario reaches it.

`.query` is a STEP, not something an `.expect` block calls: it goes over the wire
as that actor, so the query's `access` rule runs for real, and WHEN it runs is
part of the answer.

<!-- compile-check -->
```scala
// test/ThreadDigestScenarioSpec.scala
package app

import marcel.core.FrameworkErrors
import marcel.simulator.*
import munit.CatsEffectSuite

import java.time.Instant

class ThreadDigestScenarioSpec extends CatsEffectSuite:

  private def digest = Scenario
    .of(AppMain, AppPorts.fakes)
    .startingAt(Instant.parse("2026-01-01T09:00:00Z"))
    .register("ana@example.com", as = "ana")
    .register("bruno@example.com", as = "bruno")
    .command("ana", StartChatThreadCommand("Support"), creates = "thread".as[ChatThread])
    .query("ana", ThreadDigestQuery(ref("thread")), as = "digest")
    .expect("the digest names the thread it summarises")(world =>
      // `world.value` gives back a ThreadDigest, because the query says so.
      assertEquals(world.value("digest").title, "Support")
    )
    // The deny side, naming the code the app promises:
    .queryExpecting(
      Anonymous,
      ThreadDigestQuery(ref("thread")),
      expecting = ExpectedOutcome.RejectedWith(FrameworkErrors.RequiresLogin)
    )

  test("a thread digest is readable by the thread's owner and refused to the logged-out visitor"):
    digest.run().map { trace =>
      assertEquals(trace.queryResults.size, 1)
      assertEquals(trace.queryRejections.size, 1)
    }
```

- `.query(actor, Args(...), as = "name")` expects the query to **answer** and binds
  what it answered; `world.value("name")` reads it back typed inside an
  `.expect`. A refusal fails the step with the codes the app gave.
- `.queryExpecting(actor, Args(...), expecting = …)` is the step for a refusal you
  mean. It binds nothing — a refused query has no result.
- `ref("thread")` works in query args exactly as in a command payload.
- When the args carry a value the APP computed (a confirmation code it minted),
  use `.queryWith(actor, as = "found")(world => LookupQuery(world.entityFor("booking").code))`
  — same rule, same cost, as `commandWith`.

### Live queries — `.watch`

A live query (a `live-query` use case) is read with `.watch`, which names the
spec beside its args. It goes over the wire as that actor, so the `access` rule
and `run` execute for real, and a denied or failed run fails the step.

<!-- compile-check -->
```scala
// test/PendingAppointmentCountScenarioSpec.scala
package app

import marcel.simulator.*
import munit.CatsEffectSuite

import java.time.Instant

class PendingAppointmentCountScenarioSpec extends CatsEffectSuite:

  private val opening = Instant.parse("2026-01-01T09:00:00Z")

  test("only a signed-in person can read the count of pending appointments"):
    Scenario
      .of(AppMain, AppPorts.fakes)
      .startingAt(opening)
      .register("ana@example.com", as = "ana")
      .watchExpecting(
        Anonymous,
        PendingAppointmentCountQuery,
        PendingAppointmentCountQuery(opening),
        ExpectedOutcome.Rejected
      )
      .watch(
        "ana",
        PendingAppointmentCountQuery,
        PendingAppointmentCountQuery(opening),
        as = "pending"
      )
      .expect("nothing is pending before the first appointment")(world =>
        assertEquals(world.value("pending"), 0)
      )
      .run()
      .void
```

The bound value is the result at that step: a later command does not update
it, so `.watch` again under a new name to assert the value after a change.

Use `.watchExpecting(actor, Spec, Args(...), ExpectedOutcome.Rejected)` to
prove access is denied at that step. It records the denial and binds no value.
A successful read or a failed handler fails the scenario.

The server returns live query denials without error codes. To prove a rule's
exact rejection code, unit-test `Spec.access`. Over a `TestDb.of[Schema](...)`
and an `actor: Option[User]`, call
`Spec.access.prove(args, AccessCtx(actor, db, AppAccess.buildAuthContext(actor)(using db)))`
and assert the expected code on the `Left` and a `Right` when the rule admits
the caller.

### `RejectedWith("CODE")` vs `Rejected`

Both `commandExpecting` and `queryExpecting` take either:

- **`ExpectedOutcome.RejectedWith("CODE")`** — exactly one error, carrying that
  code. **Assert the exact code in a coder test.** The code is part of what the
  app promises (the UI branches on it, the contract names it), so a refusal that
  changes reason fails. Look the code up and name it. Give each code a refusing
  scenario where only its reason holds; when its reason never holds alone, use
  the case where that code is the one returned.
- **`ExpectedOutcome.Rejected`** — any refusal, whatever it said; the codes that
  came back are recorded in the trace. **Assert only that it was refused in a
  code-blind test** — an adversarial suite asserting "a stranger must not be able
  to do this", where the finding is that the app ALLOWED it, not which sentence
  it refused with.

A crash is reported as a crash. When a handler or a query body throws, the runtime
converts it into a rejection carrying `HANDLER_THREW` / `QUERY_THREW`, and the
simulator stops the run with `OperationCrashed` rather than let `Rejected` read a
fallen-over app as a denial. Every other defect, a refusal no app user can
resolve such as `MISSING_SECRET`, crashes the same way. To assert a crash on
purpose, name its code:
`RejectedWith(FrameworkErrors.HandlerThrew)` for a command handler,
`RejectedWith(FrameworkErrors.QueryThrew)`
for a query body.

### What to assert

`.expect(...)` reads through the names the scenario bound:

- `world.value("thread")` — whatever the name holds, at the type the binding step
  gave it: a `RefTo[E]` from `creates` and `register`, a query's own result type
  from `.query(..., as = ...)`, the lambda's type from `.capture(...)`. ONE reader
  for all three;
- `world.entityFor("thread")` — the ROW that name's ref points at, typed
  (`world.entitiesFor("messages")` for a collective binding). The only reader that
  goes back to the Db.

`world` is **omniscient**: it reads the app's state with no read rule applied.
That is the right lens for "did the command do the right thing", and the wrong
one for "who may see this".

### Reading rows no name is bound to — `world.db`

An ENTITY name exists only because a step declared `creates = "x".as[E]` — a
query result name comes from `.query(..., as = "digest")` instead, and is read
with `world.value("digest")`, which never touches the Db. For everything
else — "the app stored the phone exactly as typed", "exactly one thread exists",
"no message survived the delete" — read the app's **own Db**:

<!-- compile-check -->
```scala
// test/ChatStorageSpec.scala
package app

import marcel.simulator.*
import munit.CatsEffectSuite

class ChatStorageSpec extends CatsEffectSuite:

  private def asked = Scenario
    .of(AppMain, AppPorts.fakes)
    .register("ana@example.com", as = "ana")
    .command("ana", StartChatThreadCommand("Support"), creates = "thread".as[ChatThread])
    .command("ana", SendChatMessageCommand(ref("thread"), "how do I cancel?"))
    .expect("the question is stored as the customer typed it")(world =>
      val db = world.db
      assertEquals(db.chatThreads.all.map(_.title), List("Support"))
      assertEquals(db.chatMessages.where(_.role == ChatRole.User).map(_.content), List("how do I cancel?"))
      assertEquals(db.chatMessages.count, 2)
    )

  test("a question is stored as the customer typed it, with the answer beside it"):
    asked.run().map(trace => assertEquals(trace.rejections, Nil))
```

`world.db` is the same `TypedDb[Schema]` a handler, a repository and a
page read — `db.<entity>.all` / `.where(...)` / `.find(ref)` / `.count`, and
`db.view[E]` for an entity outside the app's `Schema` (a framework system entity
like `User`). Binding it as `given Db = world.db` makes the app's own
repositories work unchanged inside the block.

Read the schema directly (`db.appointments.all`) for anything the test must
trust: a repository is app logic, and a test that reads through the code under
test cannot contradict it. Reach for a repository in a scenario when the
repository itself is what the use case promises.

`world.viewedBy(actor).db` is the same view over what the app served
THAT viewer — see below.

### Asserting who may see what

`world.viewedBy(actor)` reads the app the way a **client** does: an HTTP request
through the app's own read routes, signed in as that actor, so `AppReadPolicy`
decides every row that comes back. `Anonymous` is the logged-out visitor.

- `world.viewedBy("ana").db.chatThreads.all` — every row of that entity
  this viewer may read, in the app's own Db order;
- `world.viewedBy(Anonymous).entityFor("thread")` — `Some(row)` when the app
  shows it to that viewer, `None` when it hides it;
- `world.viewedBy("bruno").canSee("thread")` — the same question as a boolean.

The actor is spelled exactly as in `.command(actor, …)` and checked the same
way, so `viewedBy("brnuo")` is a compile error.

**A read rule is not proven until a scenario asserts it in both directions.**
One viewer who may see the row, one who may not, and the omniscient `world`
confirming the row is actually there — a viewer seeing nothing proves nothing if
the app never wrote anything:

<!-- compile-check -->
```scala
// test/ChatVisibilitySpec.scala
package app

import marcel.simulator.*
import munit.CatsEffectSuite

import java.time.Instant

class ChatVisibilitySpec extends CatsEffectSuite:

  private def ownership = Scenario
    .of(AppMain, AppPorts.fakes)
    .startingAt(Instant.parse("2026-01-01T09:00:00Z"))
    .register("ana@example.com", as = "ana")
    .register("bruno@example.com", as = "bruno")
    .command("ana", StartChatThreadCommand("Support"), creates = "thread".as[ChatThread])
    .expect("a thread is its owner's business")(world =>
      assertEquals(world.entityFor("thread").title, "Support")          // it exists
      assert(world.viewedBy("ana").canSee("thread"))                    // the owner reads it
      assert(!world.viewedBy("bruno").canSee("thread"))                 // nobody else does
      assertEquals(world.viewedBy(Anonymous).db.chatThreads.all, Nil) // not the web
    )

  test("a thread is readable by its owner and nobody else"):
    ownership.run().map { trace =>
      assertEquals(trace.rejections, Nil)
    }
```

Write that pair for every entity whose rule is anything other than
`ReadRule.public` — and for the public ones, assert that they really are
reachable anonymously, so the choice is visible in the test rather than assumed.

`Trace` (what `.run()` answers) reads **what happened**:

- `trace.producedEvents` — every event the accepted commands and fired jobs wrote;
- `trace.requestedEffects` — every `EffectRequested` the run asked for
  (`.effectType`, `.payload`): which intent, for whom, with what payload;
- `trace.createdRefs[E]` — everything of type `E` the run created;
- `trace.firedJobs` — the jobs that ran, with their outcome;
- `trace.rejections` — the refusals the scenario declared with `expecting`;
- `trace.queryResults` / `trace.queryRejections` — what the query steps asked and
  what the app answered or refused with;
- `trace.at("label")` — the NAMES one `expect` had bound, and what each was bound
  to: a ref from `creates`/`register`, a query's result, a captured value.

⚠️ `trace.at("label")` does **not** carry the rows as they read at that step — a
created name holds a ref, and the projection behind it is not in the trace. To
compare a row (or any other reading of the world) before and after a step, take a
snapshot with `.capture` and read it back inside a later `.expect`:

<!-- compile-check -->
```scala
// test/ReservationStatusSpec.scala
package app

import marcel.simulator.*
import munit.CatsEffectSuite

class ReservationStatusSpec extends CatsEffectSuite:

  private def cancelling = Scenario
    .of(AppMain, AppPorts.fakes)
    .register("cliente@example.com", as = "cliente")
    .command("cliente", MakeReservationCommand("Corte"), creates = "reservation".as[Reservation])
    .capture("beforeCancel")(world => world.entityFor("reservation").status)
    .commandWith("cliente")(world =>
      CancelReservationCommand(
        world.value("reservation"),
        world.entityFor("reservation").confirmationCode
      )
    )
    .expect("cancelling moved the reservation out of the status it was in")(world =>
      assertNotEquals(world.entityFor("reservation").status, world.value("beforeCancel"))
    )

  test("cancelling a reservation changes its status"):
    cancelling.run().map(trace => assertEquals(trace.rejections, Nil))
```

**Assert values, never only counts.** `createdRefs[ChatMessage].size == 2` is a
weak oracle on its own — pair it with an `expect` that reads the fields.

### Ports and their fakes

Every boundary to the outside world is a **port**: a narrow trait per external
destination, with public `_!` methods, held as a field of `CommandPorts` /
`Ports` (see the `external-effect` skill). One trait per destination — never a
generic "http client" port, and never an SDK client built inside a handler body.

Before a scenario runs, the simulator replaces every port with a fake. A port
with **no fake refuses the run at boot** (`PortsWithoutFakes`, naming the field)
rather than letting a real charge or send go out — an effect handler writes to
the DB and calls its destination in the same body, so a real call would either
really happen or die on an unbound secret and take the DB writes with it.

- The app's fakes live in ONE place, `test/AppPorts.scala` — TEST scope, because
  a fake has no business in the app's composition root:
  `val fakes = PortFakes.forApp(AppMain.ports).withPort[ChatLlm](FakeChatLlm).withPort[Pix](FakePix)`.
  `[P]` is the FIELD'S DECLARED TYPE — the trait, never the Live class or the
  fake's own type.
- **Never annotate `fakes`.** Its inferred type is what records which fake stands
  in for which port; an annotation throws that away and `world.ports.<port>`
  falls back to the declared trait.
- The framework's own ports already have fakes: `Clock`, `Random`, `EmailSender`,
  `FileStorage`. Nothing to add. A command's `StoredFileRef.upload` lands in the
  default `FileStorage` fake, an `InMemoryFileStorage`:
  `world.ports.fileStorage.bytesOf(file)` reads it back. Binding
  `withPort[FileStorage](new InMemoryFileStorage)` keeps that. A bound fake
  that only extends `FileStorage` answers every read itself and never
  receives an upload, so a read of an uploaded file gets what that fake
  answers.
  For a command that reads a stored file, run the command that uploads it
  first in the same scenario.
- **Never `withPort[Clock]`** — the simulator owns the clock
  (`ClockFakeInstalled`). Time moves with `.advance` / `.advanceTo`.
- Add the `.withPort[...]` in the same edit that adds the port, or every scenario
  in the app stops booting.
- One scenario needing a DIFFERENT fake says so itself:
  `Scenario.of(AppMain, AppPorts.fakes).withPort[ChatLlm](new RefusingChatLlm)`.

**Read the fake the run actually used, through `world.ports`** — never a fake the
test holds in a `val`. `withPort[P](fake)` takes its argument BY NAME and
re-evaluates it per execution: `withPort[P](new FakeP)` gives every run its own
instance, while a `val` or an `object` hands every run the same one and its
recorded calls pile up across runs. A fake that records what it was handed is
therefore a class, bound as a constructor call; only a stateless stub may be an
`object`.

<!-- compile-check -->
```scala
// test/ChatDigestScenarioSpec.scala
package app

import marcel.values.Email
import marcel.simulator.*
import munit.CatsEffectSuite

class ChatDigestScenarioSpec extends CatsEffectSuite:

  private def digest = Scenario
    .of(AppMain, AppPorts.fakes)
    .register("ana@example.com", as = "ana")
    .command("ana", StartChatThreadCommand("Support"), creates = "thread".as[ChatThread])
    .command("ana", RequestChatDigestCommand(ref("thread"), Email.unsafe("ana@example.com")))
    .drainEffects()
    .expect("the digest went to the customer")(world =>
      assertEquals(world.ports.emailSender.sent.map(_.to.value), List("ana@example.com"))
    )

  test("a requested digest is emailed to the customer"):
    digest.run().map(trace => assertEquals(trace.rejections, Nil))
```

`world.ports.<field>` is one view over your ports and the framework's own, and
each field is typed as the fake bound for it (`emailSender` is a
`FakeEmailSender` here, not an `EmailSender`), or as the declared trait when the
port has no fake. A name none of them declares is a compile error listing the
ones that exist.

### The scenario/unit split — where each assertion belongs

`Trace` carries no transport capture: it answers which effect was requested and
how the job settled, never what the port was handed. `world.ports.<port>` does
hold that — it IS the fake the run called — so a scenario CAN read a send. The
split is about locality, not about reach.

- **Scenario:** the effect reached the right port, for the right recipient, the
  delivery job succeeded, and the row the handler writes on success exists.
  Assert the addressing (`world.ports.emailSender.sent.map(_.to.value)`) and the
  count, which is what the use case promises.
- **Unit test:** what the message SAYS. Body copy, subject, formatting and the
  failure branches are handler logic; one scenario per use case cannot carry a
  regression suite for every sentence. Call the handler directly with a fake port
  and read the fake:

<!-- compile-check -->
```scala
// test/effects/ChatDigestHandlerSpec.scala
package app

import marcel.effects.{EffectCtx, FakeEmailSender, SentEmail}
import marcel.async.JobPrincipal
import marcel.core.RefTo
import marcel.effects.TrackedEffect
import marcel.values.Email
import marcel.effects.TestOnlyEffectCapabilities.given
import munit.FunSuite

import java.time.Instant

class ChatDigestHandlerSpec extends FunSuite:

  private val ctx = EffectCtx(
    trackedEffectId = RefTo[TrackedEffect]("te-digest"),
    attemptNumber = 1,
    startedAt = Instant.EPOCH,
    principal = JobPrincipal.unprivilegedSystem,
    providerIdempotencyKey = None,
    i18n = marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
  )

  private def onlySend(fake: FakeEmailSender): SentEmail =
    fake.sent match
      case single :: Nil => single
      case other => fail(s"expected exactly one send, got ${other.size}")

  test("the digest is addressed to the reader and carries the digest text"):
    val sender = new FakeEmailSender
    val request = ChatDigestRequested(RefTo[ChatThread]("thread-1"), Email.unsafe("ana@x.com"))
    val outcome = ChatDigestHandler.execute(request, ctx, Ports(emailSender = sender))
    assert(outcome.isRight, outcome.toString)
    assertEquals(onlySend(sender).to.value, "ana@x.com")
    assertEquals(onlySend(sender).text, ChatDigestHandler.digestText)
```

Calling a port's `_!` method from a test body needs the capability grants:
`import marcel.effects.TestOnlyEffectCapabilities.given` — allowed only under
`test/`.

### Known errors: one test per refusal

Every `Err` case the app turns into its own state, Copy or rejection
(`external-effect`, "Known errors") gets a test that hands the refusal to the
code that maps it and asserts what the person sees. The happy-path fake never
runs that branch, so a refusal shown to the person as "failed" passes every
other test.

- For a tracked effect, call `onTerminalFailure` with
  `TerminalFailure.Known(error)(attempts = 1)` and assert the state it sets
  (`tracked-effect`, "The last hop", shows that test). An `execute` that returns the port's
  answer unchanged needs no refusal test of its own: asserting that it hands
  back a refusing fake's `Left` passes whatever the app does with the refusal.
- For a command handler, bind a fake that answers `Left(PortFailure.Known(...))`
  and assert the rejection's code and message (`http-request` shows that
  runtime test).

A scenario cannot carry this yet: a `.drainEffects()` whose effect ends
`Failed` fails the step with `JobsFailed`.

### Reusable fragments, and the `pipe` error

Scenarios share setup through a **fragment**: a function from a scenario to a
scenario, applied with `.pipe`. Its parameter must be **generic in the
environment**, bounded by what it needs:

<!-- compile-check -->
```scala
// test/ChatScenarioFragments.scala
package app

import marcel.simulator.*

object ChatScenarioFragments:

  /** Needs "ana" to ACT; binds "thread". `Values` stays a type parameter so ANY
    * scenario that already registered "ana" can pipe this — including one that has more.
    */
  def openThread[Values <: Acts["ana"]](scenarioSoFar: AppScenario[Values]) =
    scenarioSoFar.command(
      "ana",
      StartChatThreadCommand("Support"),
      creates = "thread".as[ChatThread]
    )
```

`AppScenario[Values]` is the alias the skeleton declares in `test/AppScenario.scala`:
`Scenario[Schema, CommandPorts, Ports, AppPorts.fakes.Fakes, Values]`.

A `Scenario` value carries four more types than `Values` — the app's schema, its
two port registries, and the record of which fake stands in for which port. A
fragment never needs to NAME them, so the alias pins all four once and every
fragment stays one parameter wide. `AppPorts.fakes.Fakes` is that record, nameable
because `fakes` is left unannotated in `test/AppPorts.scala`.

The record of bound values (`Acts["ana"] & ("thread" Bound RefTo[ChatThread]) & …`)
is a compile-time type that grows with every binding, and `Scenario` is
**invariant** in it. Two mistakes produce a Found/Required message that is unreadable if you
do not know what to look at:

**1. The fragment's requirement is not met.**

```text
Found:    (scenarioSoFar :
  marcel.simulator.Scenario[app.Schema, app.CommandPorts, app.Ports,
    app.AppPorts.fakes.Fakes, Any]
)
Required: app.AppScenario[Values]

where:    Values is a type variable with constraint <: marcel.simulator.Acts[("ana" : String)]
```

Read the `where:` line, not the `Required:` line: `Values` is the fragment's own
type parameter, and its constraint is **what the fragment demands** — here, a
scenario in which `"ana"` is bound to a `User`. The `Found:` type is the scenario
you piped from, and its LAST type argument is the record of what it binds: `Any`
there means it binds nothing at all. Fix it upstream —
`.register("ana@example.com", as = "ana")` before the `.pipe`, or correct the
spelling of the name.

**2. The fragment named an exact environment instead of a bounded one.**

```text
Found:    app.AppScenario[marcel.simulator.Acts[("ana" : String)]] =>
  app.AppScenario[marcel.simulator.Acts[("ana" : String)]]
Required: app.AppScenario[marcel.simulator.Acts[("ana" : String)] & (
  ("thread" : String) Bound marcel.core.RefTo[app.ChatThread])] =>
  app.AppScenario[marcel.simulator.Acts[("ana" : String)]]
```

⚠️ The alias pins the fakes record, so a scenario that replaced one with
`.withPort[P](otherFake)` is NOT an `AppScenario` any more. Pipe the fragment
FIRST and override after — `Scenario.of(AppMain, AppPorts.fakes).pipe(seed).withPort[P](fake)` —
or, if a fragment really must accept both, widen it to
`def f[F <: Tuple, Values <: …](s: Scenario[Schema, CommandPorts, Ports, F, Values])`.

Both sides are FUNCTION types: `Found` is your fragment, `Required` is the
function `.pipe` needs here. Compare the argument types only. Yours accepts
exactly `Scenario[Acts["ana"]]`; the call site has a scenario that ALSO
binds `"thread"`, and invariance means a richer record is not a subtype. Fix the
fragment, not the call site: make the parameter generic and bound it, as
`openThread` does above
(`def f[Values <: Acts["ana"]](s: AppScenario[Values])`).

⚠️ `pipe` is the one hole in the compile-time checks: a fragment's `Values` is
abstract, so the compiler cannot see that a name it binds is already bound. The
simulator re-checks that before running and refuses with `DuplicateBindingNames`.

### One scenario per use case

Name the test after the use case in the words of the contract, not after the
command (`"booking a slot reminds the client the day before"`, not
`"BookSlotCommand works"`). Cover, per use case:

1. the happy path, end to end, asserting the rows AND the effects it requests;
2. every refusal the use case defines, with `commandExpecting(...,
   RejectedWith("CODE"))`;
3. the time-dependent behavior, if it has any: `advance` past the deadline and
   `fireDue()`, and — when the rule says a timer must NOT fire — advance and
   assert nothing happened;
4. for an operation whose domain requires replacing the current value with a
   different one (reassigning a task's owner, moving a booking to another
   slot), a setup that leaves no other candidate, such as a one-member team:
   assert the refusal for the current value. The page shows an empty state
   without a submit for that setup. A select over an editable field of an
   edit form keeps the current value among its choices instead
   (`frontend-tyrian`, "Selects in command forms").

## Layer 1 — Spec validation (`test/CommandsSpec.scala`)

Tests `spec.validate(args, db, FrozenClock(at))` and `spec.optimisticHint(args, db)`.
Pure functions, no IO, instantaneous. Db is `TypedDb[Schema]` (aliased
`Db`), same as in handlers — cross-compiled to JS so the same code
runs both sides. Build a test db with
`TestDb.of[Schema](row(a), row(b), ...)` (import `marcel.testkit.*`) —
it seeds typed entity values AND checks referential integrity at
construction, so a fixture that references a row you forgot to seed
fails loudly instead of silently. A db not built with `TestDb.of`,
such as `TypedDb.detached[Schema](rawMap)`, skips that check: use one
only for a **negative** test that deliberately needs a bad fixture.

⚠️ **A fixture must satisfy the command's `validate` before a
happy-path assertion means anything.** If a fixture references a tag,
project, or owner that isn't seeded, `validate` rejects the command,
`form.submit` emits no `PageEffect.Command`, and a happy-path assertion
that expected a Command passes by asserting *nothing*. `TestDb.of`
catches the seeding mistake; you still have to seed the rows the
command needs.

Per spec:
1. Happy path: valid input → `Nil` errors + correct optimistic hint. For a
   create/update/delete the hint is NON-empty — assert it produces the
   expected `EntityCreated`/`FieldUpdated`/`EntityDeleted` draft (it mirrors
   the handler). Asserting `optimisticHint == Nil` for a create is a red flag:
   it means the row won't appear in the UI until the server round-trips.
2. Each rejection: invalid input → non-empty list with the right `code`
3. Trim/edge cases: whitespace, empty strings, non-existent refs

Match explicitly and `fail()` on the unwanted branch: under `-Werror`,
partial destructuring like `val Left(x) = ...` is a compile error.

<!-- compile-check -->
```scala
// test/ChatCommandsSpec.scala
package app

import marcel.core.*
import marcel.entity.*
import marcel.effects.FrozenClock
import marcel.testkit.*
import munit.FunSuite

import java.time.Instant

class ChatCommandsSpec extends FunSuite:

  private val clock = FrozenClock.at(Instant.parse("2026-01-01T09:00:00Z"))
  private val thread = ChatThread(RefTo("thread-1"), Instant.EPOCH, Instant.EPOCH, "Support")
  private val db: Db = TestDb.of[Schema](row(thread))

  test("SendChatMessageCommand - a message in an existing thread shows at once"):
    val args = SendChatMessageCommand(thread.id, "how do I cancel?")
    assertEquals(SendChatMessageCommand.validate(args, db, clock), Nil)
    SendChatMessageCommand.optimisticHint(args, db) match
      case List(EventDraft.EntityCreated(entity, data, _)) =>
        assertEquals(entity, MarcelEntity.of[ChatMessage].name)
        assertEquals(data.get("content").flatMap(_.asString), Some("how do I cancel?"))
      case other => fail(s"expected one created message, got $other")
```

## Layer 2 — Runtime integration (`test/<Feature>RuntimeSpec.scala`)

Tests one command against the real pipeline — `runtime.invoke(handler, args,
actor, clientReqId = ...)` → persist → project → visible in `runtime.currentDb`.
Each test gets a fresh isolated log via `ResourceFunFixture` +
`Files.createTempFile` — no shared state between tests.

`actor` is an `Option[RefTo[User]]` that defaults to `None`, which is all a
public command needs. A command that needs an actor takes the `RefTo[User]` of a
user the test registered through the framework's public `RegisterUserCommand` —
the same command a scenario's `.register` step invokes. `marcel app scaffold`
writes `test/RuntimeUsers.scala` into any app that lacks it, and it makes that call:
`RuntimeUsers.register(runtime, "ana@example.com")` returns the `IO[RefTo[User]]`
to pass as `actor = Some(ana)`.

Write one runtime spec file per feature (`test/<Feature>RuntimeSpec.scala`),
each with its own fixture as below; `test/RuntimeSpec.scala` is the skeleton's
example of the shape.

A scenario test covers the same pipeline for a whole use case and registers its
users and moves its clock for you, so it stays the layer for use cases. Keep
this layer for what a scenario does not reach: a single command's persistence
detail, a codec round-trip, a migration's effect on boot state, and a handler
that reads `AppSecrets.<name>.value` — a scenario starts with no app secret
bound, so such a handler is tested here, with dummy values in
`RuntimeOptions.secrets` (see the `llms` and `http-request` skills).

Reach the app through `AppStartup.optionsIO(AppMain)` in the fixture, as
`test/RuntimeSpec.scala` does, and take ports from the `appOptions` it yields —
never `AppMain.opts`, `AppMain.commandPorts` or `AppMain.ports` in a suite field
or an `IO` (`PortFakes.forApp(AppMain.ports)` is fine: it never evaluates it).
If AppMain's initialiser throws, the guarded form fails each test with the
cause; the direct touch hangs the whole test run.

<!-- compile-check -->
```scala
// test/InvoiceRuntimeSpec.scala
package app

import cats.effect.IO
import marcel.boot.*
import marcel.core.*
import marcel.runtime.*
import marcel.testkit.*
import munit.CatsEffectSuite

import java.nio.file.Files
import java.util.UUID

class InvoiceRuntimeSpec extends CatsEffectSuite:
  val rt = ResourceFunFixture(
    for
      path <- IO(Files.createTempFile("marcel-test-", ".db")).toResource
      appOptions <- AppStartup.optionsIO(AppMain).toResource
      runtime <- Runtime.create(appOptions.copy(dbPath = path))
    yield runtime
  )

  rt.test("IssueInvoiceCommand → persists the invoice for the registered user"): runtime =>
    for
      ana <- RuntimeUsers.register(runtime, "ana@example.com")
      _ <- runtime.invoke(
        IssueInvoiceHandler,
        IssueInvoiceCommand(total = 4200),
        actor = Some(ana),
        clientReqId = ClientReqId(UUID.randomUUID().toString)
      )
      db <- runtime.currentDb
    yield
      val invoice = db.as[Schema].expectOnly[Invoice]
      assertEquals(invoice.total, 4200)
```

**Assert FIELD VALUES, never just row counts.** `instances.size == 1`
is a vacuous oracle — it passes even when every field was persisted
wrong (or when validation rewrote the value). `expectOnly[A]` (import
`marcel.testkit.*`) decodes the single persisted row into the typed
entity and fails loudly (listing what IS there) on zero or several
rows; `expectRow[A](id)` does the same for a known id. Then
`assertEquals` on the fields you care about — munit shows a diff on
mismatch. A `db` reads its rows only while its runtime is open, so
assert inside the fixture's test or inside `.use`, never on a `db`
returned from it.

**Effect substitution.** Outside a scenario, fakes are wired by `.copy` on the
registry, through `commandPorts.map`:

<!-- compile-check -->
```scala
// test/ChatRuntimeSpec.scala
package app

import cats.effect.IO
import marcel.boot.*
import marcel.runtime.*
import marcel.effects.FrozenClock
import munit.CatsEffectSuite

import java.nio.file.Files
import java.time.Instant

class ChatRuntimeSpec extends CatsEffectSuite:
  val rt = ResourceFunFixture(
    for
      path <- IO(Files.createTempFile("marcel-test-", ".db")).toResource
      appOptions <- AppStartup.optionsIO(AppMain).toResource
      testPorts = appOptions.commandPorts.map(
        _.copy(
          chatLlm = FakeChatLlm,
          clock = FrozenClock.at(Instant.parse("2026-01-01T00:00:00Z"))
        )
      )
      runtime <- Runtime.create(appOptions.copy(dbPath = path, commandPorts = testPorts))
    yield runtime
  )
```

The `.copy` chain composes naturally: fake just the ports a given test
needs, keep the rest of the app's command ports real. (A scenario test never
does this: it binds its fakes in `test/AppPorts.scala`, and moves time with
`.advance`.)

## Layer 3 — Page update (`test-js/XxxPageSpec.scala`)

Tests `XxxPage.update(model, db, viewer/user, authContext, msg)` in Node,
which has no DOM. A returned `PageEffect.Run` is not executed.

For generic text and phone messages, declare the edit with `Input.Observation(text)`.
Apply the message through the page's public update, then assert the updated text and
its submission effect. This needs no browser or DOM event construction. The factory
represents editing; use the page's replacement/reset message when testing a clear.

<!-- compile-check-skip: page test fragment uses app-defined HomePage and its Msg -->
```scala
import marcel.ui.Input

val (edited, _) = HomePage.update(
  HomePage.Model(), empty, Viewer.Anonymous, anonCtx,
  HomePage.Msg.TitleChanged(Input.Observation("Buy milk"))
)
assertEquals(edited.newItem.valueOf(_.name), "Buy milk")
```

For a page with a Slider, pass `SliderRangeEvaluator.browser` only when the
browser initializes the page model. A Node page test passes a strict evaluator
with recorded native defaults and normalizations for its cases. The selection
and registered form retain that evaluator through updates and submission; the
page update takes no browser dependency. Throw on an unrecorded test case.
Verify numeric normalization separately in a real browser: jsdom does not
reproduce native range default and step behavior.

<!-- compile-check-skip: page test fragment uses app-defined commands and HomePage -->
```scala
val empty: TypedDb[Schema] = TestDb.of[Schema]()
val anonCtx: AuthContext = AppAccess.buildAuthContext(None)(using empty)

test("SubmitNewItem - emits Command for valid input"):
  val m = HomePage.Model(newItem = CreateItemCommand.form.setDraft("name", "Buy milk"))
  val (newModel, effect) =
    HomePage.update(m, empty, Viewer.Anonymous, anonCtx, HomePage.Msg.SubmitNewItem)
  effect match
    case cmd: PageEffect.Command[?, ?, ?] =>
      assertEquals(cmd.spec.name, CommandName("CreateItemCommand"))
      assert(newModel.newItem.submitting) // locked until the shell confirms/rejects
    case other => fail(s"expected PageEffect.Command, got $other")
```

(`PageEffect.Command` can be pattern-matched in tests but never
constructed in app code — dispatch goes through `form.submit` /
`ActionHandle.run`.)

**One `XxxPageSpec.scala` per page** (skeleton seeds `HomePageSpec` —
copy it for each new page). Each spec covers:
- Each form Msg: model changes
- Each submit: correct PageEffect on the happy path AND on the rejection path

## Layer 4 — Port Live unit tests (`test/effects/<Foo>LiveSpec.scala`)

Per effect port (see the `external-effect` skill), every method **not**
ending in `_!` is a pure helper inside the Live class. Test each one
directly against the Live singleton or a fresh `new FooLive(...)` —
no fakes, no fixtures, no runtime.

The `external-effect` skill's `FilesLiveSpec` is the shape: one test per
pure helper of `FilesLive` (`normalizePath`, `parseError`), called on the
Live singleton.

**Do NOT write a unit test for `_!` methods.** They're network/disk
leaves — testing them either hits the real service (slow, flaky) or
asserts that the SDK was called with specific args (testing the mock,
not the code). The `_!` is exercised end-to-end by the scenario, through
the fake.

This layer is also where an effect handler's message content is asserted (the
`ChatDigestHandlerSpec` above): the handler is called directly, with a fake port.

The narrower the `_!` and the larger the pure surface around it, the
more behavior this layer covers — and the less behavior is invisible to
the test suite. If a Live class has only a `_!` method and no pure
helpers, that's a sign the orchestration is happening in the wrong
place (push parsing/building/error-mapping out of `_!` into `final`
helpers). See the `external-effect` skill for the magreza rule.

## Layer 5 — Authorization / visibility

Whenever the app declares any rule beyond fully-public — a command
`access` rule, a `ReadRule` (row visibility), a `WriteRule`/`@ownedBy`
(row mutability) — the DENY side needs tests, not just the happy path.
A suite where every test runs as the owner proves nothing about
protection. See the **Tests** section of the
`permissions-read-policy` skill for the full checklist. Test the deny
side of the rules the app ACTUALLY declares (an authenticated-only
command has no ownership to assert):

- command `access` rule → the wrong actor is rejected BEFORE the
  handler runs (anonymous / wrong owner / missing scope — whichever
  the rule distinguishes). A scenario expresses this directly:
  `.commandExpecting("mallory", …, expecting = ExpectedOutcome.RejectedWith(FrameworkErrors.Forbidden))`;
- live query `access` rule → the wrong actor is denied in a scenario with
  `.watchExpecting` (see "Live queries" above);
- `WriteRule` / `@ownedBy` → cross-user write rejected at the writer
  (user B mutating user A's row);
- `ReadRule` → the policy hides the rows it should. A scenario expresses
  this directly, in both directions:
  `assert(!world.viewedBy("outro").canSee("invoice"))` and
  `assertEquals(world.viewedBy(Anonymous).db.invoices.all, Nil)`,
  with the omniscient `world` confirming the row is actually there
  (see "Asserting who may see what" above);
- `@ownedBy` → create stamps ownership (`ownerId` = the acting user).

## Conventions

- **One test = one behavior.** Descriptive names like
  `"CreateProjectCommand - rejects empty name"`, not `"test1"`.
- **Total-functions style** (the build runs with `-Werror`): no
  `.asInstanceOf[...]`, no `val Left(x) = ...`. Use explicit `match`
  with `fail()` on the unwanted branch.
- **Total isolation** — each RuntimeSpec test gets its own temp file; each
  scenario run gets its own throwaway log and its own fresh fakes.
- **Imports** — entity types and command specs live top-level in
  `package app`, no extra imports needed inside that package. Scenario specs add
  `import marcel.simulator.*`; `import marcel.effects.PortFakes` belongs in
  `test/AppPorts.scala`, and an unused import fails the build.
- **DON'T write tests for code that doesn't exist yet.** If the handler
  isn't there, neither is the test.
- **Update tests when a Msg changes.** Renaming or removing a Msg case
  without updating the test is what breaks the scala-js build at
  `test`-time.
- **Call the simulator "the simulator" or `MarcelSimulator`.**

## MANDATORY when finishing a use case

⚠️ Adding any use case (new entity, new command, new field with
validation) requires the corresponding tests BEFORE marking the work
as done:

1. **A scenario test in `test/ScenarioSpec.scala`** for the use case end to end
   — happy path plus every refusal it defines, plus the clock steps if it has
   deadlines. This is the one that proves the use case.
2. Spec unit test in `CommandsSpec.scala` — every rejection + happy path.
3. Page update test in `XxxPageSpec.scala` — every form Msg.
4. If the use case adds a new port: a `.withPort[P](new FakeP)` line in
   `test/AppPorts.scala`, plus pure-helper unit tests in `test/effects/<Foo>LiveSpec.scala`
   for every non-`_!` method, plus a direct handler test for what the message
   says.
5. If the use case involves any access/read/write rule: the Layer-5
   deny-side tests for the rules it declares (see the mapping above).

Then run `marcel build`, which must pass.
