# Scenario edits, queries and visibility

Part of the `tests` skill: scenario steps (Layer 0) for an edit through a `Patch`, a
server query, a live query, rows no name is bound to, and who may see what.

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
