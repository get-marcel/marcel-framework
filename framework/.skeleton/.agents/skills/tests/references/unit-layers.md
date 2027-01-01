# Unit and runtime tests: Layers 1 to 5

Part of the `tests` skill. Layer 0, the scenario tests, is in its `SKILL.md`.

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
`ChatDigestHandlerSpec` in `SKILL.md`): the handler is called directly, with a fake port.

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
  `.watchExpecting` (`scenario-reads.md`, "Live queries");
- `WriteRule` / `@ownedBy` → cross-user write rejected at the writer
  (user B mutating user A's row);
- `ReadRule` → the policy hides the rows it should. A scenario expresses
  this directly, in both directions:
  `assert(!world.viewedBy("outro").canSee("invoice"))` and
  `assertEquals(world.viewedBy(Anonymous).db.invoices.all, Nil)`,
  with the omniscient `world` confirming the row is actually there
  (`scenario-reads.md`, "Asserting who may see what");
- `@ownedBy` → create stamps ownership (`ownerId` = the acting user).
