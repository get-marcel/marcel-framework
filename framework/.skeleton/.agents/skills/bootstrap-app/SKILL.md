---
name: "bootstrap-app"
description: "Use when the user describes a new app for the first time (e.g. 'I want a checklist app for a restaurant', 'I need to manage orders'), or when the workspace files come with empty entity/command lists. Covers the full flow from first user message through discovery, proposal + approval, implementation across shared/jvm/js, tests, and verification."
---

# bootstrap-app

**When to use**: Build a NEW app from scratch from the user's description.
Use it when the user describes for the first time an app they want to
build (e.g.: "I want a checklist app for a restaurant", "I need to
manage orders"), or when the workspace files come with empty lists.
To add parts to an existing app, use the `create-entity`, `add-field`,
or `http-request` skills.

This skill is the **workflow guide** — discovery, proposal, implementation
order, verification ritual. It does NOT re-explain how each file is
structured: the skeleton files in the workspace already do that, with
TODO comments pointing at exactly what to fill in. Read them as you go.

## File map (where each piece of the app lives)

```
shared/Entities.scala     entity case classes (extends Entity[Self], derives
                            MarcelEntity), New<E> input shapes, optional
                            `object <E> extends MarcelEntityCompanion[<E>]`,
                            Schema, Db alias  (PURE, cross jvm + js)
shared/Commands.scala     command spec args + companion specs
                            (PURE, cross jvm + js)
shared/Errors.scala       catalog of every OperationError this app produces
                            (PURE, cross jvm + js)
shared/repositories/<Root>Repository.scala
                          pure visible-state reads grouped by DDD root
                            aggregate, one file per root, `object <Root>Repository`
                            with `(using db: Db)` methods (PURE, cross
                            jvm + js). See `db-aggregates` skill.
jvm/services/<Root>Service.scala
                          authoritative domain decisions and drafts for
                            non-trivial roots; reused by every write origin
shared/Invariants.scala   declared cross-entity invariants (capacity
                            limits, quotas, no-double-booking) —
                            `Invariants.exhaustive[Schema]`, every entity
                            appears or opts out with `Invariant.none[E]`
                            (PURE, cross jvm + js). See `invariants` skill.
jvm/Handlers.scala        per-app handler bases (Handler[A, P], PureHandler,
                            ...) + handler instances (JVM)
jvm/CommandPorts.scala    command-handler port registry (sync ports; empty
                            if no external IO). See `external-effect` skill.
jvm/Ports.scala           full port registry (superset of CommandPorts;
                            async-only ports). See `tracked-effect` skill.
test/AppPorts.scala       TEST scope: the fake bound for each port the app
                            declares. See `tests` skill.
test/AppScenario.scala    TEST scope: the app's `Scenario` type alias, used by
                            every reusable scenario fragment. See `tests` skill.
test/RuntimeUsers.scala   TEST scope: registers a user for a runtime test's
                            actor. See `tests` skill, Layer 2.
jvm/effects/<port>.scala  one file per external-effect port (trait + Live
                            `derives Effect`); only when the app touches
                            the outside world.
jvm/AppMain.scala         object AppMain extends
                            MarcelApp[Schema, AuthContext, CommandPorts, Ports, H] —
                            wiring only (handlers tuple, declaredSecrets)
js/App.scala              Tyrian shell — Page sum (each case declares its
                            auth tier: PublicPage/AuthedPage), PageMsg sum,
                            routing, updatePublic/updateAuthed +
                            viewPublic/viewAuthed dispatch (Scala.js)
js/pages/HomePage.scala   initial page; one file per page (Scala.js)
app.css.src               app-owned Tailwind input: theme token values,
                            fonts, shadows, and keyframes
web/index.html            HTML shell, document metadata, theme attribute,
                            and external font links
.studio/app-contract.json  English product contract (see app-contract skill)
```

**Pure types are shared.** The same `validate` and `optimisticHint`
that run on the server run on the frontend before submitting — no
duplication between back and front.

**Validation is typed first.** Use Marcel primitives instead of raw
`String`/`Int` when the invariant is obvious: `NonEmptyString`, `Email`,
`UrlString`, `Slug`, `MinLengthString[N]`, `MaxLengthString[N]`,
`PositiveInt`, `NonNegativeInt`, `PositiveLong`, `NonNegativeLong`,
`BoundedInt[min, max]`, `MoneyCents["USD"]`. Cross-field invariants go
in a `given MarcelValidator[CommandArgs]`; `CommandSpec.validate(args,
db, clock)` is for checks that need current state.

## 1. Discovery

Poorly scoped apps lead to rework, so settle these with the user, in their
language, before writing the spec. Ask only what the request leaves open:

- **What the app does**, in one sentence, before what it stores.
- **Who uses it**: which kinds of people, about how many, and whether mostly
  on a phone or a computer.
- **What it stores**: propose the entities and fields you identified and let
  the user correct them.
- **What people do with it**, and what it integrates with (email, payments,
  other services).
- **Tone and visual style**: the answer drives the theme (`ui-design` skill).

## 2. Proposal (Phase 1)

Before writing app code, describe the app in short bullets, in the user's
language: what it stores, what people can do, integrations, and visual style
(tone, palette, typography). Omit an empty group. Write the spec (below), so
the user approves both together.

If the user asks for adjustments instead of approving, revise the summary and
the spec the same way.

## 2.5 Write the spec

Write `.studio/app-contract.json` capturing the WHOLE app at the spec
level, in the same response as the summary. No app code in Phase 1.

Declare `schemaVersion: 13`, English ContractText, the app-wide `identity`
(`public-only`, `logged-in`, or `mixed`), the `accessPolicy`, and the complete
structured `model` (entities, ordered typed fields, enums/states, roles,
ownership/lifecycle, and for every entity a `recordKind` of `current-state`,
`immutable-record`, or `lifecycle-record` plus `durability` of `durable` or
`ephemeral`), and domains containing typed commands, external-queries and live-queries (only
reads that need the server; `app-contract` places each read), pages/routes, access, structured effects, rules/enforcement, and diagrams.
Choose `public-only` only when the app has no login journey. It cannot use authenticated, scoped,
or owner access, authenticated or owner visibility, or account roles. Prefer public declarations;
use custom access or visibility only for a predicate that is safe for anonymous actors.
Always declare the top-level `temporalRules` array (empty when the app has
none); every temporal rule states `whenAlreadyPast` (`fire-now` is what the runtime
does with an instant that has already passed, `skip` arms nothing).
A span whose end the person enters (a rental's start and end, a stay's
check-in and check-out, opening hours) is one interval field, never a start
field plus an end field; a fixed-length service (a haircut) is a start plus a
`duration`. A temporal rule anchored on an interval field names the endpoint, `{"field": "period", "endpoint": "start"}`.
The `app-contract` skill lists the interval kinds.
Every public command is genuinely open and must not expose or mutate an existing private entity
merely because the caller knows an ID. Existing user-owned records require authenticated owner,
scoped, or custom access. Commands with temporal intent declare `schedule`
as `delayed`, `cron`, `temporal-rule`, or `none`. Use `temporal-rule` only
with a matching entry in `temporalRules`, and read the `temporal-rules` skill
for row-derived deadlines. Read `permissions-read-policy` and `scheduling`
before choosing other mechanisms.
Use stable IDs for every cross-reference and exact Scala names in `ref`.
See the `app-contract` skill for the closed primitive catalog and examples.

When the spec is complete, validate it and get the user's approval as the
`app-contract` skill's "Workflow" says.

⚠️ **No app code in Phase 1.** Only `.studio/app-contract.json`. Tests,
entities, commands, handlers, pages all wait until Phase 2, which
starts after the user approves the validated spec.

## 3. Implementation (Phase 2, after approval)

Phase 2 starts with the scaffold (`app-contract` skill, "Workflow";
`create-entity`, Step 0). Then translate the spec into code, file by file,
following the order below.

Edit each skeleton file in order, replacing its TODO comments. **Each
file has a docstring at the top spelling out exactly what to fill in
and what the gotchas are — read it before editing.** Don't re-derive
the conventions; the skeleton already encodes them. The spec is the
contract — entity names come from `model.entities[].ref`, command
classes come from `cases[].ref` (which already includes the `Command`
suffix), and so on.

Order:

1. **`shared/Errors.scala`** — define the `val`/`def` for every
   `OperationError` the app will produce. Specs and handlers will
   reference them by name.
2. **`shared/Entities.scala`** — entity case classes (with framework
   fields), `New<Entity>` shapes, a `PatchShape[<Entity>]` per edit screen,
   `Schema` declaration. If an entity needs uniqueness, see
   `unique-keys` skill. If a command creates parent + child in one
   batch, see `tempids` skill. Per-user entities ("my tasks") declare
   `@ownedBy("ownerId")` with a required `RefTo[User]` field — NOT on
   the `New<Entity>` shape; the framework stamps it from the actor.
   Adding entities to `Schema` breaks `shared/Invariants.scala` and
   `shared/Access.scala` on purpose — declare each entity's invariants
   (`Invariant.none[E]` to opt out; capacity/quota/overlap rules go
   HERE, not in validate/handlers — see `invariants`), its read rule,
   and its write rule (`WriteRule.ownedBy[E]` for owned entities — see
   `permissions-read-policy`) in the same edit.
3. **`shared/Commands.scala`** — command spec case classes + companion
   objects extending `Authed[X]` (or `Public[X]`) with `validate(args, db: Db, clock: Clock)`
   and `optimisticHint(args, db: Db)`. An edit command takes the row as a
   `Patch` and declares `onConflict`, what happens when two people change the
   same field (`APP-CODER-AGENTS.md`, "Edits send per-field patches"); its
   page binds the form to the row (`frontend-tyrian`, "Edit forms").
   Both methods see the typed `Db`
   (cross-compiled to JS too). Use primitives and `MarcelValidator`
   for local validation; keep this method for stateful Db-dependent
   checks.
4. **`shared/repositories/<Root>Repository.scala`** — one file per DDD root aggregate
   identified in the plan. Each opens with the mandatory header
   docstring (root name, entities owned, why-together, boundary),
   then `object <Root>Repository` with the helpers handlers and pages need.
   Methods take `(using db: Db)`. Pure only — no `_!`, no `ports`. Even
   single-entity apps create one aggregate file. Add `jvm/services/<Root>Service.scala` when a
   mutation has a domain decision or more than one possible origin; handlers delegate. See
   `db-aggregates`.
5. **`jvm/effects/`** (if the app touches the outside world) — define
   one file per port: `trait Foo` + `class FooLive extends Foo derives
   Effect`. IO methods end in `_!`, pure helpers are `final`. See the
   `external-effect` skill (plus `llms`, `http-request`,
   `clock-and-random` for ready examples). Skip if the app is
   pure-domain (no SDK calls, no time/randomness).
6. **`jvm/CommandPorts.scala`** (+ **`jvm/Ports.scala`**) — fields for
   the ports the app actually uses. Sync ports go on `CommandPorts` (the
   command-handler view); async-only ports on the `Ports` superset. Empty
   case classes if none. Defaults wire the Live impl; unit tests `.copy` to
   substitute fakes. Every port added here needs a matching
   `.withPort[MyPort](new FakeMyPort)` in `test/AppPorts.scala` in the SAME
   edit — a port with no fake refuses the boot, so every scenario in the app
   stops running until it has one.
7. **`jvm/Handlers.scala`** — handler instances. For CRUD-style commands
   whose canonical events are exactly the spec's `optimisticHint`, write
   `object <X>Handler extends PureHandler(<X>Command)` — zero body, the
   framework persists the optimistic events server-side. `PureHandler`'s
   `handle` is `final`, so if you later need to call HTTP/secrets/SDKs,
   you'll get a compile error; switch the parent to `Handler` and
   override `handle`. The handler signature is
   `def handle(args, actor, ports: CommandPorts)(using db: Db)` — `db`
   arrives as a contextual parameter for `.resolve`, back-ref
   accessors, AND every `<Root>Repository.method(...)` call (so the call
   site is bare, no `using db` repeated). `ports` is positional, conventionally
   bound to `ports`. Non-trivial reads go to `<Root>Repository` from step 4 — see
   `db-aggregates`; the raw `Db` API surface is in `query-db`.
8. **`jvm/AppMain.scala`** — add every handler to the `handlers` tuple,
   written twice: in the `MarcelApp[...]` type parameter and in the
   `handlers` value. Override
   `declaredSecrets` only when the app uses secrets (see `secrets`
   skill).
9. **`js/App.scala`** — extend the `Page[M]` and `PageMsg` enums (every
   stateful Page case has `model: PageModel` and declares `extends
   Page[PageModel], PublicPage` or `extends Page[PageModel], AuthedPage`
   — compile error if either is wrong), wire `viewPublic` / `viewAuthed` /
   `updatePublic` / `updateAuthed`, and put the app's menu in `viewApp`
   with `NavLink(..., currentUrl)` per entry. See `frontend-tyrian` skill
   for the full pattern (route DSL, links, lift extensions,
   page-as-sum-type rules, warnings).
10. **`shared/AppPaths.scala`** and **`js/AppRoutes.scala`** — write each
    page's address in `AppPaths` and add its entry to `AppRoutes.table`
    (shape and order: `frontend-tyrian`, Navigation links). Pages link with
    `Link(AppRoutes.table.urlFor[Page.X](...))`. Describe the pages meant for
    people outside the app in **`shared/AppPublicPages.scala`** (same skill,
    Public pages; a landing page may be a Static page).
11. **`js/pages/<XxxPage>.scala`** — one file per `Page` case. The
    skeleton's `HomePage.scala` shows the canonical shape (Model, Msg,
    init, update, view) — copy and adapt. Pages get `db: Db`
    positionally; lift to contextual scope with `given Db = db` once
    at the top of any function that calls `<Root>Repository.method(...)`.
12. **`app.css.src` + `web/index.html`** — set the palette tokens,
    radius, font pairing, and shadows in `app.css.src`; style the pages
    themselves with type roles and utilities in their views.
    Swap the Google Fonts `<link>` or the `<html>` theme attribute in
    `web/index.html` when needed. Never edit `tailwind.config.js` or
    generated `web/app.css`; the build overwrites them. See the
    `ui-design` skill for the full ownership contract.

`.studio/app-contract.json` was already written in Phase 1 and is the
spec contract — do NOT touch it in Phase 2, except as the `app-contract`
skill's "Amending the approved contract" allows.

⚠️ **NEVER edit `project.scala` files** (root, jvm/, js/). Every build
regenerates them from the framework's templates. App-specific deps go in
`jvm/app-deps.scala` or `js/app-deps.scala` (the relevant effect
skill — `llms`, `http-request`, etc. — shows the line to add).

⚠️ **NEVER define inline pages in `App.scala`.** Each `object XxxPage`
lives in `js/pages/XxxPage.scala`. Inline definitions cause invisible
duplication when a legacy `pages/HomePage.scala` survives.

## 4. Tests (MANDATORY)

The test files already exist (`test/ScenarioSpec.scala`,
`test/CommandsSpec.scala`, `test/RuntimeSpec.scala`,
`test-js/HomePageSpec.scala`) with starter placeholders, alongside
`test/AppPorts.scala` and `test/AppScenario.scala`, which a scenario needs and
which you edit rather than recreate. Replace the placeholders with the app's
real tests following the `tests` skill.

For each new use case:
1. **ScenarioSpec**: the use case end to end, the test that proves it.
2. **CommandsSpec**: happy path + each rejection.
3. **RuntimeSpec**: command → invoke → assert state.
4. **`test-js/<XxxPage>Spec.scala`**: form Msgs + submit happy/reject.

## 5. Verification (DO NOT SHIP WITHOUT RUNNING)

⚠️ **INVIOLABLE**: before declaring done, finish the `app-contract` skill's
"Workflow": verify, tests, translation. The tests, from the app workspace:

```bash
scala-cli test . --platform jvm
scala-cli test . --platform scala-js
```

(`test` compiles first internally — don't run standalone `compile`
before `test`.)

Both MUST PASS. If any fails, read the error, fix, run again until it
passes. If you "forgot to run", the delivery is incomplete.

Common failure causes:
- JVM-only import (`java.nio`, `cats.effect`, `http4s`) in a `shared/`
  file — breaks the Scala.js cross-compile.
- Forgot framework fields (`id: RefTo[Self]`, `createdAt: Instant`,
  `updatedAt: Instant`) on an entity case class — macro fails.
- A `RefTo[X]` field not ending in `Id` — macro fails with rename
  suggestion (every ref field must follow the `xxxId` convention).
- A `RefTo[X]` field without its forward accessor `def xxx(using db: Db):
  Option[X] = xxxId.resolve` on the case class — macro fails with a
  copy-pasteable suggestion.
- A targeted entity missing its back-ref accessor (`Schema.entitiesOf`
  errors mention "no back-ref accessor 'xxx'") — add
  `def xxx(using db: Db): List[S] = db.xxx.referencing(_.fooId, this.id)`
  (where `xxx` is the schema label of `S`).
- `object HomePage` defined inline in `App.scala` instead of in
  `js/pages/HomePage.scala` — invisible duplication.
- Test not updated when a Msg changed (e.g. `Msg.NoOp` deleted but
  `HomePageSpec` still calls it).

DO NOT ship without both passing.

## 6. Closing

Tell the user what was built in terms of what the app does, which secrets it
still needs (`secrets` skill), and how its first administrator gets in
(`users-and-auth` skill, "Bootstrapping the first user").

## Reminders specific to bootstrap

- **English in all code and in `app-contract.json`.** When the user
  describes things in another language, translate (funcionário → employee).
- **PascalCase entities, `<Verb><Subject>Command` + `<Verb><Subject>Handler`
  pair.** Drop `Command` before appending `Handler` (so the pair reads
  `XxxCommand` + `XxxHandler`, NOT `XxxCommandHandler`).
- **Inverse-ref for 1:N** (the N side has a `RefTo[Parent]`; never
  `list<X>`). The N side names the field `<parent>Id` (e.g.
  `projectId: RefTo[Project]`) and declares `def project(using db: Db):
  Option[Project] = projectId.resolve`. The 1 side declares the
  back-ref `def <pluralN>(using db: Db): List[N] = ...` (the macro
  errors with the right name and a suggested body if missing). To
  create parent + child in one batch, see `tempids`.
- **Many-to-many uses a join entity**, not `List[RefTo[X]]` (not yet
  supported). Pattern: `case class PostTag(id: RefTo[PostTag], ...,
  postId: RefTo[Post], tagId: RefTo[Tag])` with the two forward
  accessors.
- **NEVER mint a UUID by hand** (`java.util.UUID.randomUUID()` is
  UUIDv4, not UUIDv7). Use `RefTo.temp[E]()` for forward references.
- **NEVER invent a string-key field parallel to `id`** — `id` IS the
  key.
- **Framework system entity names are taken** (`User` and the others in
  `create-entity` Reminders).
