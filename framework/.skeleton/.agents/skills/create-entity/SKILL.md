---
name: "create-entity"
description: "Use when adding a new type of thing the app should remember (e.g. 'create a type X', 'add the concept of Y', 'I need to record Z'). Covers the full flow: shared/Entities case class + New<E> shape, optional companion mixin for X.create shorthand, Schema update, command spec + handler (Patch edits, entity.update / entity.delete), registration in AppMain, frontend page if main entity, app-contract.json, and tests."
---

# create-entity

**When to use**: Add a new type of thing (entity) to the app. Use it
when the user asks "create a type X", "add the concept of Y", "I need
to record Z" or similar. To evolve an existing entity (add a field,
rename, etc.), use the `add-field` skill instead.

## First: is this a thing the app REMEMBERS?

A concept the app *computes* from existing state — current availability,
a computed total, a ranking, an eligible option — is NOT an entity: it
gets no Schema entry and no log rows. Model it as a shared value object
(a `case class` named by the domain's own word) whose values a
`<Root>Repository` method computes and returns (see the `domain-validation` skill, "Name the
domain's nouns", and the `db-aggregates` skill). Use this skill when the
app must WRITE and hold rows — durable, or `@ephemeral` live state.

## Record kinds: choose the entity's mutability first

**An entity that represents a fact, commitment, or transaction must be immutable and semantically
self-contained.** Inversely, an entity may be mutable only when it represents current replaceable
state, an ephemeral operational projection, or one explicitly declared lifecycle field.

Every AppContract v13 entity declares one kind:

- `current-state`: replaceable truth about now. Examples: `Product` is the current catalog entry;
  `UserProfile` is the user's current profile; `BookingOccupancy` is the current owner of an active
  slot. Ordinary updates are allowed.
- `immutable-record`: something that happened or was accepted. Examples: `PaymentReceipt` records
  a completed charge; `SubmittedAnswer` records one submission; `OrderItem` freezes the purchased
  name, quantity, and price. Correct mistakes by appending a correction/reversal/superseding record,
  never by rewriting the original.
- `lifecycle-record`: fixed business terms plus one controlled lifecycle field. Examples: a
  `Booking` freezes service, price, duration, professional, customer, and time while only `status`
  transitions; an `Order` freezes accepted customer/items/total while only `status` transitions;
  a `Ticket` freezes its submitted terms while only its workflow state transitions. If terms must
  still be edited, keep a separate `current-state` draft and create the lifecycle record only when
  it is submitted/accepted.

Creating another entity is a no-brainer, not a modeling failure. Prefer many small entities with
one temporal meaning over one row with exceptions. Drafts, current pointers, assignments,
corrections, captures, attempts and submissions are first-class entities whenever that keeps
records immutable. Show who changed a record, and its past states, from its history.

For every reference held by an immutable or lifecycle record, choose its meaning explicitly:

- `identity`: the record only needs the stable identity. Use it for `submittedById` when the actor
  identity matters but today's display name is not a historical term.
- `capture`: copy named source fields into the record at creation. A `Booking.serviceId` should
  capture `Service.name`, `duration`, and `priceCents`; later catalog edits must not change the
  booking receipt. The runtime canonicalizes captured values from the source row before append.

A lifecycle transition with independent business meaning should atomically create an immutable
fact that carries what history cannot. For example, cancelling a booking transitions
`Booking.status` and creates exactly one `BookingCancellation(bookingId, reason)`. The framework
rejects a missing, duplicate, mutable, or wrong-subject fact, and stamps the from and to fields a
fact declares. A plain transition needs no fact: who moved it, when, and from which state come
from the record's history.

Durable records default to `Restrict` references. Do not `Nullify` their references or
cascade-delete them. Archive/deactivate the referenced current-state row, or remove a separate
current-state index such as `BookingOccupancy`. Ephemeral entities are an orthogonal durability
choice: an ephemeral answer can still be immutable while it exists.

The writer enforces the kinds from `shared/ContractPolicies.scala` on every app
write: it rejects an update to an immutable record, a change to a lifecycle
record's frozen terms, and a delete of an immutable record or of a lifecycle
record outside its deletable states. Current-state rows stay deletable, and
trusted migrations bypass these checks.

### Model discrete changes as immutable facts

Choose from the domain meaning of the change:

- Use `current-state` when the row is the latest editable description or configuration and prior
  values do not define today's domain state: a `Product` catalog entry, `UserProfile`, or settings
  row.
- Use an `immutable-record` when the current value is the fold of separately nameable,
  attributable occurrences. Store one row per occurrence and derive the current value in the root
  aggregate's `<Root>Repository` (the `db-aggregates` skill).

For tic-tac-toe, store `Move(gameId, cell, playerId)` and derive
`GameRepository.board(gameId)`. `@uniqueKeys("gameId", "cell")` carries the rule that a cell can be
claimed at most once. For a balance, store `LedgerEntry` rows; for a score, store `ScoreEvent`
rows; for stock, store `StockMovement` rows. Add `@uniqueKeys` only when the domain supplies a real
at-most-once key, such as `(provider, externalTransactionId)` or a game's `playId`. Two ledger
entries may have the same account and amount, and one participant may receive the same points more
than once.

Persisting a board before/after snapshot and diffing it in a handler to infer the move is a
modeling warning: make the `Move` the stored fact and compute the board from moves. Uniqueness only
prevents duplicate domain keys. Apply the [`db-aggregates`](../db-aggregates/SKILL.md#validation-versus-authoritative-enforcement)
enforcement guidance to turn order, winner, move legality, stock bounds, and other domain rules.

Using the record-kind distinctions above, inspect every candidate `current-state` value. For each
one, either confirm that it is replaceable state or define its immutable fact rows and name the
root Repository fold. Justify every `@uniqueKeys` on those facts with its at-most-once business
rule, and account for the remaining domain rules through the `db-aggregates` guidance.

## Step 0 — Start from the scaffold output

Phase 2 starts with `marcel app scaffold` (`app-contract` skill, "Workflow").
It deterministically emits every safe, net-new declaration described by
`.studio/app-contract.json`:

- entity + `New<E>` + Schema membership + RefTo accessors/back-refs;
- exhaustive read/write policy and invariant entries;
- exact create/update/delete specs, optimistic hints, `PureHandler`s, and
  `AppMain.handlers` registration when the contract fully determines them;
- literal lifecycle state machines, including multi-source transitions, when enum and
  access metadata are mechanically complete;
- compile-safe page and test shells carrying contract refs for implementation.

The scaffold adds no import to a file that already exists: a framework name it writes there that
the file does not import fails the compile until the file imports that name's subpackage (each
area of the framework's `API-CHEATSHEET.md` states its import; the framework reference's "Skill
router" says where to find it).

Read the scaffold's report and the generated files already present in the
workspace; do not recreate their boilerplate. Owner/custom/scoped access, rule-bearing
commands, external effects, queries, page routing/content, tests, and other
non-mechanical behavior remain marked `marcel-pending` and unregistered.

Fill only those pending/business-specific parts: validation, real invariants,
custom handlers/effects, page wiring, and tests. If you intentionally add a
new contract-shaped declaration during implementation, run `marcel
app scaffold` again.
When finishing a generated test or lifecycle shell, remove its
`marcel-pending` line but preserve the adjacent `marcel-contract-test` or
`marcel-contract-lifecycle` marker so later `marcel app scaffold` runs do not recreate it.

Run the tests in Verification after filling in. The sections below
document the shapes the scaffolder emits — read them when adjusting.

## Where it touches

```
shared/Entities.scala     entity case class (extends Entity[Self] + derives MarcelEntity)
                            + New<E> input shape + Schema update + optional
                            `object <E> extends MarcelEntityCompanion[<E>]` for the
                            `<E>.create(New<E>(...))` shorthand
shared/Commands.scala     CommandSpec args + companion object (validate + optimisticHint)
shared/Errors.scala       entries for any rejection codes the spec produces
shared/repositories/<Root>Repository.scala
                          extend an existing aggregate OR create a new one (see
                            `db-aggregates`). Mandatory — every entity belongs
                            to exactly one root aggregate file.
jvm/services/<Root>Service.scala
                          add/update for non-trivial authoritative mutations
jvm/Handlers.scala        handler instance(s)
jvm/AppMain.scala         handler registration in the `handlers` tuple
.studio/app-contract.json    one UC per user-visible action (see `app-contract` skill)
js/pages/<E>Page.scala    if main entity, or auxiliary with its own page (Tyrian)
js/App.scala              same condition: wire the page (Page enum + tier marker, PageMsg, router, viewPublic/viewAuthed, updatePublic/updateAuthed)
```

## Discovery (before touching a file)

Settle these with the user, in their language, unless the request answers them:

- **Which record kind does it have?** Use `current-state` only for replaceable truth about now;
  `immutable-record` for a fact/commitment/transaction; `lifecycle-record` for frozen terms plus
  one controlled state field. Creating separate drafts, facts, corrections, assignments, or
  current indexes is cheap and preferred to mutation exceptions.
- **What user-data fields does the thing have?** Free text. Remember
  `id`/`createdAt`/`updatedAt` are framework-managed, never asked of
  the user.
- **What is the type of each field?** Prefer domain primitives when
  an invariant is obvious: `NonEmptyString`, `Email`, `UrlString`,
  `Slug`, `MinLengthString[N]`, `MaxLengthString[N]`, `PositiveInt`,
  `NonNegativeInt`, `PositiveLong`, `NonNegativeLong`,
  `BoundedInt[min, max]`, `MoneyCents["USD"]`, and `PositiveDuration` or
  `NonNegativeDuration` for a length of time (never a `Long` of
  minutes). Fall back to raw
  `String`, `Int`/`Long`/`Double` only when there is genuinely no
  narrower domain meaning. Also map to: `Boolean`,
  `java.time.LocalDate`/`Instant`/`LocalTime`/`YearMonth`, an interval
  type for a span of time, sealed enum,
  `RefTo[Other]` (field name MUST end in `Id` — e.g. `ownerId`, see
  "RefTo conventions" below), `Option[T]` for optional. List-refs
  (`List[RefTo[X]]`) are not yet supported — for many-to-many model a
  join entity (e.g. `PostTag(postId, tagId)`).

  After a framework upgrade, if a `UrlString("...")` literal fails to compile
  as not an absolute http(s) URL, or a URL that worked before now fails with
  `INVALID_URL`, follow `UPGRADING-STRICT-URLS.md` beside this skill.

  **PROHIBITED: `String` for dates, times, or moments-in-time.**
  - Calendar date (no time-of-day component) → `java.time.LocalDate`.
  - Calendar month with no day (a billing month, a reporting period) →
    `java.time.YearMonth`.
  - Specific moment in time (appointment, scheduled run, audit
    timestamp, deadline) → `java.time.Instant`. ONE field, not two.
  - A span of time → ONE interval field (`DateTimeInterval`,
    `DateInterval.Inclusive` or `.Exclusive`, `MonthInterval.Inclusive` or
    `.Exclusive`, `TimeOfDayInterval`), never a start
    field plus an end field. A same-day booking whose hours the person
    picks is `date: LocalDate` plus `hours: TimeOfDayInterval`, unless a
    temporal rule or `min-time-before` anchors on it: then it is one
    `DateTimeInterval`. The `time-and-intervals` skill has the rule.
  - "Date + time of day" combos — model as a single `Instant`
    (`scheduledAt: Instant`), NOT `date: String, time: String`.
    Combining into `Instant` is the correct shape, not a workaround. The
    frontend can split for input if needed and combine on submit.
    `LocalTime` exists, but is only a RECURRING wall-clock time of day
    (a reminder at 09:00) — never store an event's moment as
    `LocalTime`, and never do interval/duration math with it
    (`LocalTime.plusMinutes` wraps past midnight and corrupts
    business-hours / overlap checks). Recurring hours are one
    `TimeOfDayInterval` field (`openingHours`); a lone recurring time of
    day is a `LocalTime` field (`remindAt: LocalTime`). Duration math
    always stays on `Instant`; see the `time-and-intervals` skill
    for the full rule.
  - This rule has no exceptions for "first version" or "the user types
    it freeform". If a field semantically represents when something
    happens, it has a typed primitive. If it's a label or rule
    (`"summer 2025"`, a cron expression), the field name shouldn't be
    `date` or `time` — call it `seasonLabel` / `cronExpression` and
    state in the entity docstring that it's a description, not a
    moment.
- **Which are required?** Default to required if in doubt.
- **Does any field (or combo) need to be unique?** If yes, see the
  `unique-keys` skill — the entity gets `@uniqueKeys(...)` and the
  handler does NOT carry the check.
- **Is there a rule constraining multiple rows together?** Capacity or
  limit per parent ("max N guests per table"), one-active-per-group,
  stock/quota sums, no-double-booking, cross-row consistency. If yes,
  see the `invariants` skill — the rule is declared in
  `shared/Invariants.scala` and the handler/`validate` does NOT carry
  the check.
- **For every ref field, what should happen when the target is
  deleted?** Defaults are usually right — required `RefTo[X]` defaults
  to `Restrict` (block the delete), optional `Option[RefTo[X]]`
  defaults to `Nullify` (clear the ref). Override only when neither
  default fits. Most common override: `OnDeleteRule.Cascade` when the
  child has no meaning without the parent (cart item without cart,
  order line without order). Declare with class-level
  `@onDelete("fieldName", OnDeleteRule.Cascade)`. See the
  `entity-refs` skill for the full rules and compile-time checks.
- **Who may see and who may mutate rows of this thing?** Both policies are
  exhaustive — read rule AND write rule in `shared/Access.scala` in the same
  edit (the macros fail the build if you forget). For per-user rows ("my
  tasks"), declare `@ownedBy("ownerId")` on the entity — the field is a
  required `RefTo[User]` that the framework stamps from the logged-in actor on
  create (it must NOT appear on `New<E>`), and `WriteRule.ownedBy[<E>]` makes
  the writer reject any cross-user mutation. If a user reference is *picked*
  by someone (assignee, approver), it is ordinary domain data instead: plain
  field, carried in args, gated with `WriteRule.assignedTo`/custom rules. See
  `permissions-read-policy`.
- **What actions does the user perform with this thing?** (create / edit
  / delete / custom command).

After the answers, follow the `app-contract` skill's "Workflow". In
`.studio/app-contract.json`, capture the new entity:

- Add the entity to `model.entities` with a stable ID, English ContractText,
  exact Scala `ref`, ordered typed fields, and policy/lifecycle metadata.
- Add a domain (or extend the existing single-domain `cases` list)
  with a `view-<plural>` navigation UC (page) and a `create-<entity>`
  command UC (plus any other commands the user described: update,
  delete, custom actions).
- Add rules for any invariants the user named.
- If the entity has named lifecycle states, add `model.enums`, structured
  lifecycle transitions, and a `state-machine` diagram.

That skill also has the v13 AppContract shape and naming conventions.

## Application

Edit each skeleton file replacing its TODOs/placeholders. **The
comments in `shared/Entities.scala`, `shared/Commands.scala`,
`jvm/Handlers.scala` and `jvm/AppMain.scala` explain the conventions** —
don't re-derive them.
Order:

1. **`shared/Entities.scala`** — entity case class with framework
   fields, `extends Entity[<E>]`, and `derives MarcelCodec,
   MarcelEntity` (NOT `Codec.AsObject` — see "Custom timestamps"
   below). Add `New<E>` input shape (no framework fields).
   Optionally declare `object <E> extends MarcelEntityCompanion[<E>]`
   to enable the `<E>.create(New<E>(...))` shorthand. Update the
   `Schema` (named tuple ≥2 entities, case class for 1). For a
   parent-creates-child pattern in a single command, see `tempids`.
   An edit of fields a person types takes a `Patch` of a shape declared
   here, `case class TaskDetails(...) extends PatchShape[Task] derives
   PatchSchema`, named for what the edit screen shows, and its command
   declares `whenDataChangedSinceSeen`: what happens when two people change
   the same field (`edit-patches` skill).
   `entity.update(_.copy(...))` is for values the command decides itself
   and for the whole value a create-or-update command writes, and
   `entity.delete` deletes.
2. **Decide the aggregate home for the new entity** (see
   `db-aggregates`). Two cases:
   - **Joins an existing aggregate** (e.g. the new `ChatMessage` joins
     the `ChatThread` aggregate because it has no independent lifecycle):
     open `shared/repositories/<Root>Repository.scala`, update the header docstring
     "entities owned" line, and append any new `<Root>Repository` helpers the
     spec/handler/page will need.
   - **Is itself a root** (independent lifecycle): create
     `shared/repositories/<E>Repository.scala` with the mandatory header (root name,
     entities owned, why-together — for a single-entity aggregate write
     "single-entity aggregate; no children yet"), then `object <E>Repository`
     with the helpers. Even one-entity aggregates get their own file.
3. **`shared/Errors.scala`** — `val` for each rejection code the spec
   will produce, or `def` when the error carries a value.
4. **`shared/Commands.scala`** — `case class XCommand(...)` (args) +
   `object XCommand extends Authed[XCommand]` (or `Public[XCommand]`) with
   `validate(args, db: Db, clock: Clock)` (returns `List[OperationError]`) and
   `optimisticHint(args, db: Db)` (returns `List[EventDraft]`). Both
   methods see the typed `Db = TypedDb[Schema]` (cross-compiled to JS
   too), so `db.projects.find(args.projectId)` works directly. Non-trivial
   reads call `<Root>Repository.method(...)` from step 2. Put field/local
   object validation in primitives and `MarcelValidator` on the args
   companion; reserve `validate(args, db, clock)` for stateful checks that
   need the current Db.
5. **`jvm/services/<Root>Service.scala` + `jvm/Handlers.scala`** — put domain decisions, draft
   creation, and narrow effect orchestration in the root Service. `object XHandler extends Handler(XCommand)`
   with `handle(args, actor, ports: CommandPorts)(using db: Db)` returning
   `Either[OperationError, List[EventDraft]]` (synchronous). The
   `using db: Db` binds the typed db both as a contextual instance (for
   `.resolve` / back-ref accessors AND every `<Root>Repository.method(...)`
   call — the call site is bare) AND as a regular `val` (for direct
   calls like `db.projects.find`). Non-trivial reads go to `<Root>Repository` from
   step 2; the raw `Db` API surface is in `query-db`. The handler delegates the operation to the
   Service and only adapts typed input/proof/errors. The `ports`
   parameter is the effect registry — only relevant when the handler
   interacts with the outside world; for pure-domain handlers, ignore
   it. See `external-effect`.
6. **`jvm/AppMain.scala`** — add the handler to the `handlers` tuple,
   written twice: in the `MarcelApp[...]` type parameter and in the
   `handlers` value.
7. **`shared/Access.scala` + `shared/Invariants.scala`** — adding the
   entity to `Schema` breaks all three exhaustive declarations on
   purpose. Add the entity's read rule, its WRITE rule
   (`AppWritePolicy` — `WriteRule.ownedBy[<E>]` for `@ownedBy`
   entities, see `permissions-read-policy`), and its invariants — or
   `Invariant.none[<E>]` — in the same edit. Any
   capacity/limit/overlap rule the user stated goes here, NOT in
   `validate`/handler (see `invariants`). Mutation-time policies that existing rows need not
   satisfy use a JVM `WriteConstraint`; keep shared `validate` too when the frontend needs
   fail-fast feedback.

⚠️ **Do NOT import `cats.effect.*`, `java.nio.*`, or `http4s.*` in
`shared/`** — breaks the Scala.js cross-compile. JVM-only code lives in
`jvm/`.

## Update the Tyrian frontend (MANDATORY if main entity)

If the new entity is a "main thing" (e.g. `employee`, `order`, `task`),
the frontend has to display + create it. If it's auxiliary (relational
link), it usually appears in the parent's page, or in its own page under the parent's
route (`/projects/:projectId/members`; `app-contract`, `navigation`).

For a main entity, or an auxiliary one with its own page:

1. **Create `js/pages/<E>Page.scala`** in its own file (NEVER inline in
   App.scala — see `frontend-tyrian` for why). The skeleton's
   `js/pages/HomePage.scala` shows the canonical shape: own
   `Model`/`Msg`/`init`/`update`/`view`. Copy-and-adapt: replace the
   placeholder Msg case with a `CommandFormHandle` + Submit; declare
   `newX: CommandFormHandle[Schema, AuthContext, CreateXCommand] =
   CreateXCommand.form.clearOnConfirm` in the Model. `FormUi.input` and
   `phone` emit `Input.Observation`; carry it in the Msg and apply it with
   `m.newX.setInput(field, observation)`. Specialized controls use their
   own typed editing operations. Submit with `val (form, out) =
   m.newX.submit(viewer.actor, db, authContext)`. An edit form is
   `EditXCommand.form.editing(_.x, xId)`, read through `bind(db)`
   (`frontend-tyrian`, "Edit forms"). Validation +
   per-field errors + the submit lock live on the handle; the shell
   completes the lifecycle (see `frontend-tyrian` for the pattern).
   Button-shaped commands (delete/toggle) use `ActionHandle`
   (`DeleteXCommand.action`).

2. **Wire the page in `js/App.scala`**: add the `Page.<E>` case with its
   `model` field and auth tier (`extends Page[<E>Page.Model], PublicPage`
   or `extends Page[<E>Page.Model], AuthedPage` — most entity pages are authed), the matching
   `PageMsg.<E>` case, the address in `shared/AppPaths.scala` and the entry in
   `AppRoutes.table` in `js/AppRoutes.scala` (shape: `frontend-tyrian`,
   Navigation links — forgetting it is a compile error), links to the page as
   `Link(AppRoutes.table.urlFor[Page.ItemDetail](item.id))`,
   the `lift` extension block,
   and the view/update arms in the tier's dispatch
   (`viewAuthed`/`updateAuthed` for authed pages). The skeleton has
   commented `// TODO: ...` arms showing exactly where each piece goes
   — pattern-match on those.

For typed DB access in the page (e.g. `db.employees.all`,
`db.employees.find(...)`), see `query-db`.

## Tests (MANDATORY)

After implementing, replace the placeholder tests in
`test/CommandsSpec.scala`, `test/RuntimeSpec.scala`, and (if you added
a page) `test-js/<E>PageSpec.scala`. Pattern: one test per spec
rejection + happy path; one test per use case for runtime; one test
per page Msg for the page spec. Full templates in the `tests` skill.

## app-contract.json (MANDATORY)

Every user-visible action gets a strict domain `cases[]` entry. Commands
declare ordered typed args, access, structured effects, and rule IDs;
navigation declares an exact route plus entity/use-case ID references.

## RefTo conventions (mandatory; macro lints both directions)

**Field naming.** Every `RefTo[X]` (or `Option[RefTo[X]]`) field ends
in `Id`. The framework's `id: RefTo[Self]` is the only exception. The
macro errors at compile time with a rename suggestion otherwise.

**Forward accessor.** Every ref field needs a 1-line resolver method
on the same case class. `derives MarcelEntity` lints this and emits a
copy-pasteable suggestion if missing:

<!-- compile-check -->
```scala
case class Purchase(
    id: RefTo[Purchase], createdAt: Instant, updatedAt: Instant,
    buyerId: RefTo[User]
) extends Entity[Purchase]
    derives MarcelCodec, MarcelEntity:
  def buyer(using db: Db): Option[User] = buyerId.resolve
```

`.resolve` works on `RefTo[X]`, `Option[RefTo[X]]`, `List[RefTo[X]]`.

**`RefTo[User]` is exempt from the back-ref rule** (and User is NOT in
your Schema). `User` is a `@systemEntity` the runtime resolves on its
own — so `buyerId: RefTo[User]` needs only the forward accessor above,
never a back-ref on `User` (which you can't edit). Caveat: the forward
accessor resolves server-side only — system rows never reach the client,
so `buyerId.resolve` is always `None` in shared/Tyrian view code. Read
owner data in the handler, or denormalize what the UI needs.

**Back-ref accessor.** Whenever an app entity `S` has a `RefTo[T]` field
targeting another **app** entity `T`, `T` must declare a back-ref method
named after the schema label of `S`. `Schema.entitiesOf` lints this:

<!-- compile-check-skip: declares its own Schema, which the snippet fixture already owns -->
```scala
type Schema = (posts: Post, comments: Comment)

case class Post(id: RefTo[Post], createdAt: Instant, updatedAt: Instant, title: String)
    extends Entity[Post] derives MarcelCodec, MarcelEntity:
  // schema label for Comment is "comments" → accessor name
  def comments(using db: Db): List[Comment] =
    db.comments.referencing(_.postId, this.id)
```

If `S` has 2+ refs to the same `T`, declare one explicit accessor per
field on `T`, named `<field-without-Id><S>s` — the lint matches these
**exact** names (declaring them clears it; other names won't). E.g. a
`Match` with `homeTeamId`/`awayTeamId: RefTo[Team]` requires `Team` to
declare `def homeTeamMatchs` and `def awayTeamMatchs`.

## Timestamps: `Instant`, NOT `Long`

**Every point in time is a `java.time.Instant`** — the framework-managed
`createdAt` and `updatedAt` and every timestamp you declare:

<!-- compile-check -->
```scala
case class Consultation(
    id: RefTo[Consultation], createdAt: Instant, updatedAt: Instant,
    scheduledAt: Instant,
    cancelledAt: Option[Instant]
) extends Entity[Consultation] derives MarcelCodec, MarcelEntity
```

NOT `scheduledAt: Long`. Storage stays epoch millis under the hood
(`MarcelCodec` maps `Instant ↔ Long` automatically), but the case-class
type carries domain meaning, plays well with `ports.clock.now_!()`, and
the handler manipulates `Instant`s directly instead of doing
`System.currentTimeMillis` math.

**Codec derive: always `MarcelCodec`, never `Codec.AsObject`.**
`MarcelCodec` is the framework's wrapper that injects the
`Instant`-as-epoch-millis codec at derivation time, so `Instant` fields
just work. With `Codec.AsObject`, circe's default ISO-8601 codec wins
silently and the entity passes compile but fails `EntitySchemaCheck` at
boot with "encoder produced string, FieldDef.DateTime expects a JSON
number". The `MarcelEntity` macro's error message names `MarcelCodec`
if you forget the derive.

Apply the same rule to command-arg case classes and `New<E>` input
shapes — they `derives MarcelCodec` (drop-in replacement, single
identifier change vs the legacy `Codec.AsObject`).

## Reminders

- **`PascalCase`** for entity case class (`Project`); the macro
  lowercases the first letter for the `EntityName` (`"project"`).
- **Framework system entity names are taken**: `User`, `UserCredential`,
  `AppMembership`, `AccessApplication`, `BuilderBootstrap`,
  `MigrationRecord`, `TrackedEffect`, `TrackedJob`. An app entity that reuses one with a
  different shape fails boot; app-specific user data goes in a
  `UserProfile` entity.
- **`<Verb><Subject>Command`** + **`<Verb><Subject>Handler`** pair —
  drop `Command` before appending `Handler`. So
  `CreateProjectCommand` + `CreateProjectHandler`, NOT
  `CreateProjectCommandHandler`.
- **`New<E>`** for create input; a patch shape named for what the edit
  screen shows (`TaskDetails`) for edits, one per edit screen.
- **Reserved entity method names**: a `derives MarcelEntity` case class
  cannot declare its own `update` or `delete` method — those names belong
  to the framework extensions on `Entity[Self]`. Use `updateXxx` /
  `deleteXxx`. The macro rejects collisions at compile time.
- **1:N via inverse-ref** (the N side has a `RefTo[Parent]`); never
  `list<X>`. The parent declares `def <pluralN>(using db: Db): List[N]`
  — see "RefTo conventions" above.
- **The same `validate` runs on backend AND frontend** — every error
  message must be friendly enough to show the user.
- **`validate` and `optimisticHint` see `Db = TypedDb[Schema]`** (not
  `RawDb`). Cross-compiled to JS, so the same code runs on both sides.
- **`optimisticHint` MUST mirror the events the handler persists — this
  is what makes the change appear in the UI instantly.** A create returns
  the SAME draft its handler returns: `List(<E>.create(New<E>(...)).draft)`.
  An edit returns `List(EventDraft.updateEntity(args.task))`, an update the
  command decides `List(row.update(_.copy(done = true)).draft)`, and a
  delete `List(row.delete)`. `Entity.create` / `entity.update` / `entity.delete`
  all cross-compile and link under Scala.js (the tempid is minted JS-safely
  by the framework), so the same builders run client-side for the preview
  and server-side for the canonical events. An empty `optimisticHint` on a
  create/update/delete is almost always a BUG: the row silently won't show
  until the server round-trips. (When the spec's optimisticHint and the
  handler's events are identical — the usual CRUD case — drop the handler
  body entirely and use `object <E>Handler extends PureHandler(<E>Command)`
  so the two can never drift.)
- **Return `Nil` from `optimisticHint` only when the events genuinely
  cannot be predicted client-side** — they depend on a server effect
  result (an LLM reply, a charge confirmation, a server-authoritative
  value). Even then, return the predictable part (e.g. the user's own
  message in a chat command) and let the handler add the rest; the
  server's real events reconcile on commit.
- **Do not call `java.util.UUID.randomUUID()` (or any `java.security.*`)
  directly in `shared/`** — those pull in `SecureRandom`, which does not
  link under Scala.js. Mint tempids only through `RefTo.temp[E]()` /
  `Entity.create` (the framework fills them JS-safely).

## Verification

Finish the `app-contract` skill's "Workflow" (translation, `marcel build`).
If only the server compiles, you imported something JVM-only in a `shared/`
file.

## Closing

Describe the result to the user in plain words, in their language — don't
name files or identifiers.
