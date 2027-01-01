# Marcel framework — agent reference

This is the framework's reference for whoever writes this app. The rules for
one subject live in its skill, `.agents/skills/<name>/SKILL.md`: the "Skill
router" says which one to read. Read one skill per command, since an agent's
tools cut long output in the middle.

> The framework's numbering restarted at 0.0.1: an upgrade guide
> (`UPGRADING-*.md`) that names release 48 to 118 is about one older
> than 0.0.1.

## Worldview

- **The append-only event log (SQLite, `data/app.db`) is the only source
  of truth.** In-memory state is a deterministic projection of the log.
- **Single serialized writer with fsync per transaction.** Concurrency
  cannot corrupt the log.
- **Every entity case class declares three framework fields** as
  ordinary fields: `id: RefTo[Self]`, `createdAt: Instant`, `updatedAt:
  Instant`. The runtime mints id on create, sets/bumps timestamps; the
  macro fails compile if any is missing or has the wrong type. Apps
  read `user.id`, `user.createdAt` directly — there is no `Entity[T]`
  wrapper. **Every point in time is a `java.time.Instant`**, framework
  timestamps and the ones you declare (`dueAt`, `scheduledAt`,
  `publishedAt`, …) alike — never `Long`. Storage is epoch millis
  (`MarcelCodec` maps `Instant ↔ Long` automatically).
- **Always `derives MarcelCodec, MarcelEntity`** on the entity, never
  `Codec.AsObject` — the macro fails compile if you forget. Same rule for
  command-arg case classes and `New<E>` shapes (`derives MarcelCodec` —
  single derive, drop-in for `Codec.AsObject`).
- **`Db` (= `TypedDb[Schema]`) is an immutable typed view** of the
  world at a point in time. The handler signature is
  `def handle(args, proof, ports)(using db: Db)`: `proof` is what the
  command's `access` rule proved (`User` for an `Authed` command, `Unit`
  for a `Public` one) and `ports` its effect ports. `db` arrives as a
  contextual parameter, so it is in implicit scope for `.resolve` and
  back-ref accessors AND directly available for `db.projects.find(id)`.
  `db.<label>` exists only for labels in your `Schema`; read the system
  entity `User` with `db.view[User]`. Specs receive it as a plain
  parameter: `validate(args, db: Db, clock: Clock)` (`import marcel.effects.Clock`).
- **`db.projects.all` default-sorts by `createdAt`** ascending (oldest
  first), with `id.value` as tiebreaker. Sort explicitly when you want
  a different order.
- **`db.projects.where(...)` takes a query, not a test of a row.** In
  `db.tasks.where(_.projectId == project.id)`, `_` is the entity's columns, in a
  DSL built on kyo-sql. The field comes first (`_.id.in(ids)`, never
  `ids.contains(_.id)`), and never reaches other Scala code. `query-db` lists
  what a filter can say; `.all.filter(...)` takes any other test. Both belong in
  a Repository, never in a handler or a page.
- **`@unbounded` is for when ONE viewer's visible set is unbounded —
  not when the global table grows.** Feeds, chat logs, notifications: the
  client never holds the whole collection — pages read hydrated slices
  (`db.messages.referencing(_.channelId, ref)`, `.latest(n)`, `.find(ref)`)
  returning `Slice`/`SliceOne` with an explicit `Pending` state. On the JVM,
  `db.messages.asFull.find(ref)` reads the complete projection and returns
  `Option`. An owner/tenant-scoped collection that stays human-scale per
  viewer stays **instant** even though rows accumulate globally. Default
  instant when unsure. See the `partial-entities` skill before switching
  to `@unbounded`.
- **Refs are typed and named with an `Id` suffix.** Storage holds
  `chatId: Option[RefTo[ChatThread]]`; the resolved view is
  `def chat(using db: Db): Option[ChatThread] = chatId.resolve`. The
  framework lints both directions (`entity-refs` skill)
  and emits copy-pasteable error messages when an accessor is missing.
- **Pure DB queries live in `shared/repositories/<RootAggregate>Repository.scala`.** One
  file per DDD root aggregate, exposing `object <Root>Repository` with
  `(using db: Db)` methods. The contextual `db` already in scope in a
  handler propagates automatically (the call site is bare:
  `ChatThreadRepository.messages(threadId)`). A Repository is read-only despite its conventional
  name: never add `save`/`update`/`delete`. Mandatory header docstring
  captures which entities the aggregate owns and why they belong
  together. See `db-aggregates`.
- **Authoritative domain writes live in `jvm/services/<Root>Service.scala`.** A root Service owns
  domain decisions, draft creation and narrow effect orchestration; commands, jobs, event handlers
  and migrations reuse it. Handlers are adapters that receive typed input/access proof, call the
  Service, and return/translate its result. A Service is required when a mutation is non-trivial,
  has a blocking rule, or can originate from more than one path.
- **Replay is deterministic and never re-executes external effects.**
- **Events are JSON; framework and generated code are typed.** Conversion happens at the
  boundaries. `marcel app events` prints the stored events, which a SQLite tool cannot show.
- **App authorization is explicit.** Every app entity must be listed in
  `AppReadPolicy.rules` with `ReadRules.exhaustive`, including public
  and hidden entities. Every app command must declare `access`; use
  `AccessRule.public` only when the command is truly public. When you
  add an entity or command, decide its access in the same edit.

## Skill router

Before any non-trivial change, identify which skill applies and read
its body.

> Need a framework **signature** (a primitive, `CommandSpec`/`Handler`
> shape, a `TypedDb` query, `EventDraft`, `RefTo`, a `marcel.ui.*`
> component, the Migration/access/invariant DSL)? In the `framework/`
> directory of the Marcel SDK or framework repository, find its area in the
> index `API-CHEATSHEET.md` and read that one area file, or run
> `rg <Symbol>` on its `api-cheatsheet/` directory. Open raw source only
> for a worked example you can't reconstruct from the signature, reading a
> single targeted range; the SDK has the sources in `shared/` and `js/`,
> not in `jvm/`.
> Signatures come from these files, never from
> decompiling framework artifacts (`javap`, jar contents, `.class`/`.tasty`).
> For a Tyrian, Scala, Scala.js or Scala CLI API, read
> `.agents/skills/frontend-tyrian/references/library-docs.md`.

| User request                                                              | Skill              |
|---------------------------------------------------------------------------|--------------------|
| "I want an app for X", first message with empty app                       | `bootstrap-app`    |
| "Create a type X", "Add the concept of Y"                                 | `create-entity`    |
| "Add field X in Y", "Y also needs to store Z"                             | `add-field`        |
| A field that is a `RefTo`, or what happens to children when a row is deleted | `entity-refs` |
| Field types, value objects, input validation, or which mechanism holds a rule | `domain-validation` |
| Any date, time, period, duration, booking span or opening hours | `time-and-intervals` |
| A command that saves what a person edited on a row, or creates it if missing | `edit-patches` |
| Who changed what and when, change log, audit trail, previous values | `entity-history` |
| Reading data inside a handler (`db.<entity>.all`, `find`, `where`, …)     | `query-db`         |
| Non-trivial query/transformation, including any value computed from data the page holds, or deciding which file owns it | `db-aggregates` |
| Value computed from app data the reader does not fully hold (a `live-query` use case) | `live-query` |
| Read through an external service, a secret or a port (an `external-query` use case) | `server-query` |
| Any handler that touches the outside world (SDK, HTTP, file, clock, random) — start here | `external-effect`  |
| Whether a reaction runs in the command handler, after its commit or on the page; what makes a command run again | `reactive-logic` |
| "Fetch X from URL", "POST/PUT/PATCH/DELETE to API X"                      | `http-request`     |
| Calling an LLM (chatbot, AI, text generation, embeddings), or showing its Markdown/LaTeX reply | `llms` |
| "Send email", signup confirmation, receipt, notification email            | `email-sender`     |
| Login, sign-up, login codes / OTP sign-in, forgot/reset password, granting a role | `users-and-auth`   |
| Who may see a row, run a command or change a row, by role, scope or ownership | `permissions-read-policy` |
| Domain event workflow: command/cron/delayed/event should trigger follow-up work, including async provider reads and idempotent writes (status checks, upserts) | `app-events` |
| Deadline / reminder / SLA / escalation DERIVED from a row field or valid only while a status holds — "24h before dueAt", "warn/breach/escalate around slaDeadline", "nag while still open", "expire unless confirmed", a timer that must move when the field moves, a due handler that re-checks status | `temporal-rules` |
| Scheduling/cron/delayed emission — "at instant X, do Y", "N minutes/hours/days later", recurring sweep (no mutable anchor, no status condition) | `scheduling` |
| Export an instant to the USER's own calendar: "add to calendar"/"adicionar à agenda", Google Calendar link, `.ics` download or attachment | `add-to-calendar` |
| Outbound call unsafe to re-fire (`NonIdempotentWriteEffect`): welcome email after register, webhook delivery, charge, non-idempotent provider write | `tracked-effect`   |
| External provider calls INTO the app: Stripe/payment callbacks, GitHub push events, Mercado Pago notifications, "configure this URL in the provider dashboard" | `inbound-webhook`  |
| Need current time / deadlines / random draws, shuffles, public slugs      | `clock-and-random` |
| Any change to the Tyrian frontend (screens, forms, links, navigation)     | `frontend-tyrian`  |
| A UI primitive on a page (button, field, dialog, table, …)                | `ui-kit`           |
| An uploaded file, logo, image, icon, font or design mockup                | `app-assets`       |
| Imperative JavaScript: a browser API with a lifetime (camera / barcode scanner, microphone, geolocation, audio, canvas, observer, WebRTC) or a third-party library (chart, map, editor, decoder, drag-and-drop, any `.min.js`) — it goes in a widget under `js/widgets/` or a port under `js/ports/`, never in page code. Clipboard, focus, scroll, keystrokes and viewport size are framework ports a page calls directly (`frontend-tyrian`) | `js-integration` |
| Any text a PERSON reads: page copy, labels, empty states, error/violation messages, email subjects and bodies, enum labels, date/money formatting | `i18n` |
| "Add tests", "Cover this feature with tests", finishing ANY use case (the scenario test that proves it) | `tests`            |
| Visual change (color, theme, dark mode, fonts, polish, "make it cleaner") | `ui-design`        |
| Editing `.studio/app-contract.json`                                          | `app-contract`    |
| API key, token, password, signing secret                                  | `secrets`          |
| Create parent + child in the same atomic batch                            | `tempids`          |
| Field (or field combo) must be unique across the app                      | `unique-keys`      |
| Entity grows without bound: feed, chat/message log, notifications, comments at scale, large catalog | `partial-entities` |
| Live but disposable state: presence / who's online, live cursors, "is typing", unsaved/throwaway chat, high-frequency game state | `ephemeral-entities` |
| Rule constraining multiple rows: capacity/limit per parent, quota/stock sums, no-double-booking, cross-row consistency | `invariants`       |
| Status enum with allowed moves (draft→submitted→approved), approval/order/ticket lifecycle | `workflow-state-machine` |
| "Backfill data", "Migrate existing rows to point at a new entity"         | `data-migration`   |
| User reports the app is broken / erroring / "not working" at runtime (read the recorded failures first) | `inspect-app-log`  |

Most non-trivial requests combine multiple skills. Example: "add a
chatbot" = `bootstrap-app` (or `create-entity`) + `external-effect` +
`llms` + `secrets` + `frontend-tyrian` + `tests`.

## UI quality is a hard requirement

<!-- compiled-guidance:begin -->
<!-- Generated by framework/scripts/compile-guidance.py. Do not edit this block. -->

### Compiled guidance facts

- Handler rejection type: `OperationError`; technical detail: `OperationError.detail`.
- Scala.js linker version (diagnostic only): `1.22.0` from `framework/app-project/js/project.scala.template`.
- App path ownership:
  - `app.css.src` — **editable**: Theme values only: token values, font and shadow variables, and keyframes.
  - `web/index.html` — **editable**: Document metadata, HTML theme attributes, external font links, and script tags for vendored libraries under web/assets/vendor/.
  - `tailwind.config.js` — **framework-managed**: Framework token mapping and Tailwind content paths.
  - `web/app.css` — **generated**: Tailwind output built from app.css.src by the app build.
  - `web/auth-<page>.html` — **optional-shadow**: Optional app override for a framework auth page: login, register, oauth-finish, forgot-password, reset-password, accept-invitation, access-status or people.

<!-- compiled-guidance:end -->

When touching `app.css.src`, `web/index.html`, or anything in `js/`, follow the
`ui-design` skill. A polished app comes from a deliberate theme (tone,
palette tokens, font pairing, radius) plus consistent use of the theme's
type roles, semantic utilities, and `marcel.ui` components. Pick the tone
and palette during discovery (`bootstrap-app`). Styling lives in the views;
never an app stylesheet in `app.css.src`. Edit `web/index.html` only for
document metadata, `<html>` theme attributes, and font links.
Never edit `tailwind.config.js` or generated `web/app.css` — the build
owns and overwrites both.

## Language of the generated code

**Everything you write is English** — with no exception: entity names
(`employee`, not `funcionario`), fields (`email`, `phone`), commands
(`CreateEmployeeCommand`), variables, comments, UI copy in Tyrian, error and
rejection messages, email subjects and bodies, AND the ContractText in
`.studio/app-contract.json` (titles, labels, descriptions, pre/postconditions,
rule and diagram prose). Same when the user describes things in PT
("funcionário", "checklist") — translate to English when coding (`employee`,
`checklist`). The generated `marcel-contract:start/end` context blocks are
English one-way projections: never edit them by hand.

**The app is nevertheless SHOWN in Portuguese**, and not by writing Portuguese in code.
Every sentence you author is DECLARED once in `shared/Copy.scala` and named at
its call sites. Name each definition, verbosely, from its sentence's own
words (`saveProduct` for "Save product"). Before reusing one, read its
sentence in `Copy.scala`: reuse it only where that sentence is exactly what
the new place should say, and when in doubt declare a new one (`i18n` skill,
"Name a definition after its sentence").

**You translate the app, in `web/i18n/pt-BR.json` and nowhere else**, once its texts are
final (`i18n` skill, "Translate what the app says").

## Errors: one file, two channels

Every `OperationError` the app produces is a `val`/`def` in
`shared/Errors.scala` — validators and handlers reference them by name
(`Errors.emptyName`, `Errors.projectNotFound(ref)`), never construct
`OperationError` inline. Codes stay unique, user-facing copy stays
consistent, and the app's whole rejection surface is auditable in one
file (in `shared/`, so the JS frontend picks them up too). Only errors
produced by THIS app — framework errors stay in the framework. `val`
for constants, `def` for parameterized; group into sub-objects past ~20
entries.

Design the refusal when you write the rule, not when you write its text. A
refusal tells the person why, and gives them what they need to fix it: the
values that decided it, the field to change, or who can help. If the rule
computed a value the person needs and may see, the refusal carries it. When a
rule outside the command refuses it, `whenRejectedShows` on the command says
which fields to mark (`db-aggregates` skill).

A code that already HAS a `val` is never retyped as a literal. A blocking
contract rule's code is a `val` in `shared/RuleErrors.scala`, which
`marcel app scaffold` regenerates from `.studio/app-contract.json`
(`RuleErrors.CancelWindowClosed`); a framework condition's code is a
`val` in `marcel.core.FrameworkErrors` (`FrameworkErrors.Forbidden`,
`FrameworkErrors.RequiresLogin`). Reference them — a test written before
the handler names the same `val`, so a typo is a compile error instead
of a rejection nobody matches. A code the contract does not declare and
the framework does not own is the app's own: give it a name in
`Errors.scala` like any other. A code has one reason, and every refusal
that uses it gives that reason (`app-contract` skill).

The SENTENCE inside an error is not written here: it is a definition in
`shared/Copy.scala`, because that manifest is what gets translated.
`OperationError.*` takes a definition (`Copy.emptyName`) or a
`Message(Copy.x, "name" -> v)` when it carries a value — there is no
overload that takes an English literal. See the `i18n` skill.

Every failure surfaces BOTH a user-facing message and a technical
detail — and the detail rides ON the error, never a log line. In
`shared/Errors.scala`, codes come from `RuleErrors`/`FrameworkErrors` or are
spelled once there, and sentences come from `shared/Copy.scala`. Use a `def`
whenever the failure has runtime context worth logging: every `OperationError`
variant carries `detail: Option[String]`. `detail` is technical and never
shown, so it stays a plain String, and the definition-only overload carries no
`detail`, so wrap the definition in `Message`:

<!-- compile-check -->
```scala
import marcel.i18n.Message

object Errors:
  val emptyName =
    OperationError.Field("name", RuleErrors.EmptyName, Copy.emptyName)

  def llmUnavailable(detail: String) =
    OperationError.Form(
      "LLM_UNAVAILABLE",
      Message(Copy.assistantCouldNotAnswer),
      detail = Some(detail)
    )

  val llmNotConfigured = OperationError.Form("LLM_NOT_CONFIGURED", Copy.assistantNotConnected)

  def llmRefused(code: String) =
    OperationError.Form("LLM_REFUSED", Message(Copy.assistantRefusedRequest, "code" -> code))

  def projectNotFound(ref: Ref) =
    OperationError.Reference(
      EntityName("project"), ref, "PROJECT_NOT_FOUND", Copy.projectNotFound
    )
```

**In a handler, NEVER use `println`, `System.err.println`,
`Console.err.println`, `IO.println`, or `printStackTrace`.** The
framework already logs `cmd.rejected` with the returned error's
`detail`, so one technical detail string per failure path, on the
error, is the whole story:

```text
// ❌ Don't do this
case Left(reason) =>
  System.err.println(s"[handler:SendChatMessage] LLM call failed: $reason")
  Left(Errors.llmUnavailable)
```

<!-- compile-check -->
```scala
// ✅ Do this — detail rides on the OperationError
import marcel.llm.LlmError

def unavailable(reason: PortFailure[LlmError]): OperationError =
  Errors.llmUnavailable(s"LLM call failed: $reason")
```

The `llms` skill maps every `LlmError` case to its own app error; this
shows only where the detail goes.

If you're tempted to write a log line, you're really asking for a
`detail` on the error. User messages: plain language, as short as that
allows, no stack traces, no class names. Technical detail: full context —
exception message, upstream status, identifiers, payload snippet.

| Surface | User-facing | Technical |
|---|---|---|
| Frontend (`js/`) | `t(Copy.x)` in the view, or `PageEffect.Error(t(Copy.x))` | `logTechnical("WS frame decode failed: ...")` (wraps `console.error`) |
| Backend handler | `Errors.*` returning an `OperationError` (`Reference/Field/Form/Permission/Conflict`) | The `detail: Option[String]` on that same `OperationError` — framework logs it |
| Decode failures inside `db.projects.all` / `db.projects.find` | (none — projection keeps going) | `QueryDiagnostics.report(...)` fires automatically |

## Conventions

**Naming** (everything English):
- Entity case classes: `PascalCase` (`Employee`, `Item`, `Checklist`).
  The macro lowercases the first letter for the entity-name string.
- New-shape: `New<EntityName>` (`NewEmployee`). Constructed via
  `<EntityName>.create(New<EntityName>(...))` (if the companion extends
  `MarcelEntityCompanion`) or `EventDraft.createEntity[<EntityName>](...)`
  — both return `Created[<EntityName>]` (preview + draft).
- Patch shape: named for what the person sees on the screen that edits
  it (`TaskDetails`), `extends PatchShape[<EntityName>] derives
  PatchSchema` (`edit-patches` skill). A patch
  built in code, such as a test's, is
  `Patch.fromRow[TaskDetails](task).set(_.title, title).clear(_.dueAt)`.
- Reserved entity method names: `update` and `delete` are framework
  extensions; case classes cannot declare them (compile error).
- Commands (args case class + companion spec): `<Verb><Subject>Command`
  (`CreateEmployeeCommand`, `SendMessageCommand`). The `Command`
  suffix is mandatory and becomes part of the wire name.
- Handlers: `<Verb><Subject>Handler` (`CreateEmployeeHandler`). Drop
  `Command` from the action before appending `Handler` — pair reads
  `XxxCommand` + `XxxHandler`, NOT `XxxCommandHandler`.
  - For CRUD-style commands whose canonical events are exactly the
    spec's `optimisticHint`, use `object XxxHandler extends PureHandler(XxxCommand)`
    — zero body. `PureHandler`'s `handle` is `final`; you cannot put IO
    inside. If you need to call HTTP/secrets/SDKs, use
    `extends Handler(XxxCommand)` and override `handle`.
- AppEvents: domain event case classes are past-tense/requested
  facts/intents (`UserRegistered`, `GenerateReportRequested`,
  `InvoicePaid`) and extend `AppEvent derives MarcelCodec`; add
  `given AppEventMeta[X] = AppEvent.derived[X]`. Emit them with
  `X(...).produced`.
- Effect intents: never start an `EffectRequested` class name with `Marcel`
  and an uppercase letter (`MarcelX...`); that prefix is reserved for
  framework effects and fails boot.
- Effect ports: `trait <Name>` + `class <Name>Live extends <Name>
  derives Effect` in `jvm/effects/`. IO methods end in `_!` (mixed
  identifier — `complete_!`, `rate_!`, `nextBytes_!`); pure helpers are
  `final` and don't carry the suffix. Field name in `CommandPorts` / `Ports` is
  camelCase of the trait (`chatLlm: ChatLlm`, `shippingApi: ShippingApi`).
  See the `external-effect` skill.
- Aggregate repositories: file `shared/repositories/<Root>Repository.scala`, object
  `<Root>Repository` (e.g. `ChatThreadRepository`, `UserRepository`). Methods take `(using db: Db)` and
  return pure values. Cross-aggregate links via `RefTo` only —
  composed in the root Service for write decisions, not inside another Repository. See the
  `db-aggregates` skill.
- Aggregate services: file `jvm/services/<Root>Service.scala`, object `<Root>Service`. Accept only
  individual effect ports/narrow capabilities, never the whole ports registry. Handlers delegate;
  business decisions and domain drafts do not live in handlers.
- OperationError codes: `SCREAMING_SNAKE_CASE`
  (`"CHECKLIST_NOT_FOUND"`, `"EXECUTION_NOT_OPEN"`).

**Causation.** Events that are consequences of a command automatically
inherit `causation = command.invoked.id` — don't pass it manually. All
events returned by a handler share the same causation chain.

## Strict compiler

Apps build under `-Wconf:any:error`. Every warning is a hard error — the agent
cannot ship code the compiler considers risky. Enabled checks:

| Flag | Catches | Fix |
|---|---|---|
| `-Wunused:all` | unused import / val / param / type param | delete it; or rename to `_` for an intentionally-unused param |
| `-Wvalue-discard` | non-Unit return ignored (`Either`, NIO `Path`, …) | bind to `_`, ascribe `: Unit`, or actually use the value |
| `-Wnonunit-statement` | non-Unit expression appearing as a statement | same as above |
| `-Wsafe-init` | forward reference / NPE-prone init order in object/class body | reorder, or move to `lazy val` |
| `-Wshadow:all` | local name shadows an outer binding (parent field, enclosing scope, type param) | rename the inner one |
| `-Wimplausible-patterns` | `match` case that can never match (type mismatch) | drop the case or fix the type |
| `-Xcheck-macros` | macro hygiene (wrong-quote splices in `inline`) | inspect macro quotes |
| `-deprecation` `-feature` `-unchecked` | as standard | — |

Common idioms forced by these:

- **Don't destructure partial values.** `val Left(e) = either` is unsafe
  and trips `-Wunused`. Use an explicit `match` covering both sides, or
  `.fold(...)`.
- **NIO calls return `Path`.** `Files.write(p, bytes)`, `Files.move(...)`,
  `Files.createDirectories(...)` all return the path. Where you don't want
  the value, append `: Unit` (the codebase convention).
- **Don't reuse a parent-class field name as a constructor param** —
  rename the local one (e.g. `code` → `c`).

## 2-phase flow

A change to what the app does follows a contract-first workflow: **PHASE 1
(CLARIFY + PROPOSE) → PHASE 2 (IMPLEMENT)**. The `app-contract` skill's
"Workflow" has the steps, the changes that skip Phase 1, and the rule for
amending an approved contract. Your own instructions may add steps to it,
such as how to ask questions or how approval arrives; follow them. In Phase 2,
a decision only the user can make goes in your final reply.

While you edit, `marcel dev status` is the only check you need; `marcel build`
is the one to finish with. Both, like `marcel contract validate`, prove only
their bounded structural or test assertions, not functional completeness. If
Phase 2 discovers a requested behavior missing from AppContract, do not silently
omit it, add untracked behavior, or claim completion — amend the contract under
that skill's rule, or report the gap.

The skills describe **what to edit in `app-contract.json`** for each
kind of change (Phase 1 proposal) and **what code to write in Phase 2**
to satisfy the spec. The `app-contract` skill itself documents the spec
file's strict v13 AppContract primitives, mechanism checklist, and the CLI
validator's cross-reference checks.
