---
name: "bootstrap-app"
description: "Use when the user describes a new app for the first time (e.g. 'I want a checklist app for a restaurant', 'I need to manage orders'), or when the workspace files come with empty entity/command lists. Covers the full flow from first user message through discovery (3 rounds of ask blocks), proposal + approval, detailed plan, implementation across shared/jvm/js, tests, and verification."
---

# bootstrap-app

**When to use**: Build a NEW app from scratch from the user's description.
Use it when the user describes for the first time an app they want to
build (e.g.: "I want a checklist app for a restaurant", "I need to
manage orders"), or when the workspace files come with empty lists.
To add parts to an existing app, use the `create-entity`, `add-field`,
or `http-request` skills.

This skill is the **workflow guide** — discovery, plan, implementation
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

## 1. Discovery (in PT, friendly conversation)

⚠️ **INVIOLABLE: ask AT LEAST 5 questions before the first
implementation step.** Even if the user says "it's already obvious, go"
or "you're taking too long, just do it", keep asking until you cover
the minimum. Poorly-scoped apps lead to rework.

Structure the discovery in **3 rounds of ```ask blocks** (format and
kinds documented in the STRUCTURED QUESTIONS section of the system
prompt). Adapt the `id`/questions to the specific app.

### Round 1 — overall scope

Find out what the app DOES before what it stores:

```ask
{
  "intro": "Vamos começar entendendo o app no geral. Pode marcar mais de uma onde fizer sentido.",
  "questions": [
    { "id": "app_purpose", "question": "Em uma frase, o que esse app vai fazer?", "kind": "text", "placeholder": "ex: gerenciar checklists do restaurante" },
    { "id": "user_kind", "question": "Quem vai usar?", "kind": "multi_choice", "options": ["Eu (admin)", "Funcionários internos", "Clientes externos", "Outro"] },
    { "id": "user_count", "question": "Mais ou menos quantas pessoas vão usar?", "kind": "single_choice", "options": ["Só eu", "2 a 5", "6 a 20", "Mais de 20"] },
    { "id": "where_used", "question": "Onde vai ser usado mais?", "kind": "single_choice", "options": ["Computador", "Celular", "Os dois"] }
  ]
}
```

Include a **tone/visual question** in this round when the app is new —
the answer drives the tailwind theme later (see `ui-design` skill).

### Round 2 — entities and fields

After round 1 you have a hypothesis of the entities. Confirm + collect
fields:

```ask
{
  "intro": "Agora vamos detalhar cada coisa que o sistema guarda.",
  "questions": [
    { "id": "entities_confirm", "question": "Pelas suas respostas eu identifiquei estas coisas pra guardar: X, Y, Z. Faz sentido?", "kind": "yes_no" },
    { "id": "entities_extra", "question": "Tem outra coisa que esqueci? (deixe em branco se não)", "kind": "text" },
    { "id": "x_fields", "question": "Pra X, quais informações guardar? (separe por vírgula)", "kind": "text", "placeholder": "ex: nome, telefone, cargo" }
  ]
}
```

### Round 3 — actions and integrations

```ask
{
  "intro": "Quase lá — faltam as ações e integrações.",
  "questions": [
    { "id": "actions", "question": "Quais ações o usuário precisa fazer?", "kind": "multi_choice", "options": ["..."] },
    { "id": "integrations", "question": "Manda alguma notificação ou integra com algo externo?", "kind": "multi_choice", "options": ["Não", "Email", "WhatsApp", "Console/log", "Outro (descreve depois)"] }
  ]
}
```

## 2. Proposal (Phase 1)

BEFORE touching a file, write a PT summary as **bullet points** (NEVER
flowing paragraphs — the user scans lists fast). The same response then
writes the spec (below) and ends with `[SPEC_READY]`.

Required structure — always in this order, always as short bullets:

```
Entendi assim:

**O que o app guarda**
- Funcionário (nome, telefone)
- Tarefa (descrição, ordem)

**Ações disponíveis**
- Cadastrar funcionário
- Marcar tarefa como feita
- Apagar tarefa

**Integrações**
- Notificação no console quando lista é concluída

**Visual**
- Tom calmo, paleta neutra com um acento azul
- Tipografia: Inter no corpo, Bricolage Grotesque nos títulos
```

Studio renders the MUDANÇA PROPOSTA card with APROVAR / AJUSTAR buttons
from the validated spec, so never ask for proposal approval with a yes_no
`ask` block.

Rules:
- Each bullet: 1 short sentence (5-15 words). No nested sub-bullets.
- Headings in **bold** (no emoji headings).
- Omit empty groups (don't write "Integrações: nenhuma").
- Always include "Visual" describing tone/palette/typography — the user
  needs to see it to confirm.

If the user asks for adjustments instead of approving, answer, then
propose the revised summary and spec the same way.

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
use custom access or visibility only for a predicate that is safe for anonymous actors. Studio uses
`logged-in` or `mixed` to ask the operator to confirm login providers after the proposal.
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

When the spec is complete, end your response with `[SPEC_READY]` on
its own line. The system runs `marcel contract validate`; if errors come back
as a `[VALIDATOR]` payload, fix them and emit `[SPEC_READY]` again.

⚠️ **No app code in Phase 1.** Only `.studio/app-contract.json`. Tests,
entities, commands, handlers, pages all wait until Phase 2 — which
starts after the user approves the validated spec, with that spec
inlined as the contract.

## 3. Implementation (Phase 2, after approval)

Phase 2 starts once the user approves the validated spec.
The system follows up in this same session with an implementation
prompt that inlines `app-contract.json` + the user's original request —
everything you learned in the earlier phases (framework recon, file
reads) is still in context, so don't redo it. Translate the spec into
code, file by file, following the order below.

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
   `Patch` (`APP-CODER-AGENTS.md`, "Edits send per-field patches"); its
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
10. **`js/AppRoutes.scala`** — add each page's entry to `AppRoutes.table`
    (shape and order: `frontend-tyrian`, Navigation links). Pages link with
    `Link(AppRoutes.table.urlFor[Page.X](...))`.
11. **`js/pages/<XxxPage>.scala`** — one file per main entity. The
    skeleton's `HomePage.scala` shows the canonical shape (Model, Msg,
    init, update, view) — copy and adapt. Pages get `db: Db`
    positionally; lift to contextual scope with `given Db = db` once
    at the top of any function that calls `<Root>Repository.method(...)`.
12. **`app.css.src` + `web/index.html`** — set the palette tokens,
    radius, font pairing, and shadows in `app.css.src`; style the pages
    themselves with type roles and utilities in their views.
    Swap the Google Fonts `<link>` or the `<html>` theme attribute in
    `web/index.html` when needed. Never edit `tailwind.config.js` or
    generated `web/app.css`; App Supervision overwrites them. See the
    `ui-design` skill for the full ownership contract.

`.studio/app-contract.json` was already written in Phase 1 and is the
spec contract — do NOT touch it in Phase 2 except under the Phase 2
exception rule in your instructions.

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

⚠️ **INVIOLABLE**: from the app workspace, before declaring done, run:

```bash
scala-cli test . --platform jvm
scala-cli test . --platform scala-js
```

(`test` compiles first internally — don't run standalone `compile`
before `test`.)

Both MUST PASS. If any fails, read the error, fix, run again until it
passes. If you "forgot to run", the delivery is incomplete.

⚠️ **NEVER mention these commands to the user.** Don't list what you
ran, don't say "compilei com scala-cli", don't paste output. The user
is a non-programmer; they don't know what a compiler is. Just move to
the Closing.

⚠️ **You do NOT run the app.** No `scala-cli run`, `node`, `npm start`,
`scala-cli package`. App Supervision bundles and serves automatically
after your turn. Build errors come back to you in the next prompt.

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

## 6. Closing (in PT, without naming files)

> "Pronto. Construí seu sistema com [N coisas, M ações, J integrações].
> Você pode ver o app na aba 'APP' e o contrato do app na aba
> 'O QUE FAZ'. O servidor recarrega automaticamente em alguns
> segundos."

## Reminders specific to bootstrap

- **English in all code and in `app-contract.json`.** Even when the
  user describes things in PT, translate (funcionário → employee,
  checklist → checklist).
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
