---
name: app-contract
description: Edit or validate `.studio/app-contract.json`, Marcel's strict AppContract v13. Use for behavior changes involving identity, entity record kinds, fields, enums, roles, commands, external queries, live queries, pages/routes, access, scheduling, temporal rules, effects, business rules, or diagrams.
---

# AppContract v13

Treat `.studio/app-contract.json` as product intent and public-interface contract. Everything here
is **English** — ContractText as much as IDs, field names, scopes and Scala `ref`s. Its Portuguese
lives in the ContractTranslation `.studio/app-contract.pt-BR.json`, which the app never reads:
leave that file alone unless your instructions or an error of `marcel contract validate` ask for it.

## Workflow

Every change to what the app does follows these steps. Your own instructions may add to them or
say who runs one, such as how approval arrives; follow them.

**Phase 1, the contract.** Write no app code yet.

1. Settle open questions with the user, then edit only `.studio/app-contract.json`.
2. Run `marcel contract validate --json` and fix every error by JSON path; warnings may remain when
   intentional.
3. Describe the change to the user in plain words and wait for their approval.

**Phase 2, the code.**

4. Run `marcel app scaffold` first, unless its report is already in your prompt, and again after
   interface edits. Register handlers, queries, entities, and routes deliberately; scaffolding never
   activates them automatically.
5. Resolve differences between code and contract in favor of the validated contract. Never edit
   managed `marcel-contract:start/end` comments. While you edit, the only check you need is
   `marcel dev status`.
6. Run `marcel i18n sync` and write the translations it lists (`i18n` skill): a text without one
   fails the app's build.
7. Run `marcel build`, once, when the code and its tests are written. It checks the app against its
   contract, runs all its tests and checks the translations, and one run reports what failed in
   each. Fix that and run it again until it passes.

A change that leaves the contract identical (bug fix, refactor, layout) needs no approval: leave the
file untouched, implement directly, and finish with steps 6 and 7.

**Amending the approved contract.** In Phase 2, amend it only when it is wrong, contradictory or
infeasible on the framework. Keep the amendment minimal, preserve the user's original intent, and
report what changed and why. Never amend to drop a requirement, weaken a rule or shrink behavior
just to compile or finish: implement what you can and report the gap.

## Top level

Use `schemaVersion: 13`, nullable `app`/`description` only for a pristine skeleton, an app-wide
`identity`, an `accessPolicy`, a structured `model`, `domains`, and a required top-level
`temporalRules` array. Once initialized, `app`, `description`, `identity` and `accessPolicy` are
required. Identity is one of:

- `public-only`: the app has no login journey. Use cases cannot require authenticated, scoped, or
  owner access; entity visibility cannot be authenticated or owner; and `model.roles` is empty.
  Declare public access and visibility explicitly. A custom rule is allowed only when its stated
  predicate is safe for an anonymous actor, such as selecting published rows by business state. A
  lifecycle edge driven by a permitted command is internal work, so its transition access does not
  describe another user entry point. Structured effects may write hidden internal entities because
  their targets are not user entry points. A transition with no driving command would be a separate
  door and is invalid.
- `logged-in`: app users sign in before using the app.
- `mixed`: the app has both public and signed-in journeys.

Which login methods a `logged-in` or `mixed` app offers is configuration of the running app, not
the contract (`users-and-auth` skill).

`accessPolicy` is the framework's app access, naming roles by `model.roles` id:

```json
"accessPolicy": {
  "entry": { "kind": "approval-required", "initialRoles": ["member"], "approvers": ["manager"] },
  "authorities": [
    { "role": "manager", "canInvite": true, "assignableRoles": ["member"],
      "management": "within-assignable-roles" }
  ],
  "builderRoles": ["manager"]
}
```

- `entry` is `invite-only`, `open-sign-up` with the `initialRoles` every new member receives, or
  `approval-required` with the `initialRoles` approval grants and the `approvers` roles that decide
  applications. With no `approvers`, holders of `marcel:admin` decide. A `public-only` app is
  `invite-only`.
- Each `authorities` entry says whether holders of `role` may invite, which roles they may assign
  (an invitation may carry none of them), and whom they manage: `nobody`,
  `within-assignable-roles` (people whose roles are all assignable), or `everyone`. Declare a
  role's authority once, and only when it invites or manages people.
- `builderRoles` are the app roles the builder, the person who asks for the app and decides how it
  works, starts with. The builder always holds `marcel:admin`, which is never a contract role.
- Admission is the framework's. Do not declare an entity (members, invitations, access
  requests) or a custom rule that decides who may use the app at all; `accessPolicy` holds that.
  A custom rule still decides what signed-in people may do with particular data, such as rows of
  their own group. `contract validate` warns with `SECOND_ADMISSION_GATE` when one custom rule
  guards every signed-in operation or every visible entity.
- `marcel app scaffold` generates the policy into `shared/ContractAccess.scala`, which no one
  edits. It names each role as its case of the `AppScope` enum inside `object AppAccess`, and the
  scaffold adds a missing case there.

`model.entities` entries declare:

- stable kebab-case `id`, English `title`/`description`, exact PascalCase Scala `ref`;
- ordered `fields`, each with English camelCase `name`, English `label`, recursive `type`, and
  `required`;
- required `recordKind` (`current-state`, `immutable-record`, or `lifecycle-record`) and
  `durability` (`durable` or `ephemeral`);
- required `visibility`, no default: `public`, `authenticated` (every logged-in user reads every
  row: a decision, not a fallback), `owner` (only the `ownership` owner), `hidden` (no client), or
  `{"kind":"custom","rule":"<id>"}`; the named rule in `domains[].rules[]` must carry an `access`
  enforcement and a `description` saying who reads which rows, which the read rule implements and
  a review checks the predicate against;
- optional `unique`, `ownership`, `boundedness`, and `lifecycle`.

Give each lifecycle transition an English `title` describing the business action,
especially internal transitions without a command use case. For example, use
`"title": "Confirm payment"`; `ref` remains the Scala command identifier.

The logged-in account is the system entity `user`. It is never declared in `model.entities`, and a
field or argument typed `{"kind": "reference", "entity": "user"}` is the ONLY way to identify an
app user: never a text id, never an email. `ownership.ownerField` names a required `user` reference
that the runtime stamps from the session (the creator, the author); a participant the caller
chooses — opponent, assignee, approver — is a plain required `user` reference on the entity and in
the command arguments, gated by access rules. An entity has at most one owner, so a two-player
match declares `ownership` on `creatorId` and a plain `user` reference for `opponentId`. A `user`
reference never cascades on delete. Declaring `ownership` makes every write of the row owner-only:
`authenticated` access on its update, delete or transition means its owner, so give a writer who
may not be the owner scoped or custom access.

Framework fields `id`, `createdAt`, and `updatedAt` are implicit: never list them. Declare enums
with stable IDs and ordered values (`id`, English text, exact Scala case `ref`). Roles are only
authorization scopes: `id`, English text, and a kebab-case `scope` naming the `AppScope` case.

### Choose temporal meaning before fields

An entity representing a fact, commitment, or transaction is an immutable, semantically
self-contained record. Mutability is allowed only for replaceable current state, ephemeral
operational state, or a lifecycle record's one declared lifecycle field.

- `current-state`: current catalog/config/profile/index rows, such as `Product`, `UserProfile`, or
  `BookingOccupancy`; ordinary `update` effects are allowed.
- `immutable-record`: receipts/submissions/messages/results, such as `PaymentReceipt`,
  `SubmittedAnswer`, or `OrderItem`; no `update`, and durable rows cannot be deleted.
- `lifecycle-record`: fixed terms plus a lifecycle field, such as `Booking`, `Order`, or `Ticket`;
  use `transition`, never `update`, for its state.

When a proposed `current-state` value accumulates from discrete, attributable occurrences — a
board, balance, score, or stock level — read
[`create-entity`](../create-entity/SKILL.md#model-discrete-changes-as-immutable-facts) before choosing
`recordKind`. In the contract, declare the occurrence as `immutable-record`; add `unique` only when
its fields form a business at-most-once key.

Do not optimize for fewer entities. Create separate drafts, facts, attempts, corrections,
assignments, current pointers, and active-slot indexes freely. If lifecycle terms need editing, use
a current-state draft and create a new lifecycle record on acceptance. Rescheduling/correction
cancels or supersedes the old record and creates another.

Every direct reference owned by an immutable/lifecycle record needs `referenceSemantics`:
`identity` when only stable identity matters, or `capture` with direct `{source,target}` mappings
when later source edits must not reinterpret the record. Use `restrict` for durable history; never
`nullify` it or cascade-delete it. Transition `facts` may require exactly one immutable entity in
the same transaction, for example a cancellation transition requiring
`BookingCancellation(bookingId, reason, fromStatus, toStatus)`.

## Structured requirements

A workspace may carry `.studio/structured-requirements.json`: what the user asked for, extracted
from the request, their answers and the approved proposal and **nothing else** — no contract, no
code. No file means no extraction: skip this section and leave `satisfies` out. Each entry carries a verbatim `quote`, what it is about, and a typed `value` whose kind is the name of the
contract facet that answers it: `allowed-values`, `min-time-before`, `min-time-after`,
`exact-count`, `text-format`, `audience`, `numeric-bound`, `allowed-labels`, or `qualitative` for a
clause with no measurable content.

Read the entries, unless your prompt already carries them, and **use them**: a clause that says
`{"kind":"allowed-values","values":[15,30,45,60,90],"unit":"minutes"}` is telling you to declare
`allowedValues`, not a `min`/`max` range that also accepts 75. Nothing checks that you did — this
is an input, not a gate — so the fidelity is yours to keep.

An entry with an `open question` is one the user has not settled. Put that question to them, in
their words, rather than picking a reading for them.

**The file is READ-ONLY for you.** Never create, edit, reword or delete an entry, and never delete
the file: it is the record of what the user asked for. Editing it to match the contract is
editing the question to match the answer. If an entry looks wrong, say so in your reply and leave it alone.

Any element that owns a clause may carry `"satisfies": ["R-3"]` — entities, fields, use cases,
command and query arguments, effects, rules and temporal rules all accept it. It is traceability: it
says which part of the contract answers which sentence of the brief, for whoever reads the two
side by side later.

## Decisions

`decisions` is a root array, and every entry records a choice the app's behaviour rests on that the
user's request did not make by itself. `kind` says which of the two lifecycles it has: a
**deviation** is a disclosure you owe the user, a **resolution** is the record of a choice the
approved proposal already showed them.

A **deviation**: the request asked for something the app does not deliver. Never quietly deliver
something else — record it, and say so in your reply, before the proposal is approved.

```json
"decisions": [
  { "kind": "deviation",
    "id": "short-invite-code",
    "satisfies": ["R-2"],
    "chosen": { "kind": "exact-count", "amount": 10, "unit": "characters" },
    "reason": "A six-character Base32 code is 30 bits; the framework's floor is 40." }
]
```

`chosen` is either the value the app really delivers, or `{"kind": "dropped"}` when it simply does
not do it. `qualitative` is not spellable there: it names a kind of clause, not something an app
can deliver instead of a number. `satisfies` is non-empty — a deviation deviates from at least one
clause. Without the requirements file there is no clause to name: say in the proposal what the app
will not deliver, and record the approved choice as a resolution. Never invent an `R-n`.

A **resolution**: the request left a question open and the approved proposal answered it. State each
settled question in the proposal in one sentence; **each of those sentences becomes exactly one
resolution entry**, so the choice the app depends on is one the user approved rather
than one made silently while the app is written.

```json
"decisions": [
  { "kind": "resolution",
    "id": "cancel-window-inclusive",
    "satisfies": ["R-12"],
    "question": "Is cancelling allowed at exactly 3 hours before the start?",
    "answer": "Yes: the deadline instant is inside the window." }
]
```

Write `question` and `answer` in English, one plain sentence each, saying what the proposal's sentence
says and nothing more — never an invented answer the proposal does not carry. Set `satisfies` to the
extracted requirement (`R-n`) whose clause the sentence answers; leave it out when the request is
silent on the point, which is the common case for a resolution.

Give every decision a stable, unique kebab-case `id`, unique across both kinds: it is the entry's
identity, and it stays the same when the array or the `satisfies` list is reordered. `satisfies` is
traceability to the user's clauses, never the decision's identity.

The two reach the user at different moments. A deviation is news to them, so it belongs in
your reply before the proposal is approved. A resolution is not news — the proposal they approved already
carried it — so writing the entry is all it needs.

Either way **no rendering of `decisions` is built yet**, so today an entry is a durable record
nobody is shown. Write it for the person who will eventually read it: plain sentences, no jargon,
no facet names.

## Value shapes

Use the same closed `type` union for entity fields, operation args, and query results:

- `text`: `format` = `plain|email|url|slug|phone|hex-color`, optional min/max length, optional multiline.
  `phone` maps to `PhoneNumber` (one canonical spelling, letters refused); never model a phone as
  `plain` text with length bounds, and do not add length bounds to a phone — the format owns the
  shape of the value, including how long it may be. `hex-color` maps to `HexColor`,
  exactly six ASCII hex digits after `#`, normalized to lowercase. Do not add length bounds
  to `hex-color`; its fixed grammar owns the length and `HexColor` cannot enforce extra bounds;
- `integer`, `decimal`: optional inclusive min/max; decimal may declare scale. An integer whose
  brief names the values it accepts declares `allowedValues` INSTEAD of min/max — a closed set is
  not a range with holes;
- `money`: ISO currency and optional min/max cents;
- `duration`: `unit` (`minutes`, `hours` or `days`; `minutes` when absent) and either min/max or
  `allowedValues`, counted in `unit` and never negative. The value is an amount of time in whole
  milliseconds: `unit` says what the bounds count and which unit the page should show, never how
  the value is stored. A duration with a positive minimum (`min` of 1 or more, or only positive
  `allowedValues`) is a `PositiveDuration`; any other is a `NonNegativeDuration`;
- `boolean`, `date`, `month`, `week` (an ISO week), `timeofday` (a recurring wall-clock time),
  `datetime`;
- a span of time is ONE interval value, never a start field plus an end field:
  `datetime-interval` (a rental from Friday 18:00 to Sunday 10:00), `date-interval` (whole days),
  `month-interval` (whole months) or `timeofday-interval` (recurring hours; an earlier end ends the
  next day, an equal start and end are refused). A `date-interval` or `month-interval` requires
  `end`, the end a person names: `"end": "inclusive"` for the last day or month, which the span
  includes (a holiday), or `"end": "exclusive"` for the day it ends (a stay is nights, so the
  check-out day is free for the next check-in). The Scala field type follows it
  (`marcel.values.DateInterval.Inclusive` or `.Exclusive`), and a mismatch is drift. A same-day booking
  whose hours the person picks is a `date` plus a `timeofday-interval`, but a temporal rule or
  `min-time-before` anchors only on a `datetime` or a `datetime-interval` endpoint, so a booking
  that needs one is a `datetime-interval`. Use an interval only when the person enters the end. The
  scaffold types each interval, and its type refuses an end not after the start (for a
  `timeofday-interval`, only equal hours) as a field error. An interval is atomic: never an optional end. A span in
  progress is a start plus a mark recorded later (`checkedOutAt`), and a fixed-length service (a haircut) is a
  start plus a `duration`. A start/end pair the app already has stays until the user agrees to fold it
  (`data-migration`);
- `reference` with target entity ID; `enum` with target enum ID;
- `file`: a file the app stores, held as `marcel.entity.StoredFileRef`: a top-level entity field or
  anywhere in a query `result`, never inside an entity field's `list` or `object` and never in
  `args` (`FILE_PLACEMENT_FORBIDDEN`);
- `file-content`: a file a person uploads, held as `marcel.forms.FileContent`: only the direct type
  of a command argument, one argument per file. The handler stores it and keeps the result on an
  entity field of kind `file` (the `app-assets` skill);
- recursive `list` with `items`; recursive `object` with ordered fields;
- `json` only for an intentionally opaque payload.
- `patch`, only as a command argument: an edit of one existing row,
  `{"kind":"patch","entity":"task","shape":"TaskDetails","fields":["title","description"]}`, which
  becomes `task: Patch[TaskDetails]` over a case class of those entity fields.

A command with a `patch`, or with an `update` effect and an argument named like a field of that
entity, declares `whenDataChangedSinceSeen`: what happens when someone else changed the same data.
The scaffold leaves it as `???`, and `marcel build` reports `MISSING_CONFLICT_DECISION` without it
(`APP-CODER-AGENTS.md`, "Edits send per-field patches").

After a framework upgrade, if a change touches a command whose handler writes its arguments back
onto the row it references, follow `UPGRADING-PER-FIELD-PATCHES.md` beside this skill.

Represent optionality as `required: false`, never as an optional type string. Labels are never
cross-reference keys.

`UNSUPPORTED_FACET` is a WARNING saying the type the scaffold emits does not carry a facet you
declared — a `duration` with `min: 15, max: 240` becomes a `PositiveDuration`, which accepts a single
millisecond and has no maximum, and the bounds survive only because a handler re-implements them. Do not silence it by declaring something
weaker: either keep the facet and enforce it in a blocking rule, or say what the app really accepts.

When the same `object` shape appears in more than one place — typically an external-query result
the user picks from and then a command that consumes the pick — the fields must not drift between
the two declarations, and the concept gets a name in the ContractText (description/rules):
implementation materializes ONE shared case class, not two coincidental shapes. The command may
instead carry only the identifying subset of the fields and re-derive the rest server-side —
fewer client-supplied values is better.

## Use cases

Every executable case/subcase needs globally unique kebab-case `id` and exact PascalCase `ref`.
Subcases may nest one level only.

- `command`: ordered typed `args`, structured `access`, at least one structured `effect`, rule IDs;
  `ref` ends in `Command`; do not declare a result.
- A read is one of three things, decided by where its inputs live:
  - The reader holds every input → NOT a use case, however much it computes: a balance, total,
    count or status over rows the reader can see is a pure function in `shared/repositories/`
    that the page reads over the client `db`, under the navigation's `shows`. It stays current
    after every command.
  - App data the reader does not fully hold (an aggregate over rows the read policy hides, or
    over a partial entity) → `live-query`. The server computes it from the database alone and
    keeps the page current (`live-query` skill). It takes no external service, secret or clock;
    a date it depends on is one of its `args`.
  - An external service, a secret or a port (Stripe, S3, search) → `external-query`. It becomes
    a `ServerQuery` (`server-query` skill), whose result is fetched on demand and does not
    follow later commands.

  Both query types take ordered typed `args`, a structured `result`, `access` and rule IDs, and
  no effects. An `external-query` already in the contract that only reads app data is valid.
- `navigation`: page `ref`, exact `route`, `access`, entity IDs in `shows`, command use-case IDs in
  `triggers`, external-query and live-query use-case IDs in `uses`; no args/result/effects. Include typed route
  holes using the Scala builder parameter name, for example the address
  `"/orders" / arg[String]` in `shared/AppPaths.scala` with
  `Route[Page.Order](AppPaths.order)(orderId => ...)(_.orderId)` in `js/AppRoutes.scala`
  is `/orders/:orderId`. These three lists are enforced edges, not documentation:
  `marcel app verify` fails when the page does not instantiate a dispatch handle
  (`.form`/`.action`) for every command in `triggers`, does not consume every query in `uses`
  (`.query` for an external-query, `.watch` for a live-query), or renders none of the entities in
  `shows`. Declare exactly what the page really does.

  Decide the pages by what a person would expect to keep after a reload, reach with Back or send
  as a link: each is its own navigation with its own route. Routes read like REST resources: the
  list (`/projects`), one record (`/projects/:projectId`), and what lives inside it
  (`/projects/:projectId/members`). When a feature adds a new area, add a page instead of growing
  an existing one.

Access modes are `public`, `authenticated`, `scoped` (role IDs + `all|any`), `owner` (argument and
entity IDs), or `custom` (blocking rule ID). The framework has no builder for `owner`: the spec's
`access` loads the referenced row and compares its owner with the caller in a hand-written
`AccessRule`, the same way as `custom`. Public commands are for genuinely open operations,
such as creating an independent submission. Mutating or reading an existing user-owned entity
requires a real authenticated identity and an owner, scoped, or custom rule.

## Mechanism checklist

Before proposing the contract, decide:

- whether the app has no login, only signed-in journeys, or both in top-level `identity`; read
  `permissions-read-policy`;
- who may read each entity's rows, in its `visibility`;
- who may invoke each operation through its structured `access`;
- for every public command, verify that its effects do not expose or mutate an existing private
  entity merely because the caller knows an ID;
- whether temporal intent uses `schedule: delayed`, `cron`, `temporal-rule`, or `none`; use
  `temporal-rule` plus a top-level structured `temporalRules` declaration when the instant derives
  from an entity field, otherwise read `scheduling` and choose the actual mechanism.

The validator requires `schedule` when command text or argument labels contain the tokens
`schedul`, `remind`, `deadline`, `expir`, `daily`, `overdue`, `delay`, `cron`, or their Portuguese
counterparts `agendar`, `lembrete`, `prazo`, `expira`, `diário`, `futuro`. A blocking
`access` rule targeting `access.kind: public` is a validation error. These fields are JSON-owned
context and become managed English comments. For temporal rules, synchronization
compares registration, entity, literal rule/step keys, anchor, and literal offsets. Predicate
lambdas, emitted events/effects, and their arguments remain unchecked JSON-owned context.

Each temporal rule has a stable `id`, English `title`/`description`, command IDs in `appliesTo`,
an entity ID, literal runtime `key`, an `anchor`, a REQUIRED `whenAlreadyPast`
(`fire-now`, what the runtime does with an instant that had already passed when the row was
created, or `skip`, which arms nothing), optional base `offset`, optional enum
state `conditions`, and a discriminated `action`. The anchor names a datetime field,
`{"field":"dueAt"}`, or one endpoint of a datetime-interval field,
`{"field":"period","endpoint":"start"}`; `endpoint` is required for an interval and forbidden
otherwise. Offsets are `{kind:"at"}` or
`{kind:"before|after",amount,unit}` where unit is
`milliseconds|seconds|minutes|hours|days`. `emit` has structured event refs; `escalate` has keyed
steps, each with its own title, offset, and event refs. Never encode effects as strings.

Effects are `create`, `update`, `delete`, `transition`, `emit-event`, or `request-effect`. Use
structured `{min,max}` cardinality; omit `max` for unbounded many. Effects describe an allowed
footprint, not arbitrary calculations in the handler. Give each `request-effect` an English
`title` naming the concrete operation, such as "Create Stripe checkout"; the containing command's title describes a different action. Repeated
request-effect refs across the contract share the same title. Translation keys are per command.

## Rules and diagrams

Rules declare stable ID, English title/description, target use-case IDs, severity, and exactly
one enforcement owner: `validation`, `invariant`, `write-constraint`, `workflow`, `access`,
`min-time-before`, or `advisory`. Blocking rules cannot be advisory. Use stable UPPER_SNAKE_CASE error codes: `marcel app scaffold`
turns each blocking rule's `code` into `RuleErrors.<PascalCase>` in `shared/RuleErrors.scala`, which is
what app code and tests reject with, so renaming a code here renames the val the app reads.

**One code, one reason.** Give each blocking rule's code one reason: every sentence a refusal
shows with that `RuleErrors` val names that reason, and the reason holds at that refusal.
Split by reason: conditions the person reads the same way share a rule (a changed quantity and
a changed price are both `CART_CHANGED`); a condition that reads differently is its own
blocking rule and code (`ORDER_BELOW_MINIMUM`), even inside the same command. Another command
rejects with an existing code only for that code's reason.

A rule checked on every write of one entity, whatever command or job wrote it, is a
`write-constraint` with its `entity`, the `verbs` it guards (`create`, `update`, `delete`) and
optionally the `fields` it reads; implement it as a `WriteConstraint` (`db-aggregates` skill).

A deadline expressed as a minimum time ahead of an instant is a `min-time-before`, never prose
plus a `validation` code: `{"kind":"min-time-before","code":"CANCEL_WINDOW_CLOSED","entity":"booking",
"anchor":{"field":"period","endpoint":"start"},"atLeast":{"amount":3,"unit":"hours"}}`. The window is INCLUSIVE and there
is no facet to make it strict — "up to three hours before" includes the instant exactly three hours
before, which is what every brief that says it has meant.

A minimum time after an anchor is `min-time-after`. When it schedules an action, answer it with a
temporal rule whose `offset` is `{"kind":"after","amount":...,"unit":...}`. When it guards a command,
give the clause to the blocking rule that owns that after-anchor check; the contract has no
`min-time-after` enforcement variant today, so never mislabel it as `min-time-before` merely to make
it structured.

Diagrams use `state-machine`, `sequence`, or `flow`, English ContractText, Mermaid source, and
explicit contract IDs in `refs`. Mermaid layout stays human-owned; references must resolve.

## Ownership boundary

JSON owns intent, ContractText, IDs, and interface shapes. Scala owns handler calculations and
arbitrary behavior. When code intentionally changes the product interface, return to Phase 1,
update JSON, validate, and synchronize again. Never adopt code-only behavior into JSON silently.
