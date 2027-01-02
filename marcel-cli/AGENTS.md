# marcel-cli — AGENTS.md

Loaded when you work inside `marcel-cli/`. Repo-wide principles and
conventions live in the root `AGENTS.md` and still apply.

Before changing Scala here, read the canonical shared rules in
[`framework/AGENTS.md#scala-conventions`](../framework/AGENTS.md#scala-conventions).

## AppContract

The spec boundary is AppContract v13, stored per app in
`.studio/app-contract.json`: **English** prose alongside structured
entities/fields/types, commands, external and live queries, routes, access, effects and rules.
`marcel contract validate` owns semantic validation; `marcel app scaffold` and
`marcel app verify` compile JVM/Scala.js and inspect app TASTy without running it, so the
comparison never depends on `/__marcel/schema`. Scaffold adds declarations, registers the ones
it activates and refreshes generated blocks; it never deletes or rewrites an existing
declaration's behavior. Managed English `marcel-contract:start/end` blocks are generated
one-way from JSON.

Each scaffolded file is declared once, as a `ScaffoldTarget` in
`scaffold/SourceScaffolder.scala`: its path, the `//> using target.platform` directive its
skeleton directory uses (`jvm/`, `js/` and `test/` have one, `shared/` none), and the fixed
imports a new file of it starts with. Both matter because the app compiles every scaffold under
`-Wconf:any:error -Wunused:all` and scala-cli reads the platform directive per source file, not per
directory.

Scaffold never adds, merges or rewrites an import in a file that already exists, with one
exception: a new `AppAccess.AppScope` enum is written with `import app.Copy.given` above it,
which no local `Copy` can shadow. It spells framework
names simply and relies on each file's own imports: the skeleton files the active scaffolder writes
into import every package it spells there. A pending file (`MarcelContractPending*.scala`) is
created with its target's fixed imports, and later appends add none; `PendingScaffoldCompileSpec`
creates and appends to every pending target and compiles the result. The app project template
exempts the pending files and the skeleton's `shared/Entities.scala` and `shared/Commands.scala`
from unused-import warnings. A file scaffold wholly owns and rewrites, such as
`shared/ContractPolicies.scala`, imports exactly the packages it spells. A name a file does not
import fails the compile after the scaffold, and the report carries the compiler output naming it;
an app type that shares an imported name is the Coder's to resolve. Each framework package a
scaffolded import names comes from a representative class in `contract/model/FrameworkNames.scala`,
so moving that class fails this build, and moving `draft` (`FrameworkNames.Term`) fails
`FrameworkTypesConformanceSuite`. Renderers spell every other framework name as a literal, which
only the pending compile spec checks, for the shapes it covers.

The active scaffolder (`ActiveSourceScaffolder`) edits the app's own core files — `Schema`,
the `AppMain` handler tuple type and value, `ReadRules`/`WriteRules`/`Invariants.exhaustive`
and the `CopyCatalog.complete` manifest — only through `SourceEdit`, which locates each
declaration with the scalameta parser (so strings and comments never mislead it) and answers
`Either[ScaffoldEditFailure, String]`. It plans every edit before writing any: when one core
file has a shape it cannot edit, it writes none of them, the declarations fall back to pending
stubs, and the report carries a `SCAFFOLD_EDIT_UNSUPPORTED` warning naming the file and shape.
Known limitation: the app then does not boot until the stubs are registered by hand. A
re-run never registers a stub that already exists, so fixing the file only helps once those
stubs are deleted; the warning says so. Both scaffolders render declarations through
`ScaffoldRendering`, so an active and a pending entity or command read alike. A command with a
patch argument is always pending: what it does on a conflict is a decision only the Coder can make.

Every other edit is line-based text. `ScaffoldRendering.appendBlocks` appends declarations to
the end of a target file; `ScaffoldSourceEditor` removes placeholders, materializes
roles (`AppAccess.AppScope` cases and the `AppMain.scopeRegistry` override) and inserts
back-references into an entity the app already declares. The last two anchor on the
declaration's TASTy line; when they cannot place the edit (no `AppAccess` object, or a line
outside the file) they leave the source unchanged and report nothing, so a missing `AppScope`
case surfaces only as a compile error in `ContractAccess.scala`. A new `AppScope` enum is written
with its `EnumCopy` registered in the Copy catalog or not at all; when the catalog cannot take it,
scaffold writes nothing, keeps `ContractAccess.scala` compilable and reports
`SCAFFOLD_EDIT_UNSUPPORTED` naming `shared/Copy.scala`. Scaffold also writes each absent
skeleton test file (`SkeletonTestSources`) whose required declarations the app declares.

The comment lines the scaffolder writes and later reads back (`marcel-pending:`,
`marcel-contract-test:`, `marcel-contract-lifecycle:`, `contract-ref:`) are `ObligationMarker`s;
nothing spells them by hand. `marcel-cli/test/fixtures/obligation-markers.json` lists the labels,
`ObligationMarkerSpec` holds it equal to `ObligationMarker.Kind`, and a platform that reads
markers can test against it. Marker lookups, the pending list and the checklist read one
`WorkspaceSourceSnapshot` (every Scala file under `shared`, `jvm`, `js`, `test`, `test-js`), taken
once before a scaffold writes and once for the report after it.

Three workspace files are wholly scaffolder-owned and rewritten on every scaffold, all through
`ScaffolderOwnedFile`: `shared/ContractPolicies.scala` (`ManagedContractPolicies`),
`shared/RuleErrors.scala` (`ManagedRuleErrors`) — one `inline val` per error code a blocking rule
declares, named after the code in PascalCase, so app code and the tests written before it reject
with the same value instead of retyping the literal — and `shared/ContractAccess.scala`
(`ManagedContractAccess`), the contract's `accessPolicy` as the framework's `DeclaredAccess` and a
`given` of it. The first two refresh BEFORE the workspace compiles, because the app source
references them. `ContractAccess` names each role as its `AppAccess.AppScope` case, which the
scaffold itself adds to the enum, so it reaches its final body after the scaffold, before the
second inspection. Until then a stale file is rewritten to the roleless invite-only form, which
compiles whatever `AppScope` holds: a role renamed or removed in both the contract and the enum
cannot block the first inspection. A scaffold that fails inspection leaves that form in place and
the next one converges. Each file's `RefreshTiming` says which. Two codes that render one
identifier are a contract error (`RULE_ERROR_NAME_COLLISION`), since the app cannot fix a
generated file. `ScaffolderOwnedFile` renders all three and writes their shared header, including
`// format: off`: `app verify` compares them byte for byte, and a platform may run `scala-cli fmt`
over the workspace between `app verify` runs. `ScaffolderOwnedFiles` is the one list both commands
iterate. Verify accepts a file that differs only by an older header (without that line, or naming
the legacy `.studio/use-cases.json`), and scaffold rewrites it. Any other difference is stale,
including an older file the formatter already rewrote and a body generated before
`.withPending(...)` existed; only a scaffold fixes those. `ContractPolicies` covers every contract
entity and marks the ones the active scaffolder never puts in `Schema` with `.withPending(...)`
(`ActiveSourceScaffolder.pendingEntities`, a function of the contract alone, so `app verify` stays
stable). The framework's `EntityPolicyRegistry` sets aside a pending entity's policy, and any
reference or transition fact naming it, while the entity is outside `Schema`; registering it needs
no re-scaffold. A policy for any other entity outside `Schema` still fails boot.

References resolve against the app's entities plus the framework's system entities
(`contract/model/ContractModel.scala`, `SystemEntity`): `entity: "user"` renders as `RefTo[User]`,
gets a forward resolver and no back-reference, and is the only valid type for
`ownership.ownerField`. A forward resolver reads `<field>.resolve`, which needs only the
target's `EntityDef`, so it is emitted for a pending entity and for `User` alike. A
back-reference reads `db.<childLabel>`, so it is emitted only when **both** entities are in the
`Schema` the workspace has after this scaffold — inline for an entity this scaffold writes
(`ScaffoldSourceSupport.entityMethods`), and inserted into an entity the app already declares
(`addBackReferencesToExistingTargets`, deduped against the methods that declaration compiled
with). A pending entity is in no `Schema`, so its parents get nothing; the scaffold after the Coder
registers it adds them.

An owned entity (`ownership.ownerField`) is scaffolded ACTIVE like any other: `@ownedBy`,
`ReadRule.sameUser` for owner visibility and `WriteRule.ownedBy`. The owner field is never a
command argument: `New<Entity>` omits it and the runtime stamps it from the logged-in actor on
create, while `WriteRule.ownedBy` guards create, update, delete and every transition, admitting
only the logged-in owner of the row. Declaring `ownership` therefore makes every write
owner-only: `authenticated` access on a writer of an owned entity means its owner. An owned
entity stays pending, leaving the write rule to the Coder, when a writer the contract names may
not be the owner: a public create; an update, delete or transition (driven by a command or not)
whose access is neither `authenticated` nor `owner` of that entity; or any delete that cascades
or nullifies into it, since the parent's access says nothing about who owns the child rows. Any
non-public create is compatible, because the runtime stamps its actor as the owner.
Scheduled writers need no special case: work a command schedules runs as that command's actor,
and framework cron and temporal-rule jobs run as a bounded system principal that skips row rules.
Such an entity stays active, but an update command whose arguments or effect `fields` name the
owner field stays pending, as does any command that is not public or `authenticated`.

Names the scaffolders DERIVE go through `scaffold/ScalaIdentifier.scala`: field names, relation
accessor names, `schemaLabel`, `camel(transition.id)`, `lowercaseFirst(enumRef)` and the
lifecycle/owner/anchor field selectors. A contract may call a field `type`, and an entity
`Match` derives the accessor `match` — both are reserved, and either stops the workspace
parsing. They are backticked, never renamed, so the name stays the one the contract uses. Only
`schemaLabel` can differ from the contract: it is the label the app's `Schema` gives the entity,
and the ref plus `s` for an entity the `Schema` does not hold yet. A contract `ref` is PascalCase
by schema and never needs this.

The JSON Schema itself lives in `framework/contract/app-contract.schema.json`
(`$id: .../app-contract-v13.json`), which the wrapper passes as `MARCEL_CONTRACT_SCHEMA`.
`env/CliEnv.scala` owns every environment variable the CLI reads and every schema lookup, each
with its own precedence. The translation and structured-requirements schemas are looked for
beside `MARCEL_CONTRACT_SCHEMA` before any framework root, so with the wrapper's value a missing
file there turns that validation off rather than falling through.

Besides the contract, the contract translations (`use-cases.<locale>.json`) and the contract and
translation schemas (`use-cases.schema.json`, `use-cases-translation.schema.json`) have legacy
names, read only when the canonical file is absent.

### Loading the contract

`ContractLoader.load(workspace)` is the only way a command reads the contract. It reads the
contract, reads a document saved in an older schema version as the current one (`ContractUpgrade`;
the file itself keeps its version), checks it against the JSON Schema, decodes it, resolves its
references (`ContractReferences`) and runs the semantic rules (`ContractValidator`), answering
either `LoadedContract(contract, hash, warnings)` or a `ContractRejected`: `Unreadable` (missing,
off-schema or undecodable, so no hash) or `Invalid` (at least one unresolved reference or semantic
error, with the hash and every issue). No command acts on a rejected contract. For an `Invalid`
one, `contract validate` still adds the two findings that never read it (the domain-write rule and
structured requirements) and skips the contract-test checklist and translation coverage; an
`Unreadable` one reports alone.

`ContractValidator.validate` owns the ordered list of pure validation facets; do not duplicate
that implementation inventory here. Findings group by facet in source order and
follow declaration order inside a facet, with one general exception: a check across a whole list
(repeated keys, colliding rendered names, repeated temporal runtime keys, undeclared
temporal-rule commands, page-less external or live queries) reports as one block, never interleaved with that
list's per-item findings. A case's description finding follows its subcases' findings. A repeat
among the ids that lookups depend on (the ids of entities, enums, enum values, roles,
transitions, use cases and rules) is reported while `ContractReferences` resolves the document;
`NamingValidation` checks every declared `ref` namespace (entity, enum, enum value, use case),
the remaining ids (decision, domain, diagram, temporal rule), derived object names and
`RuleErrors` names. A transition `ref` is no namespace there: `LifecycleValidation` pins it to
the name derived from its entity and id, so two transitions of different entities deriving the
same name are not reported. Keys repeated inside one declaration are checked by its facet: field
names in `EntityValidation`, argument names in `UseCaseValidation`, escalation step keys in
`TemporalRuleValidation`, which also checks runtime keys across an entity's temporal rules.

The JSON Schema owns the structural rules: identifier spellings, lists that cannot be empty, closed
value sets, numeric bounds, and which fields each use-case `type` may fill (the `description` of
each `type` branch of `$defs/useCase` states its rule). The semantic rules never re-check one;
`ContractSchemaSpec` holds each such guarantee against the canonical schema. A schema rule the
Coder needs explained states it as a `pattern` in a described subschema, as the navigation
branch's non-blank `route` does. Two text rules are semantic rules: an enforcement `code` is
UPPER_SNAKE_CASE (`INVALID_ERROR_CODE`, in `RuleValidation`), because the code sits under the
enforcement `oneOf` where no hint can explain a regex violation; and these fields are not blank
by `NonBlankText.isBlank`: an entity's title and description, a field's label, a use case's
title, a temporal rule's title and description, a temporal step's title, the description of a
rule a custom visibility references, and a diagram's `mermaid` source. Each is checked where its
declaration is validated (the facet that owns it, `FieldValidation` for a label, the validator
itself for a diagram), through `BlankProse.diagnostic`, which owns the "cannot be blank" message
and hint. Each of these but the rule's description carries a schema `minLength`, which rejects
only an empty value; the rule's description may be null in the schema, so `EntityValidation`
alone rejects a null, empty or blank one. The header and decision prose are `NonBlankText` fields
the schema checks instead (below).

Every list the schema holds non-empty decodes to a `NonEmptyList`, to a `NonEmptySet` where
order means nothing (a write constraint's `verbs`, each named once), or to an `AllowedValueSet` or
`AllowedLabelSet` (at least two distinct entries) for an allowed-value set: a field's
`allowedValues` and a decision outcome's `values` or `labels`. The decoder rejects an empty list,
and a repeated verb or allowed value, even when schema validation is skipped, so no consumer
checks for one. A rule's `enforcement` reads as one object or a non-empty array and is written as
a bare object when it holds one enforcement. `ReferenceSemantics` is `Identity` or `Capture`, and
only `Capture` holds `capturedFields`, a `NonEmptyList`; an identity is written with an empty
`capturedFields`, as the schema requires, and its decoder rejects one that captures a field.

The decoded model carries the per-`type` rule in its types: `UseCase` is sealed into
`UseCase.Command`, `UseCase.ExternalQuery`, `UseCase.LiveQuery` and `UseCase.Navigation`, each decoded
by its own codec under the `type` discriminant and holding only the fields that type may fill.
`Command`, `ExternalQuery` and `LiveQuery` are `UseCase.Operation`s, which share `args`; only a
command has `effects` (a `NonEmptyList`) and `schedule`, only the two queries have their required
`result`, and only a navigation has its required `route`
and its `shows`, `triggers` and `uses`. A navigation's `access` is a `PageAccess`, every `Access`
but `owner`, since owner access names an argument and a page has none; the schema forbids it too,
and its decoder rejects it should the schema miss it. A query with effects, a command with a route
or a page with owner access therefore cannot be built, and no consumer re-checks one. Likewise a
temporal offset's `amount` is 1 up to `TemporalUnit.maxFiniteAmount` of its unit, in the schema
and in `TemporalSpan`, which `TemporalOffset.Shifted` holds beside its `TemporalDirection`
(`before`/`after`, the offset's wire `kind`); `TemporalSpan`'s only constructor `TemporalSpan.of`
answers a `TemporalSpanError` outside that range, so `TemporalOffset.millis` is total and a
rule's base plus step offset cannot overflow; no semantic rule or diff checks either. Each
operation answers its `kind`. Consumers match on the variant, or take `commands`, `operations`
or `navigations` from the `ContractDocument` (`contract.document`), instead of comparing a type
tag. The variants' own codecs are private: `Encoder[UseCase]` and
`Decoder[UseCase]`, which carry the `type` discriminant, are the only public ones.

The header is one `header: Option[AppHeader]` (`title`, `description`, `identity`), flat on the
wire as `app`, `description` and `identity`. `None` means no header written: null `app` and
`description` with no `identity`, as the skeleton seeds it. The schema admits only that shape or
all three filled, and the decoder rejects any other mix should the schema miss it. `title` and
`description` are `NonBlankText`: the schema's `pattern` rejects a blank `app` or
`description` with a hint, and the decoder rejects one at its key should the schema miss it. A
contract with content but no header reports `APP_HEADER_REQUIRED`.

`accessPolicy` is the framework's `AccessPolicy` written by role id, and is absent only before the
contract is initialized (`ACCESS_POLICY_REQUIRED`). It decodes the framework's own `EntryMode` and
`ManagementReach`, spelled in kebab-case, rather than mirroring them in CLI enums. A role's `scope`
is kebab-case, so `marcel:admin`, which the builder always holds, can never be a contract role.
`Contract.declaredAccess` resolves the declaration into the framework's `DeclaredAccess`, naming
each role by the permission of the `AppScope` case its scope names (`manage-orders` is
`ManageOrders`). `AccessPolicyValidation` also warns `SECOND_ADMISSION_GATE` when one custom rule
guards every signed-in operation or every visible entity: deciding who may use the app at all
belongs to `accessPolicy`, while a rule on some operations or rows is ordinary business logic.
It cannot tell a gate from a per-row ownership rule that happens to guard two or more
operations, so the finding is a warning to review, not an error.

Contract prose is blank when every code point is a Unicode separator (`Z`), control (`Cc`) or
format (`Cf`) character, so a title of em spaces, no-break spaces or zero-width spaces is blank;
`NonBlankText` fields (the header, decision prose, and a requirement's `quote` and `subject`)
reject it. `NonBlankText.isBlank` checks those categories, and contract translation coverage and
`i18n sync` use it to treat a blank contract translation as pending. App catalog sync follows
the framework's catalog rule instead (`Catalog.isPendingEntry`, Java `String.isBlank`), which
`i18n check` and the runtime also use. Each `NonBlankText` field, and a navigation's `route`,
refers to its schema's `$defs/nonBlankText`, whose one `pattern` is `[^\p{Z}\p{Cc}\p{Cf}]`, which
the CLI (networknt, JDK regex) and a JavaScript validator (Ajv2020, `u`-flag `RegExp`) read alike;
`\s` or `\S` would not, since they are ASCII-only on the JDK and Unicode in JavaScript. Blank is a
category rule, not a rendering one: an invisible letter, symbol or mark (U+3164, U+2800, U+FE0F,
U+034F) is not blank. The blank and non-blank samples live in
`marcel-cli/test/fixtures/blank-prose.json`, each non-ASCII character written as a `\uXXXX`
escape: `ContractSchemaSpec` pins the schema to the decoder on them, and a reader in another
language can pin its validator to the same file. OpenAI refuses `\p` escapes, so a tool that
sends this schema to a model must drop `pattern` and check the answer itself.

Every closed value set the contract and structured-requirements schemas enumerate decodes to an
enum whose wire spelling is its case name in kebab-case (`KebabWireName`, its companion extending
`KebabWireNameCodecs`). The `kind` discriminant of `Access`, `ValueShape`, `Effect`,
`Enforcement`, `ReferenceSemantics`, `TemporalAction`, `Visibility`, `ContractDecision` and
`RequirementValue` is such an enum too, nested as `Kind` in the union's companion: each variant
answers its `kind`, the encoder writes it, and the decoder parses it before matching every case,
so a wire name lives only in its enum. A use case answers its `type` as `useCaseType`, a
`UseCase.Type`; an operation's `OperationKind` (the snapshot's too) is that type's operation
subset and reports drift through `useCaseType`, so the field has one enum. Two `Kind`s join
another type's spellings: `DecisionOutcome.Kind` is a `DeliverableKind` (a requirement value's
kind other than `qualitative`) or `dropped`, and a delivered outcome holds a `DeliverableValue`;
`TemporalOffset.Kind` is `at` or a `TemporalDirection`. Each decodes its `kind` once and lists
exactly its spellings when one is unknown. A money field's `currency` is a `CurrencyCode`,
parsed at decode. The snapshot's closed sets are enums too, and no consumer compares one as a
string. Prose counts a time unit through `CountedUnit.prose` (`1 day`), not by printing its wire
name.
`ContractModelSpec` lists every schema position that spells a closed set with the spellings it
must hold (across a union's branches for a `Kind`); a position not listed fails the test.

Every schema check reports through `JsonSchemaCheck.diagnostics`, and a violation's `hint` is the
deepest `description` along the path the validator evaluated, following each `$ref` from its
referrer; the schema document's own root `description` is never one. A violation under a `oneOf`
or `anyOf` gets none: every failed branch reports, and the branch the author meant is unknown. A
rule that needs explaining to the Coder therefore carries the explanation in the `description` of
a subschema outside such a union, as each use-case `type` branch does. Each distinct hint is
attached to the first diagnostic that carries it.

`ContractReferences` is the one reference resolver. It first indexes the declarations it resolves
against (entities, enums and their values, roles, rules, lifecycle transitions, use cases at every
subcase depth) and reports an id declared twice (`DUPLICATE_ENTITY_ID`, `DUPLICATE_ENUM_ID`,
`DUPLICATE_ENUM_VALUE_ID`, `DUPLICATE_ROLE_ID`, `DUPLICATE_RULE_ID`, `DUPLICATE_TRANSITION_ID`,
`DUPLICATE_USE_CASE_ID`); its indexes are built only once none is. Kinds nothing references
(decisions, domains, diagrams, temporal rules) report their duplicate ids from the semantic rules,
so those duplicates do not stop them. Each reference kind (entity, enum, role, rule, use
case, command, query, transition, state, field, argument, diagram target) is declared once, with
the code a dangling name reports, so every `UNKNOWN_*` diagnostic comes from it, as do
`QUERY_IN_TRIGGERS` and `COMMAND_IN_USES` for a name of the wrong kind. A scoped reference (a field
of an entity, a state of an enum, a transition of an entity) is checked only once its scope
resolves to exactly one declaration, so neither a dangling nor a duplicated entity reports each of
its fields; a workflow's transition is unscoped, so it resolves against every entity's transitions.
Captured fields are checked only on a `Capture` reference to an app entity where its owner and
target have no `CaptureConflict` (the conflicts the validator reports), so a forbidden capture
reports its conflict instead. Resolution runs before the semantic rules, and any duplicate or
dangling name stops them: the report then lists only those. That keeps cascades out of the report,
at the cost of a possible extra validate round, since the semantic errors surface once the
references resolve.

`resolve` answers the document together with its references, so the validator and `Contract`
can never pair a document with another document's references. Every lookup takes the model node
that holds the reference and is total: none answers `None` for a name its node holds, and a name
the resolver never checked throws a programmer error naming it. That totality rests on the walk
visiting every position a lookup's parameter type occurs in, which the compiler does not check.
`ContractReferencesSpec` holds it: the `everyLookupNode` fixture calls every lookup on every node
and dangles each name in turn. A new lookup adds its call and its dangle there; a new position
adds a node there, plus an `everySite` row for its code and path. The walk and `target(reference)`
pick a capture's target with one function, so an app entity shadows a system entity of the same
id in both (the validator rejects that id: `RESERVED_ENTITY_ID`). The field and argument
lookups `Contract` does not export serve the semantic rules only; a field at a position the walk
skips (a transition fact's `subjectField`, `fromField`, `toField`) is the semantic rule's to find
and report.

`Contract` is the loaded model: its `document` and the resolver's node-keyed lookups. A
derivation only one consumer needs stays with that consumer. `SemanticTypes` spells a reference or
enum through `ShapeReferences`, so it always renders the declaration's `ref`, never its id. The
loader builds a `Contract` only once resolution and the semantic rules pass, and tests build one
the same way through `ContractFixtures.loadedContract`, starting from
`ContractFixtures.initializedDocument`. `resolvedOnlyContract` runs resolution alone, for a
consumer branch no loaded contract reaches, and its caller names the check that rejects the
document; `resolvedReferences` answers the references themselves, for a function that takes them
or for validating a document only the schema refuses.

### Anonymous object shapes get a derived Scala name

A `{"kind": "object"}` shape types its fields but names no type, so
`contract/model/DerivedProducts.scala` derives one from the shape's POSITION — a query
result is `<Query>Result`, a list result's element `<Query>Item`, an object under
field `f` of a product `P` is `P<F>`, recursively, rooted at the entity ref or the
operation ref. `app scaffold` emits each as `case class <Name>(...) derives
MarcelCodec` next to the declaration that uses it. The point is that the name exists
before the code does: whoever writes the tests first and whoever implements the
operation later reach the same one without agreeing on anything. The app is never
held to it — the diff compares a product structurally
(`ShapeConformance.isConformant` against `AppContractSnapshot.products`), so the Coder's own
DTO name is fine. Two positions deriving one name is a contract error
(`DERIVED_DTO_NAME_COLLISION`). The ACTIVE scaffolder still refuses object shapes;
`ActiveSourceScaffolder.supportsActiveScaffold` says why.

## Structured requirements

`.studio/structured-requirements.json` (`framework/contract/structured-requirements.schema.json`,
located by `CliEnv`; without a schema file only decoding checks it) is one entry per quantitative,
enumerable or decision-bearing clause of what the builder asked for — extracted from the prompt,
the Phase-1 answers and the approved proposal and nothing else, before the contract exists. Its value
kinds are named after the contract facets that answer them (`allowed-values`, `min-time-before`,
`audience`, …), so the spec phase reads a clause and knows which facet to declare.

It is an **input**, not a gate. `contract validate` checks only that the file is well formed when
it exists (`StructuredRequirementsSource`: it parses, its `schemaVersion` is one this toolchain
knows, no two entries share an id) and never compares it against the contract. Feeding the facts
to the spec phase does the work, while machine-checking them added little signal and much noise.
Contract elements may
name entries through `satisfies` for traceability, and `decisions[]` is a `kind`-discriminated
union: a `deviation` records what the app delivers instead when it cannot deliver what was asked
(non-empty `satisfies`, a `chosen` outcome and a `reason`), a `resolution` records a question the
request left open and the answer the approved proposal settled on (`question`, `answer`, and a
`satisfies` that may be empty because the request was silent on the point).

## The frozen adversarial suite

`test/adversarial/**`, `test-js/adversarial/**` and `.studio/breaker-manifest.json` are written by
the breaker, a separate agent a platform may run before the Coder, and are the one oracle the
Coder did not write. `app verify` re-hashes every manifest entry
(`workspace/AdversarialSuiteCheck.scala`) and reports `ADVERSARIAL_SUITE_MODIFIED` — a blocking
error, one per path — for a file that is gone, whose content moved, or that sits under those
directories without being in the manifest, and for a directory or manifest the check cannot read
as what it should be. No manifest means no breaker met its completion bar: no check and no
warning. The check never restores or rewrites anything, and it runs whatever the contract
inspection concluded, because a workspace that does not compile is exactly where a rewritten test
would otherwise hide. The manifest maps each workspace-relative POSIX path to its lowercase hex
sha256; `marcel-cli/test/fixtures/breaker-manifest/` is the fixture for its writers and this
reader.

## The reserved framework resource

The framework jar carries `marcel/framework-version.txt`, and an app assembly inherits it, so the
file says which framework a build contains. `app verify` reports `RESERVED_FRAMEWORK_RESOURCE`
(`workspace/ReservedFrameworkResourceCheck.scala`), a blocking error, for every file at that
path anywhere in the workspace outside build output (`.scala-build`, `.bsp`, `.bloop`, `.git`)
and `node_modules` directories, because a copy under any resource root could shadow the
framework's. Like the adversarial suite check, it runs whether or not the app compiles.

## The production capability boundary

Production code gets only its framework-owned effect capability. `app verify` reports
`PRODUCTION_CAPABILITY_BOUNDARY` (`workspace/ProductionCapabilityBoundaryCheck.scala`), a blocking
error, for a source under `shared/`, `jvm/` or `js/`, or the root `project.scala`, that names
`TestOnlyEffectCapabilities` or declares a package under `marcel`. It reads scalameta tokens, so a
comment or a string never triggers it; a file the lexer rejects is scanned line by line instead.
It runs whether or not the app compiles. Tests under `test/` and `test-js/` may import the test
grant.

## The effect boundary

Handlers reach the outside world only through the effect ports the runtime hands each invocation.
`EffectBoundaryRule` reads every command, effect, event, job and webhook handler on the jvm
platform and reports `DIRECT_IO_IN_HANDLER` (provider IO or environment reads that bypass the
supplied effects registry), `EFFECT_CALL_ASYNC_BOUNDARY` (a port called after the synchronous
invocation returns), `EFFECT_PORT_RECEIVER_BYPASS` (a port not called through the invocation's
effects parameter or an alias of it) and `ASYNC_SECRET_CAPTURE` (a resolved secret persisted in an
`EffectRequested` or `JobRequested`).

The rule follows workspace helpers with statically known implementations. Findings point to the
operation and include a call chain from the handler. A capability-bearing `_!` call is checked at
the call site, where the supplied port and synchronous invocation can be verified. The adapter body
may do I/O. Dynamic dispatch, stored functions, and dependencies without workspace bodies can
escape inspection.

A live-query handler has no effects registry. A clock read (a `java.time` `now` or `AppTime.today`),
environment or provider IO, or a port call in its `run` or a helper it calls is
`DIRECT_IO_IN_HANDLER`. Pass the date as an argument or declare an `external-query` for an external
read.

## The CLI

`./marcel` at the repo root is the entrypoint (`marcel-cli/Main.scala`):

```console
marcel contract validate [--json] [--workspace PATH]   # the contract and related files, no compile
marcel app scaffold      [--json] [--workspace PATH]   # write managed files + pending stubs
marcel app verify        [--json] [--workspace PATH]   # the publish gate, read-only
marcel app describe      [--json] [--workspace PATH]   # the API card (jvm)
marcel app snapshot      [--json] [--workspace PATH]   # the combined AppContractSnapshot
marcel app bundle        [--json] [--workspace PATH]   # the page of a build, after its CSS
marcel app events        [--db PATH] [--workspace PATH] # the stored events, as lines of JSON
marcel i18n check        [--jar PATH | --contract-only] [--json] [--workspace PATH]
marcel i18n sync         [--jar PATH | --contract-only] [--json] [--workspace PATH]
```

Commands are grouped by what they act on — the contract, the compiled app, the translations —
with one verb each. `app scaffold` and `app verify` share one step (`AppConformance`: inspect the
compiled app, then diff it against the contract) and differ in everything around it: scaffold
writes and surfaces only domain writes, because it precedes the implementation; verify never
writes and adds stale managed files, the effect and frontend boundary rules, completeness, and
the three workspace checks that run even when the app does not compile (the frozen adversarial
suite, the reserved framework resource, the production capability boundary). Any `marcel-pending:`
stub left in the sources blocks verify. A clean scaffold is therefore never a passed gate, and its
human report says so. Each command body is one module under `commands/` that only orchestrates.

`--workspace` defaults to `.`; without `--json` the report renders human-readable,
including each diagnostic's `expected`/`actual` and the whole compiler output, under a
heading that names the command's verdict (`ReportSubject`). The exit code comes from the report
(`ContractReport.exitCode`): 0 clean or a non-blocking change, 2 an invalid contract, a conflict
or a blocking change, 3 a compile error, 4 a tool or argument error. With `--json` anywhere in the
arguments, an argument error prints a `CONTRACT_TOOL_ERROR` report instead of the message.

The help is plain text in `help/`, which `./marcel` prints without starting Java. A new command
needs a file there and a place in `help/marcel.txt`, which lists what a person uses. When the CLI
parses it, it also goes in `Main.Arguments.commandsWithHelp`, and a group goes in `groups` and in
`./marcel`. `HelpSpec` and `scripts/test-help.sh` hold the files, the list and the commands
`./marcel` dispatches together. An argument error prints its message and names the help
to read, never the help itself.

The report is the CLI's output interface, and `report/diagnostics.scala` and
`report/diagnosticCodes.scala` own its vocabulary. Every diagnostic code is a case of one enum per
owning concern (`ContractCode`, `DriftCode`, `InspectionCode`, `CompletenessCode`, `I18nCode`,
`RequirementsCode`, `ToolCode`), and its wire name is the case name in UPPER_SNAKE_CASE
(`I18nFileInvalid` is `I18N_FILE_INVALID`), so a code cannot be misspelled at an emission site.
Severity belongs to the code: a case is an error unless it declares itself a warning (`case
PageUntested extends CompletenessCode(Severity.Warning)`), and a `Diagnostic` answers its code's
severity, so no emission site states one. A finding that is an error in one situation and a
warning in another is two codes (`UNOWNED_EXPOSED_OPERATION` for a registered operation,
`UNOWNED_OPERATION_DECLARATION` otherwise). `marcel-cli/test/fixtures/diagnostic-codes.json` maps
every wire name to its severity; `DiagnosticCodeSpec` holds it equal to the enums and other
readers of the reports can test against it, so adding, renaming or removing a code, or changing
its severity, updates the fixture in the same change. `ContractReport.from` is the only derivation
of a scaffold, verify or i18n verdict (changed, conflict or clean) from findings, changes and
pending scaffolds, and `ContractReport.amend` routes every later addition through it while a
failure verdict (invalid contract, compile or tool error) stands; `ContractReport.validated`
decides whether the contract itself is invalid.

The report is a verdict and never carries the app's inventory. `marcel app snapshot`
answers the `AppContractSnapshot` itself, always as JSON; its failures go through
the report like every other command's, and `--json` selects only that report's
format.

`marcel app bundle` links the page itself because scala-cli drops the linker options that make the
script small. It takes the license header from the app's `js/project.scala`, and it writes a Brotli
copy beside each `ShellAsset`, so it runs after every other step that writes one.

### Building the CLI

`./marcel` runs `java -jar "$MARCEL_CLI_JAR"` when that assembly is readable, else builds the
`marcelCli` sbt project and runs it on its classpath. In the archive that
`infra/app-sdk/build-sdk.sh` packs, it always runs the packed assembly. Where `infra/app-sdk/`
exists, it also owns `marcel new`, `marcel build`, `marcel deploy` and `marcel scala-cli`, which the
jar does not know, and it checks the machine for `marcel dev`. `marcel deploy --to cloud`
(`deploy-to-cloud.sh`) calls the CLI twice around the build: `cloud prepare`, which checks the
sign-in and the app's name and reserves a new name, and `cloud publish`. In that archive every
`scala-cli` it or its scripts call is the pinned one that `infra/app-sdk/bin/scala-cli` downloads. Three scripts own the build:

- `ensure-framework-jar.sh` packages `framework/{shared,jvm}` into
  `marcel-cli/.lib/marcel-framework-jvm.jar`, which `marcelCli` links. It rebuilds when
  `.lib/.framework-fp`, the dev framework version (`framework/scripts/framework-version.sh`),
  changes, writing a PID-named temp jar so concurrent builds do not collide.
- `package-assembly.sh <framework jar> <out>` runs `marcelCli/assembly`, always.
- `build-assembly.sh <out>` runs both and owns freshness: `<out>.fingerprint` digests the
  framework fingerprint and the CLI's `.scala` sources outside `test/`, and an unchanged
  fingerprint skips the build. It packages to `<out without .jar>.tmp.jar` (removed on any exit),
  then moves the jar and writes the fingerprint. `smoke-assembly.sh` and
  `infra/app-sdk/build-sdk.sh` call it.

The specs that compile fixture apps and `FrameworkTypesConformanceSuite` need
`.lib/marcel-framework-jvm.jar` and the framework's dependency classpath in
`MARCEL_FRAMEWORK_CLASSPATH`, which the build sets for the forked test JVM.

## Local development

`marcel dev` (`dev/`) is `infra/app-sdk/dev.sh`, which checks the tools and publishes the framework,
and then the CLI's `app dev`. These rules hold it together:

- Only the run that holds the lock in `data/dev/` changes the app's files. What writes into the
  workspace belongs in `infra/app-sdk/write-project.sh`, which the CLI runs then, not in `dev.sh`.
- `DevState` is the one answer about the app: `marcel dev status` and the script in the open page
  both read the file. It names the saved files it answers for, so a reader can tell a stale one.
- A build replaces the running app only when every part of it built. The parts and the sources each
  one reads are `BuildPart`; a source missing there never triggers a build. `SourceSnapshot.read`
  leaves out what no build reads, such as an editor's own files.
- The page is linked in this process: scala-cli's own link starts from nothing each time.
- The views for public pages build after the app is ready, so no save waits for them. `DevViews`
  withdraws the ones of an earlier page before the new page is served.
- The app runs its published runtime unchanged, except that `MARCEL_VIEWS_JAR` lets it replace those
  views without a restart. Its data stays in `data/dev/`, and neither `MARCEL_TOKEN` nor a
  `MARCEL_S3_*` variable reaches it.

## Marcel Cloud

`marcel login`, `logout`, `whoami` and `token` (`cloud/`) talk to the accounts service at
`CloudAddress.Default`, or the one that `MARCEL_CLOUD_URL` names. That service lives outside this
repository, so its answers are untrusted input and its HTTP contract cannot change from here alone.

- A token never reaches an error, a log or a `toString`. It is parsed where it enters, and only
  `token create` prints one.
- Standard output holds only a command's result, which a script may capture. Advice and failures go
  to standard error.
- `MARCEL_TOKEN` wins over the saved sign-in, and the saved sign-in is sent only to the address it
  came from. A refused token names which of the two to replace.
- No sign-in is left valid without a holder: `login` checks that it can save before it asks for
  approval, saves before anything else can fail, and revokes the sign-in it replaces. When one may
  stay valid all the same, the command names its address and says how to end it.
- Exit code 8 means that only a new sign-in or token helps. It is distinct from every other code so
  that an agent knows to ask its person.

## Translations

The CLI never translates: whoever writes the app does, in files the CLI prepares and checks.
`marcel i18n sync` reconciles the files with their English and `marcel i18n check` never writes.
Both report the same findings, on one of three subjects:

- With no flag, the app that `marcel dev` runs, whose texts and languages `DevTranslations` leaves
  in `data/dev/build/app-copy.json`. `marcel dev status` lists the same errors.
- `--jar PATH`, a packaged app. `marcel build` stops on this check.
- `--contract-only`, the contract translation, for a platform that shows the contract. An
  untranslated entry there is a warning, and no app command looks at it.

Rules that keep people's work and catch old translations:

- An app needs a catalog for each language in its `locales` except English, and nothing else.
- A catalog key is the English itself, except for an enum label and a plural's `other` form.
  `sourceTexts` records those, so a change to either makes the translation stale. An entry with no
  recorded English counts as current.
- `sync` never replaces a file it cannot decode.

`AppCopyReader` runs app code: it launches `marcel.i18n.CopyCatalogPrinter` in a subprocess (60 s
timeout), which initializes `app.Copy` and `app.AppMain`. Besides the app `marcel dev` starts, this
is the one CLI path that executes the app; `MARCEL_TOKEN` does not reach it.

## The API card

`marcel app describe` is the app's machine-made API surface, for whoever (usually an
agent) is about to write tests or scenarios against it: entities and their
rendered field types, commands, queries and live queries with their **wire names** and payload
shapes, effect payloads with their delivery declaration, temporal rules, write
constraints, enums, products, the access `AppMain` is given (entry, approvers, builder roles,
people authority), and every `OperationError` code the app states as a constant — a literal, or a
reference to an `inline val` in `RuleErrors`/`FrameworkErrors`, whose type carries the constant.

Like `app snapshot`, its success is not a `ContractReport` — it answers a
document (`apicard/ApiCard.scala`, `--json` encodes the same value the human
mode renders). Failures still go through the shared report, so exit codes stay
one table: 0 card, 3 app compile failure, 4 tooling/usage.

Two things make it trustworthy where a hand-built card is not:

- **Wire names come from the framework's own rule.** `WireName.ofSpecObject`
  mirrors `CommandSpec.name`/`QuerySpec.name` (`framework/shared/core/types.scala`,
  `framework/shared/read/QuerySpec.scala`): `getClass.getSimpleName` minus one
  trailing `$`. It is the spec OBJECT's name and never the args type's — a spec
  may be `object AvailableSlotsQuery extends PublicQuery[AvailableSlotsArgs,…]`,
  and only `AvailableSlotsQuery` reaches the wire. A spec that OVERRIDES `name`
  reports the literal, or reports the name as uninspectable rather than falling
  back to a derivation the app deliberately replaced.
- **It names its own limits.** The card compiles the jvm platform only, so the
  Scala.js-exclusive surfaces (the route table, page `Model`/`Msg`/`init`/
  `update`) are out of scope — and the card carries that list, because a reader
  cannot otherwise tell an absent surface from an empty one.

`AppDescribeCommand` asks `AppInspection` for the jvm platform only and assembles the
card from two of its results: the contract inventory `ContractInventory` produces, and
the facts `ApiCardReader` adds (effect payloads and their
`EffectRequestedMeta`, literal error codes with the declaration they sit in,
spec `name` overrides). `ApiCard.from` is the pure assembly and is where every
decision the card makes lives.

## App inspection

`AppInspection` is the one way to read a compiled app: `inspect` reads both platforms,
`inspectJvm` only the jvm one (the api card's path). It checks the app's Scala line against the
inspector's once, compiles each platform once through `ScalaCliCompiler` into a destination that
is always removed, and reads that platform's TASTy in ONE inspector boot that runs every pass:
`ContractInventory`, `ApiCardReader`, `EffectBoundaryRule`, `PublicPagesRule` and — when the app
has a `jvm/services` layer — `DomainWriteRule` on jvm; `ContractInventory`,
`FrontendBoundaryRule` and `PublicPagesRule` on Scala.js.

Rules run whichever command asked, and each rule's result is a `PassOutcome`: its findings, or
the typed crash of that one pass. `inspect` answers `InspectedApp(contract, rules)`, where
`contract` is one snapshot or the findings of the two source-root rules below.

Both builds compile `shared/`, so every shared declaration is seen twice. `SourceRootOwnership`
reads each fact once, from the build that owns its `SourceRoot`: `shared/` and `jvm/` from the
jvm snapshot (the only one that sees handlers and `AppMain` registration), and from the Scala.js
snapshot what is declared under `js/` plus the facts only it collects (routes, page wiring and
`builtCommandHandleRefs`, wherever declared). Nothing is deduplicated; when a `js/` product or
declaration shares a simple name with a `shared/` or `jvm/` one, the latter wins the lookups by
name (`AppContractSnapshot.productsByRef`, and `topLevelDeclarationsByRef`,
both ordered by `SourceRoot.namePrecedence`). An operation is placed by its spec object
(`specSource`); argument drift points at its arguments' class (`argumentSource`).

Two rules replace any cross-platform comparison. An entity, enum, operation, lifecycle or
temporal rule must be declared under `shared/`, so both builds compile one declaration of it;
one declared elsewhere is `CONTRACT_SURFACE_OUTSIDE_SHARED` at its file. Outside `shared/` only a
literal `TemporalRules.of(...)` member counts as a temporal rule set, so an alias or wrapper in a
service is not mistaken for one; inside `shared/` every member typed as a set is held to the
literal shape. And a `shared/` file
only one build compiled (a per-file `//> using target.platform`) is
`SHARED_SOURCE_ON_ONE_PLATFORM`, once per file: a presence check by ref of its contract surfaces
in both directions, and of its declarations by symbol when only Scala.js compiled it, since the
jvm snapshot is the one that owns `shared/`.

`ContractDiff.compare(contract, snapshot)` compares the snapshot with the contract as one list of
facet calls, each a pure function of the two: `ModelDrift` (Schema membership, entities, enums),
`AccessDrift` (the access `AppMain` is given against the contract's resolved `accessPolicy`:
`ACCESS_POLICY_MISMATCH`, or `UNINSPECTABLE_ACCESS_POLICY` when it cannot be read; both concern
the app's declared access policy, unlike `ACCESS_MISMATCH` and `UNINSPECTABLE_ACCESS_DECLARATION`,
which concern one operation's `access`),
`LifecycleDrift`, `UseCaseDrift` (operations, handlers, registrations, access, navigations),
`WriteConstraintDrift`, `TemporalRuleDrift`, and derived object-shape names a non-product
already holds. `DriftDiagnostic` builds the two findings the facets share, a missing declaration
and an expected/actual mismatch from one `Divergence` pair, and `FieldDrift` compares a field
list (entity fields, operation arguments) by name and order, then by type.

`ActualAccess` holds the access facts the inspector can read (`Public`, `Authenticated`,
`Scoped(scopes, mode)` with a non-empty sorted scope set, `Custom`) and is written with its own
`ActualAccess.Kind`, the contract's kinds but `owner`. Equality compares the facts the inspector
can read: `Scoped` compares its scope set and mode, and its only factory writes a single scope as
all-of, since any-of and all-of then enforce the same thing; `Custom` compares by kind alone, so
`sameUser`, any unrecognized builder and a contract `custom` rule all equal one another. The
scopes are read from the scope builders' own arguments. `AccessClassification` reads the rule
through `FrameworkCall` (past imports and through transparent inline calls, each `.or` operand
and a transition's `access` through its own bindings), folds its structure and answers only
what the runtime enforces exactly: a single builder is its own access (`sameUser` is
`Custom`), and `.or` between `requireScope`/`requireAnyScope` rules is any-of over their scope
union. A non-transparent inline call stays unexpanded in TASTy, so it reads like any other
helper. Every other rule is `Custom`: any `.and`, any `.or` that involves `public`,
`authenticated`, `sameUser`, `requireAllScopes` or a rule that is not a builder (a named val
or a helper that is not transparent inline included), a rule after any statement other than
an import, and a rule whose call or binding (an inline argument binding or a val the compiler
lifts an argument into) contains a `return`, since such a statement or `return` can change
the result. A `Custom` actual against contract `public`, `authenticated` or `scoped` access is
a mismatch whose hint says what the CLI reads exactly and what reads as custom (a named val, a
helper that is not transparent inline, a statement other than an import before the rule, or a
`return` inside it). For `ACCESS_MISMATCH` it says to
declare `custom` access with a described rule when the rule is intended as written, and
otherwise to write the declared builder directly. For `LIFECYCLE_ACCESS_MISMATCH` it says that
an edge no use case drives may declare only that builder, and that a rule intended as written
belongs to the command of a use case that drives the edge, with the access dropped from the
Scala transition. A single scope builder or an any-of `.or` chain given any scope the inspector
cannot read, even next to readable ones, is `UnreadableScope` (kind `scoped`, written with
`"readable": false` and no `scopes`); `Custom` takes precedence, so
`requireScope(computed).or(authenticated)` is `Custom`. `UnreadableScope` equals no expected
access, so it is always a mismatch. When the contract expects scoped access, its hint says to
pass the `AppScope` enum cases directly. A spread sequence (`requireAnyScope(scopes*)`) is one
such unreadable scope, even when empty. The one framework scope an app can name,
`PermissionScope.MarcelAdmin`, reads as its wire value. `ActualAccess.expectedFor` is the one
mapping from a contract `Access` to it. The framework has no builder for contract `owner` access
(the caller owns the row an argument references), so the Coder writes that rule and it is
expected as `Custom`, like a contract `custom` rule. A spec's access is a `SpecAccess`:
`Declared(access)`, or `Uninspectable` when the spec has no `access` member
(`UNINSPECTABLE_ACCESS_DECLARATION`). A transition always has an access: omitted is
`Authenticated`, an unrecognized builder is `Custom`.
A transition's structure is compared without its access. An edge a use case drives
must declare neither access nor a guard, since the driving command enforces both
(`DECORATIVE_POLICY_ON_OWNED_TRANSITION`). On an edge no use case drives, literal access
(public, authenticated, scoped: `Access.isLiteral`) is compared with the contract
(`LIFECYCLE_ACCESS_MISMATCH`), and any other access needs implementation review
(`UNINSPECTABLE_LIFECYCLE_ACCESS`).

The calling command decides which rules it surfaces, and a
rule's crash fails only a command that surfaces it (`SurfacedRuleSet`): `app scaffold` surfaces
domain writes, `app verify` adds both boundary rules, `app snapshot` and `app describe` surface
none. Only the
contract inventory (and, for `inspectJvm`, the card facts) fails the platform itself.

Failures are `InspectionFailure`: `AppDoesNotCompile` is exit 3 (including a workspace without
`shared/`); `InspectorIncompatible`, `ToolFailed` and `UndecodableCalls` are exit 4. `ToolFailed`
names its stage — `project.scala` could not be read, scala-cli could not be launched or its
destination created, the TASTy inspector failed, or a pass the command surfaces threw.
`UndecodableCalls` carries the `InspectorFault`s of the framework calls the contract inventory
cannot decode, put in words only by `report`. A pass maps positions to workspace files only through
`WorkspaceSources`.

A pass is a `TastyPass[A]`: it reads one `WorkspaceTasty` (the platform's trees and
`WorkspaceSources`) into its result, which the pass keeps because `Inspector.inspect` returns
`Unit`, and a pass the inspector never invokes (no TASTy file to read) yields the empty result it
declares. `WorkspaceTasty` answers the app-owned definitions (`AppDefinitions`: every definition
declared in `package app` with its location and `SourceRoot`), every application with its
enclosing definition, and `FrameworkSymbols`, which resolves each `FrameworkMarker` (the framework
types `FrameworkTypes` names) to its class symbol once per read. A marker the platform's classpath
lacks matches nothing; it is found by walking package declarations, because a lookup by full name
would stub the missing class and fail the read. It also resolves the standard tuple types once
(`isNamedTuple`, `namedTupleElements`), so a tuple is recognised by symbol, never by a type's name.

The inspection names each kind of job one way. A **Reader** reads one part of the app out of its
compiled output into data, mostly from TASTy (`DeclarationReader` → `DeclarationSurface`,
`ApiCardReader`) and once from the running app code (`AppCopyReader`). The **Inventory**
(`ContractInventory`) assembles the readers' surfaces into the `AppContractSnapshot`. A **Rule**
holds app code to a boundary and answers findings (`DomainWriteRule`, `EffectBoundaryRule`,
`FrontendBoundaryRule`, `PublicPagesRule`), from a TASTy pass or, in a compile-free mode, from the sources
(`DomainWriteRule.inspect`). A **Check** compares the contract or workspace files against an
expectation or the snapshot (`AdversarialSuiteCheck`, `AuthPageCopyCheck`, `CompletenessCheck`,
`ContractTranslationCheck`, `AppCatalogs`, `JsonSchemaCheck`). A **Command** is one CLI verb under
`commands/`.

`ContractInventory` assembles the snapshot from one reader per surface over the same
`WorkspaceTasty`; its result is the snapshot, or the `InspectorFault`s its readers met.
`AccessDeclarationReader` follows the `access` argument of `AppMain`'s `MarcelApp` constructor to
the `DeclaredAccess(...)` it holds and decodes it into the framework's own types. Any other shape,
including an `AppMain` whose constructor call sits in an intermediate parent, is `Unreadable` with
a typed cause, never absent.

The readers read framework DSL calls only through `FrameworkCall`. An argument is read by its
parameter name, listed in `FrameworkTypes.ParametersReadByName`, or by position only for a call
with one value parameter or a single vararg parameter. Two readers read by position anyway:
`PageReader` takes the receiver of a page's spec extension (`.action`, `.form`, `.query`,
`.watch`), in Scala.js-only sources the conformance suite cannot check by name, and
`OperationReader` reads every parent-constructor argument of a handler, counting only one that
resolves to a declared spec.
`FrameworkTypesConformanceSuite` checks the listed names against the framework jar, so a
framework rename fails a test instead of an app.

A `MissingArgument` (`Omitted`, `NotDeclared` or `NotSupplied`) is the only error an
`InspectorFault` holds. Each reader decides what a decode error means for the argument it reads:
a framework default it takes, a fault, or the app's own issue (`Positional`, `NotStringLiteral`,
an unreadable lifecycle declaration). The contract inventory fails with the faults as
`UndecodableCalls`; a reader without an issue channel (routes, the API card) skips what it cannot
read.

A lifecycle declaration the pass cannot read is an `UnreadableLifecycleDeclaration` with a typed
reason, one for each argument of the call it cannot read: a non-literal or empty transition
name, a state field that is not a selector, an `initial`/`to` that is not a case named itself, a
`from`/`terminal` that is neither such a case nor a literal `List(...)`/`Set(...)` of them, a
listed transition that is not its val's name (an inline `transition(...)` or a spread `edges*`),
or a val a given lists whose body is not a `transition(...)` call (an alias or a helper's
result), reported at the given once per such val and named in the message. `LifecycleDrift`
renders it as `UNINSPECTABLE_LIFECYCLE_DECLARATION` with that reason's message and hint. Only
what the runtime registers counts: an unreadable given state machine skips that entity's
lifecycle comparison, an unreadable transition the given lists leaves the read ones compared (a
read transition the contract lacks, or read ones out of the contract's order, still drift), and
an unreadable state machine that is not a given is `UNREGISTERED_LIFECYCLE_DECLARATION` like a
readable one. `marcel app scaffold` counts every transition of an entity with an unreadable
declaration as declared, so it writes no obligation or test stub for one the app may already
have.

## The frontend boundary

`app verify` holds generated frontends to one rule: page code sees only Scala
values. Imperative browser work lives in exactly two escape hatches — custom imperative widgets
under `js/widgets/` and ports under `js/ports/` — and everything else under `js/` is page code.

The inspection runs inside `AppInspection`'s Scala.js boot, alongside
`EffectBoundaryRule` in the jvm one. Only `app verify` surfaces both, next to
every other contract diagnostic in one report — so a publish cannot skip them, while
`app scaffold` stays silent about them because it precedes the implementation.

`FrontendBoundary` is the whole policy as pure functions (`FrontendSource`,
`FrontendBoundaryViolation`); `FrontendBoundaryRule` reads it off typed TASTy, so an aliased
import and a fully qualified spelling are one reference. Four diagnostics:

- `FRONTEND_BOUNDARY_VIOLATION` — page code references `org.scalajs.dom` or `scala.scalajs.js`.
  `scala.scalajs.js.annotation` is exempt: `App.scala` must carry `@JSExportTopLevel` and an
  annotation is not imperative code.
- `FRONTEND_HATCH_PUBLIC_MEMBER` — a widget companion or port object declares a member of its own
  that is neither `private` nor `protected`, reported where the member is declared. `private[app]`
  counts as public, because every app source is `package app` and the hatch directories are not
  packages: there is no narrower qualifier to express.
- `FRONTEND_HATCH_LEAK` — the call-site backstop. A page naming something from a hatch directory
  that is neither the hatch object nor a page-visible data type declared there; it exists for the
  plain helper objects two hatches share, which have no declaration-site rule to hang on.
- `FRONTEND_STRING_URL` — page code sets a link URL as a string: Tyrian's `href`, or any Tyrian
  builder given the attribute name `"href"` (any letter case) as a literal or a constant, in the
  position that names the attribute (`FrontendBoundary.attributeNameFormOf`). A name only a
  runtime value carries (a spread sequence, a computed string) is not read. Tyrian's
  `Nav.pushUrl` and `Nav.loadUrl` (`FrontendBoundary.isStringNavigation`) are reported too. Links
  go through the framework's `Link`/`NavLink` and navigation through `PageEffect.Navigate`, whose
  targets are typed.

A data type declared at the top of a hatch file is page-visible by design — a page builds props
with it and matches events on it — so its own public members are page-reachable code and get
`FRONTEND_BOUNDARY_VIOLATION` if they reach the browser and `FRONTEND_STRING_URL` if they link or
navigate by string. Page-visibility is transitive through data, so an enum's cases are
page-visible while a data shape nested inside a hatch object is not.

The hatch bases are the Scala.js-only `FrameworkMarker` entries (`isScalaJsOnly = true`) in
`FrameworkMarker.hatchBases`, matched by symbol through `FrameworkSymbols`. They are named by a
string rather than a `classOf` derivation because the framework jar the CLI links is JVM-only.

## Public pages

`PublicPagesRule` runs on both platforms and only `app verify` surfaces it. The Scala.js pass, which
has the route table, compares each `PublicPages(...)` entry with it and with the entries before it:
an address without a route, a described page that requires login, an address listed twice or taken by
an earlier entry, and a described address that also fits URLs of an earlier route the declaration
does not list first are `PUBLIC_PAGE_ROUTE_MISMATCH`. A static address that a route also has, a
`StaticPage` without a `StaticView`, and a `StaticView` or `StaticUrl` without a `StaticPage` are
`STATIC_PAGE_MISMATCH`. An entry, or the address of a `StaticView` or `StaticUrl`, not written in
place is `PUBLIC_PAGES_UNREADABLE`. Both passes require the platform's entry point to override
`publicPages` once the declaration has an entry (`PUBLIC_PAGES_NOT_CONNECTED`). Addresses are read
with the framework's own `RoutePatterns`, so the rule and the `Routes(...)` macro agree on which
URLs two addresses share.

A static page has no route, so a `navigation` use case with its address counts as declared.

## Code layout

One package per directory, `marcel.cli.<directory path>`. Dependencies point down this list,
never up, and no two packages depend on each other: a module that two packages need lives in the
lower one. Code that is private to the CLI is `private[cli]`.

- `Main.scala` — argument parsing into a `Command` ADT and dispatch; the composition root, which
  builds the HTTP clients.
- `commands/` — one module per command body; each only orchestrates the packages below.
- `dev/` — the `marcel dev` loop, its state file and `marcel dev status`.
- `page/` — the page linked to one script, for development or a build, and its Brotli copies.
- `cloud/` — the Marcel Cloud account commands, their HTTP client and the saved sign-in.
- `i18n/` — check and sync of the app catalogs and of the contract translation.
- `drift/` — the inspect-and-diff step scaffold and verify share, the `ContractDiff` facets and
  the completeness check.
- `scaffold/` — the scaffolders, source edits, generated blocks and scaffolder-owned files.
- `apicard/` — the API card.
- `inspection/` — `AppInspection` and its TASTy passes: `readers/` turn compiled output into
  surfaces, `rules/` hold app code to a boundary, `tasty/` owns reading TASTy and the framework
  vocabulary, `inventory/` holds the snapshot types.
- `contract/load/`, `contract/rules/`, `contract/model/` — reading the contract, its semantic
  rules, and the decoded model with its resolver.
- `compile/` — one platform compiled, into a destination that is removed or that the caller owns.
- `workspace/` — `WorkspaceLayout` (every module that touches the workspace takes it instead of a
  bare `Path`) and the compile-free workspace checks.
- `env/` — every environment variable the CLI reads.
- `report/` — the report, its status and exit code, and every diagnostic code.
- `naming/` — wire and prose spellings derived from Scala case names.

Specs live under `test/` in the directory and package of the module they mainly test; a spec
that drives a module from a higher package to test a lower one stays with the lower one.
