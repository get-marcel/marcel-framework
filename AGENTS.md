# AGENTS.md

**30 years of software best practices that LLMs can't skip. Enforced by the
compiler and runtime.**

Marcel is a fullstack framework where LLMs can't skip the best practices our
industry has accumulated over the past 30 years: the compiler and runtime
enforce them.

The framework's central design choice is a constrained, typed vocabulary that
prevents categories of app bugs. Optimize apps for correctness, ease of
change, and ease of explanation.

`framework/BEST-PRACTICES.md` lists those practices and what enforces each one
today. Update it in the change that adds or removes an enforcement.

This file owns repository-wide rules. Before changing a subsystem, read its
nearest `AGENTS.md`: `framework/AGENTS.md` or `marcel-cli/AGENTS.md`.
`framework/APP-CODER-AGENTS.md` is for the Coder, not for this repository.

## Working agreement

- Use `scripts/sbt.sh` to run sbt. It reuses one warm server per worktree,
  which keeps the environment it started with. Set `MARCEL_SBT_BATCH=1` when a
  run must read the caller's environment. After editing `build.sbt` or
  `project/`, and when you finish a task, run `scripts/sbt.sh shutdown`.
- Never commit a plan file or a one-off script. Put lasting rationale in an ADR
  under `docs/adr/`.
- Prefer the best app interface over compatibility layers.
- `project/FrameworkBuild.scala` holds the framework's build settings, since
  other repositories build a copy of the framework. Keep `build.sbt` to project
  declarations.

## Vocabulary

- **App**: source, built artifact, and event-sourced state.
- **App user**: a person using one app. Identity is local to that app.
- **App membership**: the framework-owned admission state of one app user:
  **Invited**, **Awaiting approval**, **Active**, or **Removed**.
- **Entry mode**: how people receive membership: **Invite-only**, **Open
  sign-up**, or **Approval-required sign-up**.
- **AppContract**: the typed product and public-interface document at
  `.studio/app-contract.json`. Readers may fall back to legacy
  `.studio/use-cases.json` only when that file is absent.
- **Effect job**: the job that runs a tracked effect.
- **Builder**: the person who asks for an app and decides how it works. The
  bootstrap call makes them its first administrator.
- **Coder**: the agent, or person, that writes an app.
- **Platform**: a product outside this repository that builds or hosts apps with
  a copy of the framework. It may drive the Coder.
- **Supervisor**: the process that starts an app, promotes its writer and makes
  its admin calls. An app hosted on its own has none.

## Founding invariants

Stop and discuss any proposed change that conflicts with these rules.

1. The append-only log is the source of truth. S3 is canonical in production;
   per-app SQLite is canonical in development and only a materialization in
   production. In-memory state is a projection of the log.
2. One writer appends each transaction to SQLite and fsyncs the local commit.
   Production acknowledges the write only after the canonical S3 log holds its
   events.
3. Replay is deterministic: it only applies persisted events and never
   repeats external effects. External writes react to committed facts,
   except a declared upload, which the runtime writes before commit and
   framework cleanup deletes when nothing references it.
4. Migrations run lazily on read. They never rewrite the log.
5. An event is JSON, in memory and in the S3 log. SQLite holds it in a compact
   form from which the same JSON comes back. Framework and generated code
   remain typed, with conversion at system boundaries.
6. Pure code needed by clients belongs in `shared/` and cross-compiles for JVM
   and Scala.js. Frontend and backend share types, codecs, visible-state
   repositories, validations, policies, and optimistic declarations. JVM
   root-aggregate Services retain canonical write authority, even when their
   internal work is pure.
7. Handlers are synchronous and perform I/O inline, with no callbacks or
   adapter indirection; command handlers only read. The runtime runs blocking
   handler work on platform threads. When a handler throws, none of its drafts
   persist; the runtime may record the failure, such as a command rejection.

## Repository-wide code rules

- Use Scala, Bash, or TypeScript, with English identifiers and comments.
- Use module, interface, abstraction, dependency, boundary, or integration
  point as appropriate.
- Parse data once where it enters the system, then trust the resulting type.
  Prefer parsed types, ASTs, DOMs, and library parsers over regex or direct
  string manipulation.
- JSON we read is typed too. Decode fixed shapes into case classes or enums with
  derived Circe decoders. Validate domain semantics on the decoded value outside
  its codec. `RawDb` and schema-generic operations retain raw JSON. Keep manual
  decoders to one line or formats where automatic decoding is genuinely
  cumbersome.
- Prefer functional combinators when they read clearly. Use imperative control
  flow when it is shorter or clearer.
- Give IDs, money, quantities, and other confusable primitives distinct types.
  Use enums or unions for closed sets. Model state-dependent values as variants,
  and make a field optional only when absence is a valid domain state.
- **Fail fast.** What code needs is required: when it is missing or invalid,
  stop at the first point that can tell (startup for settings, the boundary
  for input) with an error that names it. Off, empty and unknown are explicit
  values someone chose.
- Return expected failures as typed values. Keep them structured until the
  user or operator boundary renders prose. Use `toString` for a single text
  representation; name separate renderers for distinct audiences or formats.
  Reserve exceptions for programmer errors and corrupted state.
- Pass I/O dependencies into the function that uses them. Construct
  process-scoped clients at composition roots. Reuse the one owning integration
  module for each external system.
- Name a Scala file for its one main type, with its companion and small
  related types, in PascalCase (`PageModel.scala`). Give a file of several
  types of equal weight, or of only top-level defs, vals, givens, or
  extensions, a descriptive lowerCamelCase name (`ports.scala`). Names fixed by
  a tool (`project.scala`, `*.test.scala`) keep their form; no file name uses
  kebab-case or snake_case.
- Name non-database storage and persistence modules `*Store`, and
  database-based persistence modules `*Repo`. Give each repository or store
  its own file, named for the module. Group repositories under `db/` and stores
  under `stores/` within their owning subsystem or compilation scope.
- Keep transport handlers thin: parse and authenticate, call the owning
  operation, and encode a typed response. Put workflow, concurrency,
  idempotency, and infrastructure decisions behind that boundary.
- Model HTTP resources and state with stable nouns, methods, and statuses. Use
  an action endpoint only when resource operations cannot express the command.
- Name identifiers for their domain value. Avoid abbreviations, generic names,
  bare adjectives, and single letters outside tiny lambdas. Boolean names ask
  a question with `is`, `has`, `should`, `can`, `was`, `needs`, `are`, or
  `did`; `ok` is the result-discriminant exception.
- Order parameters by domain importance: identifiers and operation inputs,
  execution configuration, then infrastructure dependencies. Use non-empty
  collection types whenever emptiness is invalid.
- Import types instead of spelling fully qualified names inline, except to
  resolve a real collision or clarify an unusual ownership boundary.
- Use concise Scaladoc or JSDoc on public APIs to document observable contracts,
  constraints, and examples that types and names cannot express. For ordinary
  implementation comments, state only maintenance constraints that code cannot
  express, on one line of at most 80 characters including its marker. Put
  history, change rationale, and implementation inventories in the PR.
- Use `AGENTS.md` for purpose, ownership, invariants, working rules, and
  conditional navigation. Put implementation details in source code or a
  focused reference. Do not turn an agent guide into a class, method, schema,
  event, or configuration inventory.
- When nearby code violates these rules, bring the relevant part into
  compliance when that remains safely in scope. Remove semantic duplication;
  separate representations require a real domain or lifecycle distinction.

## Verification

Run the smallest relevant compilation and focused tests. CI owns the full
suite, so do not run `./test.sh` without arguments locally unless asked. Before
every commit, run `./fmt-changed-files.sh`.

| Changed area          | Required compilation                  |
| --------------------- | ------------------------------------- |
| `framework/jvm/`      | `./compile-framework-jvm.sh`          |
| `framework/js/`       | `./compile-framework-scala-js.sh` and `./compile-framework-views.sh` |
| `framework/views/`    | `./compile-framework-views.sh`        |
| `framework/shared/`   | The three framework compilation scripts |
| `marcel-cli/`         | `./compile-marcel-cli.sh`             |

```bash
scripts/sbt.sh 'frameworkTests/testOnly marcel.test.EntityValidationsSpec'
scripts/sbt.sh 'frameworkJS/testOnly generatedapp.PageModelVisibilitySpec'
bash marcel-cli/ensure-framework-jar.sh
scripts/sbt.sh 'marcelCli/testOnly *.ContractLoaderSpec'
```

Building an app needs scala-cli's power mode, once per machine:
`scala-cli config power true`.

- `framework/test/` holds the JVM specs, `framework/test-js/` the Scala.js
  specs and `framework/test-shared/` those that run on both. Fixtures that
  consumers of the framework also use live in `framework/test-support/`.
- Every public pure function needs a direct unit test. Test observable
  behavior through the module's interface.
- Leave `framework/version.txt` alone in ordinary pull requests. The maintainers
  decide when a release changes it.
- A change to a Maven dependency needs `./generate-third-party-libraries.sh`. It
  names each library version whose license notice is neither in its jar nor
  recorded in `project/ThirdPartyLibraries.scala`.
- A change to an endpoint every app serves needs `./generate-contracts.sh`.
  Read `.agents/skills/cross-service-breaking-changes/SKILL.md` first.

## Pull requests

Every pull request goes through `.agents/skills/review-rounds/SKILL.md` before
it merges. Read it by path, not by skill name.
