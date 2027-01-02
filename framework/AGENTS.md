# Framework — AGENTS.md

Loaded when you work inside `framework/`. Repo-wide principles and
conventions live in the root `AGENTS.md` and still apply.

**Not to be confused with `framework/APP-CODER-AGENTS.md`.** That one is not for you: it is the
reference + skill router for the Coder, who writes *apps on top of* Marcel. This file is for
whoever changes the framework itself.

## Scala conventions

These conventions apply to all repository Scala.

- **Use Scala 3 syntax.** Use indentation, `if then else`, and
  `for ... yield`, without braces around control structures.
- **Parse at the boundary into Scala domain types.** Use types such as
  `RefTo[E]`, `NonEmptyString`, and `MoneyCents` where raw input enters, then
  trust those types downstream.
- **Centralize environment access.** Each process reads and parses its
  environment in its owning configuration module at startup and fails when a
  required variable is missing. Keep `sys.env` and `System.getenv` there, and
  migrate a scattered read when touching its file.
- **Model absence with `Option` and actionable failure with `Either`.** Return
  `Option[A]` when a lookup may normally find nothing. Return
  `Either[DomainError, A]` for failures the caller must distinguish or act on,
  using a domain-specific sealed trait or enum rather than `String`. A missing
  value required by the operation is such a failure; convert it at that
  boundary with `option.toRight(DomainError.NotFound)`. Use
  `Either[DomainError, Option[A]]` only when both failure and normal absence
  are possible: `Left(error)` is failure, `Right(None)` is a successful lookup
  with no result, and `Right(Some(value))` is a successful lookup with a
  result. `map`, `flatMap`, and `for` preserve `Left`; do not erase an
  actionable error into `None`. Prefer these standard types over custom
  outcome enums such as `Found(value) | NotFound | OtherFailure` that express
  the same contract. Use a custom outcome enum only when the domain has
  outcomes beyond presence, absence, and failure. `Found` outcome cases should
  therefore be rare. Equivalent enums in this codebase are legacy; replace
  them and migrate their callers when they fall within the current change's
  safely relevant scope.
- **Encode Scala states in the type.** Put state-dependent fields only in the
  relevant enum or sealed-trait case. Use an enum for every fixed value set.
- **Use Cats non-empty collections when emptiness is invalid.** Prefer
  `NonEmptyList` and `NonEmptySet` wherever the domain permits.
- **Encode typed HTTP responses at the boundary.** Define a response DTO,
  derive its Circe encoder or codec, and pass the value to the http4s or
  framework response encoder. Do not assemble responses with `Json.obj`,
  maps, or JSON strings.
- **Keep Scala immutable.** Use no `var` or mutable collections outside a
  measured hot path. Keep any exception local and state its reason in a
  comment that follows the root comment rule.
- **The `$` I/O suffix is TypeScript-only.** Do not add it to Scala method or
  function names, including Scala.js. Existing Scala names with this suffix
  are legacy, not precedent.
- **Keep `/*` out of Scaladoc text.** Scala 3 treats comments as nested, so
  `/apps/<uuid>/*` opens another comment and fails parsing. Write
  `/apps/<uuid>/...` or another spelling.
- **Contain app code.** Cats Effect stops the process on a `StackOverflowError`
  or `LinkageError`, even inside `attempt`. Call code an app wrote through
  `blockingAppCode` where it runs in its own `IO`, `AppCodeFailure.caught`
  instead of a `try` with `NonFatal`, or `AppCodeFailure.contained`, so that a
  bug in it fails one run.

Framework builds use `-Wvalue-discard` and `-Wnonunit-statement` under
`-Wconf:any:error` in `project/FrameworkBuild.scala`, so silently dropping a `Left` is a
compile error.

`framework/shared/` is pure by construction, so the root rule on direct unit
tests covers its projections, validations, migrations, and policies.

`UrlString.parse` is the one URL rule for the decoder, `FieldConstraint.Url`
and `UrlString("...")` literals. A saved URL it rejects is bad data to fix,
never a reason for a looser read. The contract schema pattern documents a
looser superset.

## Code layout

Packages follow folders: every file under `shared/`, `jvm/` and `js/` sits
in a subpackage named for its folder, with no root-package file, alias or
forwarder. The one exception is `jvm/server/AppWebSocket.scala`, in an
`org.http4s` package: http4s shows the WebSocket of a response only to its own
code. Apps import the app-facing packages they use (`import marcel.core.*`);
`framework/API-CHEATSHEET.md` lists each area's imports.

- **`framework/shared/`** (cross jvm+scala-js, pure): what backend and
  frontend reuse identically. App-facing: `core`, `entity`, `values`,
  `forms`, `read`, `policy`, `rules`, `async`, `evolution`, `routes`,
  `codec`, `effects`, `events`, `jobs`, `appaccess`, `i18n`, `llm`, `extras`,
  and `testkit` for tests. Internal, never imported by app source: `macros`,
  `write`, `schema`, `sync`, `native`, `transport` and the shared half of
  `auth`. System entity `User` (in `entity`) carries no secrets.
- **`framework/test-shared/`**: specs that run on both the JVM and Scala.js.
- **`framework/jvm/`** (JVM-only): `boot` (`MarcelApp`, startup), `handlers`,
  `runtime` (the `Runtime[IO]` and its log storage), `server` (http4s routes,
  the Netty server that runs them, see `docs/adr/0009-netty-http-server.md`, and
  the per-app entrypoint), `auth` (app-facing: credentials and user registration),
  `effects` (ports and their fakes), `simulator`
  (`MarcelSimulator` runs a `Scenario` in process, with a fake for every port
  and a loud refusal for any port that has none). Generated apps get a seeded
  `test/ScenarioSpec.scala` and the doctrine in the `tests` skill; the publish
  gate runs their suite, so a broken use case blocks the app update.
- **`framework/jvm/contracts/`** (`marcel.contracts`): `CustomTypeSchemas`,
  the one owner of Tapir `Schema`s for framework custom types (domain
  primitives, `Email`, `RefTo`, `User`, `PermissionScopes`, `LocalTime`).
  `LocalDate` and ISO `Instant` keep Tapir's `date` and `date-time` formats.
  A schema documents every raw value the type's Circe decoder accepts, so a
  normalizing decoder (`Email`, `PhoneNumber`, `UrlString`, `Slug`) gets a
  looser schema than its canonical output. Numeric strings are the
  exception: Circe's `Int` and `Long` decoders accept `"5"`, but the contract
  documents only JSON numbers. Patterns spell whitespace out as explicit
  classes, so Java and ECMA-262 regexes agree. A `MarcelCodec` DTO derives its
  schema under `import MarcelCodecSchemas.given`, which adds the epoch-millis
  `Instant`; under `CustomTypeSchemas.given` alone, Tapir documents `Instant`
  as ISO text. Give a new custom type its schema here and a case in
  `framework/test/CustomTypeSchemasSpec.scala`, covering encoded values and raw
  inputs the decoder accepts. `AppServedSchemas` is the exception: its
  `LoginMethod`, `OperationError`, `Message` and `Arg` schemas document what
  apps write, since only responses carry them. A fixed-string enum extends
  `WireNames`; a schema whose fields are listed rather than derived uses
  `ProductSchemas`. Tapir is a dependency of
  `frameworkJvmSettings` in `project/FrameworkBuild.scala` only: code under `shared/` and `js/` never
  imports `sttp.tapir`, so it stays out of every Scala.js bundle.
- **App server paths:** routes that only the framework's own clients and a supervisor call live
  under `/__marcel/`. Only the `/auth/<page>` HTML pages, `/webhooks/<name>` and `/assets/**` live
  outside it, because people and providers open those URLs, and so do `robots.txt` and the sitemap
  files, which crawlers look for at the app's base.
  `framework/test/ReservedNamespacesSpec.scala` enforces both rules.
- **App-served contract endpoints** (endpoints a supervisor calls on an app): each is a Tapir
  endpoint beside its route (`auth/BootstrapContract.scala`, `SchemaContract.scala`,
  `SupervisorControlContract.scala`, `AccessOverviewContract.scala`), served through
  `AppServedContract.routes`, or `actorRoutes` when the endpoint reads the signed-in actor, and
  listed in `AppServedContract.documentedEndpoints`, which `./generate-contracts.sh` renders as
  `contracts/openapi/framework-app-served.openapi.json`. Its DTOs describe the wire apps send, and
  a supervisor decodes app responses with them. Every route that requires `marcel:admin`, DSL or
  Tapir, takes its error responses from `AdminAccessContract`. A JSON request body uses
  `JsonRequestBody`, whose 400 messages match the floor apps, which decode with http4s. An
  http4s DSL route reads its JSON body through `RequestEntityDecoder`. Read any other JSON a
  client sends through `RequestJson`, which limits its nesting. Apps stay pinned, so load
  `.agents/skills/cross-service-breaking-changes/SKILL.md` before changing one: the floor
  payloads in `contracts/floor/` must keep decoding. Give each new status or variant an example in
  `framework/test/AppServedContractConformanceSpec.scala`.
- **`framework/shared/extras/`** (`marcel.extras.<area>`, cross jvm+scala-js):
  `marcel-extras` — domain-flavored helpers that recur across apps but are not
  a boundary every app crosses. **Two rules**, enforced by
  `framework/test/ExtrasBoundarySpec.scala`: extras may import only
  `marcel` packages and the std lib (no circe/iron/cats/http4s), and core —
  `framework/{shared,jvm,js}` outside `extras/` — must never reference
  `marcel.extras`.
- **`framework/js/`**: Scala.js-only (Tyrian), with every file in a
  subpackage. App code imports `marcel.shell` (`MarcelTyrianApp`),
  `marcel.page` (page wiring and handles), `marcel.interop` and `marcel.i18n`
  beside the shared subpackages; the Scala.js `marcel.runtime` and
  `marcel.http` are shell internals no app imports. No framework package may
  be named `app`, the root package of every app.
  `marcel.platform`, under both `js/` and `jvm/`, holds the platform halves of
  `shared/` types. `js/` also carries the two escape hatches out of page code
  — `ImperativeWidget`/`Widget` for anything owning a browser resource or JS
  library instance, `RequestPort`/`SubscriptionPort` for imperative work with
  no DOM of its own. An app writes them under `js/widgets/` and `js/ports/`;
  everywhere else under `js/` sees only Scala values, which `marcel app
  verify` enforces (`marcel-cli/AGENTS.md`).
- **`framework/views/`**: what replaces the browser on the server. The
  `frameworkViews` module compiles it for the JVM with all of `framework/js/`
  except `js/platform/` and `js/i18n/AmbientMessages.scala`, whose given
  `BrowserImports` declares again, so the server can write a public page's HTML
  with the app's own views (`docs/adr/0004-server-written-pages.md`). View code
  in the rest of `js/` therefore compiles for both: ask `PageHost` before
  touching the document, and keep state that one render changes in a `PageLocal`.
- `framework/APP-CODER-AGENTS.md` — reference + skill router for the Coder.
  `marcel new` writes it into the app's `AGENTS.md`, which an agent loads by
  itself. Keep there only what every change needs; a subject goes in its skill.
  `scripts/check-guidance.py` refuses a document an agent would read cut.
  `framework/.skeleton/` — template copied to every new app, with
  `.agents/skills/` (auto-discovered skills).
- **Guidance code compiles.** Every ```` ```scala ```` block in
  `APP-CODER-AGENTS.md`, and in the skill documents listed in
  `framework/scripts/.skill-snippets/guide-skill-documents.txt`, takes
  `<!-- compile-check -->` and compiles against
  `framework/scripts/.skill-snippets/preambleAppCoder.scala`, the parts of
  its running app the guide never shows; an anti-example goes in a `text`
  fence, since the check refuses skip markers in these documents. A new or edited
  ```` ```scala ```` block in any `*.md` under a skill directory (the
  generated `ui-kit/references/` aside) takes `<!-- compile-check -->`,
  `<!-- compile-check-js -->` or `<!-- compile-check-skip: reason -->` and
  compiles against the skills' fixture in the same directory; older unmarked
  skill blocks are tracked in `unmarked-blocks.txt`, which only shrinks.
  `framework/scripts/check-skill-snippets.sh` compiles both and
  `framework/scripts/check-unmarked-skill-blocks.sh origin/main` checks the
  ratchet.
- **Generated guidance.** CI runs these on every `framework/` change; rerun
  one without `--check` after changing its source.
  `scripts/compile-guidance.py` writes the compiled-guidance block of
  `APP-CODER-AGENTS.md` from `guidance/capabilities.json`;
  `scripts/gen-api-cheatsheet.py` writes `API-CHEATSHEET.md` and
  `api-cheatsheet/` from public signatures; `scripts/gen-ui-kit.py` writes the
  `ui-kit` skill from `js/ui` Scaladoc. `scripts/check-guidance.py` lints the
  agent-facing guidance for deprecated vocabulary and for instructions to edit
  framework-managed or generated app paths.
- **Upgrade guides.** A change gets an `UPGRADING-*.md` only when an existing
  app needs at least one migration step that compiler diagnostics cannot
  identify, such as a persisted data or configuration change, or changed
  behavior in code that still compiles. Compiler-reported member renames or
  removals, argument or model type changes, and ordinary signature errors
  alone do not need a guide; put current contracts and examples in the owning
  API docs. Put each qualifying guide beside the owning skill, and have the
  skill name the failures that call for it in a paragraph opening "After a
  framework upgrade, if". One guide covers one release's migration: a later
  release's hand migration gets a new guide, never new steps in an old one.
  State in the guide the `version.txt` release that ships its migration, so a
  tool that upgrades apps can tell which ones need it.

## Framework-owned effects

The framework registers its own tracked effects through
`RuntimeOptions.frameworkEffects`, beside the app's `effectHandlers`, and one
registry resolves both. Their types start with `Marcel` and an uppercase letter,
a prefix boot refuses for app effect types. Only a framework system command may
request one, directly in its own batch; any other writer, and any delayed or
cron schedule, is rejected with `EFFECT_TYPE_RESERVED`. Dispatch hands them
`FrameworkEffectPorts`, guarded like app ports, and never the app's `Ports`.
Keep those ports out of command ports: command port calls are traced with
their arguments.

The framework sends its own email through one Resend integration, shared with the
app's `EmailSender`. Framework email handlers extend `FrameworkEmailEffectHandler`,
return the message to send (or a `FrameworkEmailError`), and never touch the
port: the base sends it through the framework email port, keeps delivery
provider-idempotent, and settles an unknown outcome as `Failed` with an
`OutcomeUnknown` attempt and no terminal hook. The base also keeps the
retry budget far shorter than the hour-long `RetryPolicy.default`, because a
reset link it carries expires after one hour.

## State and durability

Application state has one canonical logical source: the append-only event history.

- **Production:** S3 is canonical. It stores a fenced HEAD and write-once event segments per app.
  A lease epoch enforces one active writer. SQLite is a disposable local materialization that boot
  brings to the end of the S3 log. HEAD holds the most recent events itself, deflated, so a small
  commit is one CAS of HEAD. A commit of any size that would take HEAD past `HeadCapacity` first
  PUTs one segment with those events and its own, then CASes a HEAD that covers it. The CAS is the
  only commit point: readers and compaction ignore whatever a segment holds past HEAD's
  `segmentsEnd`, and nothing else may rewrite or delete HEAD, whose recent events S3 has nowhere
  else. Boot refuses segments without a HEAD, and a Tigris bucket whose location lets another region
  read an old HEAD (`BucketLocation`). See `docs/adr/0010-recent-events-in-head.md`. A writer
  repeats the same ship for up to five minutes while S3 does not answer, then stops; it stops at
  once when HEAD belongs to another writer or S3 refuses the request.
  While the app runs, the writer merges small segments into larger ones (`CompactionSchedule`): a
  reader beside it must accept that a listed segment is gone, or ends after the HEAD it read.
  New segments are gzipped; older logs hold plain ones, and a log can mix both. HEAD may cover a
  segment that a released reader would miss only in a form that reader refuses. So a commit stores
  such a segment before the HEAD that covers it, and a merge, which replaces covered segments,
  stores one only once HEAD has that form. See `docs/adr/0011-compressed-segments.md`.
- **Database copy:** the writer keeps a copy of its SQLite file in S3, a cache of the log up to one
  event, its anchor. Boot trusts a database file, the local one or the copy, only up to its anchor
  and only when the canonical log has that event at that seq; it reads the rest from the log, and
  the whole log when neither file is usable. Boot does not encode the events of such a file again,
  so `EventStoreFormat.Version` covers their encoding too. Copy only after promotion: before it, the
  file holds boot events that S3 lacks. See `docs/adr/0006-database-copy.md`.
- **Events in SQLite:** `EventBlockRepo` keeps up to 32 consecutive events that were added together
  in one row, as deflated CBOR, with tables that find it by id, record, command, job or transaction.
  To look events up by another field, add an `EventKey` and a new format version. `event_names` never
  loses a name, so a name that a client can choose, like that of a command argument, must not get a
  number there; it may use one that exists. A new format converts the last one and compares every event
  before it drops the old rows, since the file is the only copy of an app without S3. An event has
  at most 1,000 levels of nesting: the runtime refuses a deeper one before it writes, since circe
  prints JSON recursively and a thread has 1 MB of stack.
  `marcel app events` prints the events as JSON. See `docs/adr/0012-binary-events-in-sqlite.md`.
- **Standby:** while another process holds the lease, a machine brings its database file, or a new
  one, to the end of the canonical log and follows it (`StandbyDatabase`). It writes nothing to S3
  and takes the lease only once it is free. One process of a machine at a time prepares and opens
  the file: it holds `DatabaseLock` from before its first look at the lease until its store is open.
  From then on `DatabaseFile.isOpen` tells the others, which prepare only once the file is closed.
  Do not hold the lock longer, since a quiesced process stays alive beside its replacement.
  `standby: ready` in the log means that the machine is fit to take the app over.
- **Handoff:** on Fly, a machine that waits for the lease asks its holder for the app once it is
  prepared (`LeaseRequest`) and, if that spent its CPU credit, has saved some (`CpuCredit`). While
  it saves, it must stay almost idle. The holder lets running jobs finish, quiesces, goes on with
  reads, holds writes, and has the Fly proxy send writes to the machine with the lease once that one
  is promoted, and reads once the proxy reaches it (`WriterHandoff`). It watches both from then on:
  when the lease is free it writes again, or ends the process if the log moved past it. A machine
  renders `/` before it is promoted, and gives the lease up if that fails while the previous machine
  is up (`HomePageCheck`), so nothing may write to the log before. The machine that had the app just
  before must not ask for it back: `LeaseBody.previousMachine` names it. A machine that restarts
  while it had the app leaves the lease to that one first, if it is up. Two releases speak this
  protocol, so `SupervisorControlContract.handoff`, `handoffStatus` and the JSON of `LeaseBody` must
  stay readable by both.
- **Commits in flight:** commits that arrive during a ship leave together in the next one, so the
  number of writes per second does not stop at one per ship. A command reads the writer's newest
  state, which may hold commits that S3 can still refuse. Its own commit ships after them, and a
  refusal that leaves no event waits for them (`refuseOnceConfirmed`), as does the incident of a
  refusal or a throw. So nobody is told "ok" or "no" from a commit that is lost: when one ship fails,
  every commit behind it fails, and the writer stops.
- **Promotion:** a served app writes nothing canonical until its supervisor promotes it;
  in-process runtimes, and apps served with `MARCEL_PROMOTION=at-boot`, promote themselves.
- **Development without the S3 bucket:** local SQLite is canonical. The event log is append-only
  on the live path, uses WAL and `synchronous=FULL`, and commits a multi-event batch atomically.
- **Projection:** state is a pure fold of the event history. Boot folds the log in pages, straight
  into the entity tables, and holds neither the log nor the state whole in memory.
- **Reads:** a login, a query or a route reads `Runtime.currentDb`, which gets a durable commit only
  after S3 holds it. It also has `@ephemeral` rows, which never reach S3, and the events boot wrote,
  which S3 holds only after promotion. A job runs on `Runtime.settledDb`, which lets no new commit
  in until those on their way to S3 are published, so it neither acts on one that a restart may drop
  nor misses it. An outcome hook does too, except in its last round, under the writer lock, where it
  reads the writer's state as a command does. Outside the writer, only the stored-file sweep reads
  those pending commits: it keeps a file that either state names.
- **Entity tables:** the SQLite file also holds one table per durable entity (`EntityTables`), a
  disposable copy of the state the runtime publishes. The columns alone hold each record, in the
  exact `ColumnForm` of each field. A record that does not decode is kept whole in `undecoded_rows`,
  which a running app has empty (`docs/adr/0007-columns-hold-the-record.md`). That state includes the
  events boot itself wrote, which S3 holds only after promotion; every later commit reaches its
  tables after S3 holds it. Boot goes on from the tables' position in the log. When their
  `TablesStamp` shows that other code computed them, boot adopts them: it goes through the rows of
  the entities whose code changed and applies the new schema evolutions to each stored row
  (`TablesUpdate`). It rebuilds them
  from the start of the log where a row alone cannot give what a replay gives, when the log has an
  event of a later version than the stored rows went through, when it cannot fingerprint its own
  class path, when the log lacks their position, or when they fail; the boot log says why. A log
  that cannot be projected stops boot and leaves them. Logged rows of an entity without a table (one
  removed from the schema, or an `@ephemeral` one that a migration wrote) are kept beside the
  tables, so that a boot from the tables equals a full replay.
  An adopted row (`TablesUpdate.Change.adopted`) must equal the replayed one, though it shows only
  what has a column. What only the log can tell is an `Obstacle`. So extend `RowEvolution` only with
  steps that give one result for a row and for each of its events, and that fail on neither: a
  `renameField` can fail on an event whose row is gone.
  A failed write stops the writer. A runtime without S3 and with a short log compares its tables
  with the log on close, and clears them and fails when they differ.
- **What the framework stores:** `marcel-rows/samples.json` has digests of what it stores for
  `framework/test/resources/row-samples.ndjson`, and an app rebuilds its tables when one of them
  changes. A new entity in `SampleSchema` rebuilds nothing, so add one at any time to cover more.
  When a change to the framework alters a stored value or a table, a sample from before the change
  must show it: if none does, add it and run `./generate-row-samples.sh` before the change. Run it
  again after. If you edit a sample that no release has yet, first remove its entry from
  `samples.json`, or every app rebuilds (`docs/adr/0008-framework-rows.md`).
- **Rows out of memory:** a durable entity's rows in a runtime's `RawDb`, the framework's entities
  included, are a `TableRows`, which reads its table and holds in memory only what differs from it.
  `@ephemeral` rows, rows of entities removed from the schema and the job worker's queue of
  unfinished jobs stay in memory. A version reads the same for as long as
  something holds it, but only while its runtime is open. Visiting every row reads the whole table:
  look rows up by ref, or through `EntityRows`, which alone decides between an index and a scan.
  Each read decodes a row anew, so `eq` tells nothing about two rows: `EntityRows.differing` finds
  what changed between two versions. A runtime's `RawDb` has an entry for each durable entity, even
  one without rows.
- **Finding framework rows:** a `RowLookup` names the keys that each row of a framework entity is
  found by, such as `TrackedJobKey.Pending`, and a `KeyTable` holds them. Jobs, effects and users
  only grow in number, so what runs at each commit, request or boot finds them by key or ref. Reading
  them all is for screens that list them all. Pending jobs can be many too, as a temporal rule keeps
  one for each live row: a search for the pending ones of a type, group or row has a key of its own
  (`PendingAnd`). A row that does not decode is found by every key. An entity has one lookup, listed
  in `EntityTables`; a search of its table by any other one throws.
- **Newest rows:** the table of an `@unbounded` entity has an index by creation time, so `latest(n)`
  reads rows from the newest on until it has `n` that the person may read. The fewer rows a person
  may read, the more it goes through.
- **Read rules over many rows:** one pass holds what a `viaRef` rule said of each target in its
  `TargetVerdicts`, so rows that share a target read it once. Drop them after the pass: a session
  that kept them would hold memory for each person. A public page checks a row when the page first
  finds it, and only a page that reads all rows of an entity holds the readable ones in memory.
- **Groups of an invariant:** a `count`, `sum` or `noOverlap` invariant has a `RowGrouping`, and the
  entity's table keeps the group of each row and what the row gives it until the row changes. So a
  grouping function depends on the row alone: no clock, no other row. A write reads the groups it
  touches, never the whole entity. A grouping function that throws does not stop the save, and the
  next check that needs its result calls it again. A group key that throws fails every check of the
  invariant; `.where`, `of` and `.range` fail only the checks of the row's own group.

- **Stored uploads:** an upload under `marcel-uploads/` is referenced only while an entity's
  `FieldDef.File` field in current state holds its key; nothing else protects it. Once a day by the
  wall clock, `StoredFileSweep` deletes each upload older than an hour that no such field holds and
  no handler of this process has in flight. The batch that declares an upload must store it in a
  file field, so a new way to keep an upload key elsewhere (a job payload, a JSON field) gets the
  file deleted. The sweep runs only in the writer of an app with a file field, after a boot that
  replayed up to the S3 HEAD, on per-app storage.

One qualification is important: S3 recovery reads the segments HEAD covers in seq order, then the
events in HEAD. Merges can leave segments that overlap, so it picks the next one among all that hold
the next seq: the newest epoch, then the earliest start, then the longest reach. It skips the events
of that segment it already read, and stops at the first seq no segment holds, or fails there when
HEAD has events of its own. A listing of several pages is not a snapshot, so recovery trusts a
choice only when a second listing gives the same one. It does not yet have an immutable
manifest/digest chain that proves the canonical history is complete. Silent gap truncation must be
replaced with loud corruption failure before the strongest durability claim is justified.

## Versioning (`version.txt`) + publishing + app upgrades

`framework/version.txt` is the **framework's semver**. An app is pinned to the version it was
built with, so a framework release never touches an app that is already running; the version moves
only when the app is rebuilt.

- **When to bump:** only for a release, when the maintainers decide to make one;
  other PRs leave `version.txt` alone. The bump covers every change since the last
  release. Before 1.0, **minor** = an existing app must change (code, configuration
  or data) or behaves differently, **patch** = everything else. Neither promises
  compatibility while Marcel is pre-alpha.
- **The numbering restarted at 0.0.1.** Releases 46 to 118 came before it, so a comment,
  fixture, upgrade guide or `contracts/floor/` that names such a number means an older
  release. A platform that orders versions (the floor, contract captures, the upgrade
  guides an app needs) must account for the restart: those releases compare higher.
- **To release:** as the last change of the release's own PR, set `version.txt`, then
  the version and the download link in the root `README.md` to match it. After the merge, run
  the `release` workflow on `main` and publish its draft at once: until then the
  README's download gives 404.
- **Why:** a published version is immutable. `framework-version.sh publish` skips a version its
  destination already has, even when the sources differ. Whoever publishes must record
  `framework-version.sh fingerprint` per version and refuse a version whose fingerprint changed.
- **The jar carries its version.** Every framework artifact (Maven, the prebuilt
  `marcel-framework-{jvm,js}.jar`, local builds) contains the resource
  `marcel/framework-version.txt`: `X.Y.Z` for release builds (`--release`), `X.Y.Z+dev.<hash>` for
  local ones (`--dev`). `framework/scripts/framework-version.sh` owns it; its usage lists the
  subcommands. Build scripts call its `package` and `publish` instead of sbt's `packageBin` and
  `publish`, which would leave the resource out, and its `print` for the version a tree derives.
  The dev hash covers the content of `inputs`, ordered by path, so equal sources hash equally on
  any machine. `inputs` lists the framework sources and the build definition. App assemblies
  include the resource, and `marcel app verify` rejects an app that ships its own.
  `marcel.server.FrameworkVersion` (`Release | Dev`) parses it.
- **The app project template.** `app-project/` holds the `project.scala`, `jvm/project.scala` and
  `js/project.scala` of an app workspace; each platform template has one `@FRAMEWORK_VERSION@`
  placeholder in `using dep "dev.marcel::marcel-framework::..."`. The published POM supplies the
  dependencies, so the framework version alone fixes the build environment, and the template is
  one of `inputs`. The files end in `.template` so that no build reads them as sources.
  `framework-version.sh render --release|--dev <absolute workspace>` renders it for the version it
  derives from the tree, and `render-pinned <version> <workspace>` for a given release or dev
  version. `scripts/check-app-project-resolution.sh --release|--dev` compiles a rendered probe app
  on both platforms. The scripts that render it are `infra/build-app.sh`,
  `infra/app-sdk/new-app.sh`, `test-skeleton.sh`, `marcel-cli/smoke-assembly.sh` and
  `scripts/check-skill-snippets.sh`. `framework-version.sh publish --dev --local` publishes the
  JVM, Scala.js and views artifacts to ivy-local (`MARCEL_IVY2_HOME` moves its root), and
  `publish --release|--dev <dir>` to a Maven directory; both skip a publication that already has
  all three and end with the published version on the last line.
- **Vendored dependencies.** `vendor/` holds the dependencies no public repository serves: the
  snabbdom fork Tyrian renders through and a patched cats-effect (`vendor/README.md`).
  `project/FrameworkBuild.scala` resolves them from `vendor/maven`, and every `publish` first
  copies them into its destination, so each consumer of a publication resolves them with no
  repository of its own. Published POMs carry the exclusions that file declares; `app-project/js`
  repeats the one of Tyrian's own snabbdom, and `check-app-project-resolution.sh` fails unless an
  app links the patched cats-effect on the JVM and the fork alone on Scala.js.
- **Build scripts resolve the framework from one place.** `infra/build-app.sh`,
  `test-skeleton.sh` and `check-skill-snippets.sh` source `scripts/use-framework-repository.sh`:
  a `--dev` build uses ivy-local; otherwise (a `--release` build, or `MARCEL_FRAMEWORK_REPOSITORY`
  set) the framework is published into that file repository, or into the caller's scratch
  directory when none is set, and `COURSIER_REPOSITORIES` becomes
  `ivy2Local|central|file://<repository>`. `MARCEL_FRAMEWORK_VERSION_KIND` picks `--release` or
  `--dev` (the default). The packed SDK sets `MARCEL_FRAMEWORK_REPOSITORY_IS_PACKED=true`, which
  uses its repository as it is.

## Touching User / auth

User is a **system entity** — same category as `MigrationRecord`. Apps
don't declare it in `Schema` and don't write to it directly via
handlers; only framework system commands and trusted migrations write to it.
Custom data belongs in an app-declared
`UserProfile`. The password hash and linked social identities are NOT on
`User`: they live in `UserCredential` (`framework/jvm/auth/UserCredential.scala`),
a JVM-only system entity keyed by `userId`, read through `UserCredentials`.
Keep it that way — a `User` is serialized into every app's `AuthContext`, so
anything put on it reaches the browser.
An app entity that reuses a system entity's name with a different definition
fails boot; the framework's own `User` listed in a `Schema` is tolerated.

Password reset is framework-owned. Its link carries the token in the URL
fragment, never the query. Its token is the email-proof mechanism (see App
access) with the current email and password state as marker and a one-hour
lifetime, so changing the email or the password spends it. The writer
re-checks the marker before rotating the password. The request command mints
the token, and the persisted `MarcelPasswordResetEmailRequested.resetLink`
carries it in the fragment URL, so the event log holds a live reset link until
it expires or the marker changes. Reset is available when email login and
platform email are on and the auth secret is non-empty; without platform
email a link still works, but only the administrator link below hands one
out. It is built from the app public URL, which every serving process has.
An eligible passwordless account can set its first password through this
flow. A passwordless builder bootstrap requests
`MarcelFirstPasswordEmailRequested` in the same batch as the account, Active
membership, and bootstrap marker; that effect persists no link and derives
the token when it sends. `POST /__marcel/auth/administrator-link` takes the
bootstrap token, makes the same bootstrap, and answers that first-password
link instead of logging it, until an administrator can enter. Where platform
email is on, the bootstrap still emails a link too. Unknown addresses and
accounts whose membership standing forbids reset create no event.

The app process requires `MARCEL_APP_PUBLIC_URL` and stops at boot when it is
missing or not an absolute http(s) URL. Platform email is
`MARCEL_PLATFORM_RESEND_API_KEY` and `MARCEL_PLATFORM_EMAIL_FROM` together or
neither: one alone, or a sender that is not a mailbox, also stops boot.

Authentication is parsed at the HTTP boundary. Authorization rules produce the typed proof a
handler receives; handlers never inspect raw JWTs or optional actors. Browser WebSockets use the
httpOnly auth cookie plus the origin guard, while non-browser clients use bearer auth; credentials
never travel in query parameters. Each app has its own JWT secret, which its host provides. Read
`docs/authorization.html` before changing this flow.

## App access

`marcel.appaccess` owns app admission: pure rules in `shared/appaccess/`,
JVM-only commands and storage in `jvm/appaccess/`, routes and email proof in
`jvm/auth/`. `docs/adr/0001-app-access-model.md` owns the product rules
(lifecycle, entry modes, authority, email proof, builder, trusted migrations,
existing apps); read it before changing this area. The code keeps these
invariants:

- **Admission is the membership; roles are `User.scopes`.** Roles count only
  while the membership is Active, and only an invitation holds roles of its
  own until acceptance. `User.isActive` gates login and is never admission.
  A registered person's admission and history follow the app-local User ID;
  only an invitation for someone without an account keeps an email identity
  until account creation links it.
- **One rule decides who may act:** `AccessStanding.canAct`, an Active
  membership with no exception for a missing row. `AuthMiddleware` resolves a
  request to a `Session` when a route first asks for it, from the state at the
  start of the request. Routes read the actor only through
  `AuthMiddleware.session`, and `requireVerifiedSubject` is the one reader of
  a verified subject who is not admitted. Command hydration, async work (when
  it is appended and when it is claimed), the read policy and open WebSockets
  resolve admission through `AdmittedUsers`. A reconnecting client whose auth
  facts may have changed gets a fresh snapshot. Lifecycle commands
  (`ActorRequirement.SignedInUser`) run unadmitted only for in-process
  callers; `/__marcel/commands` never exposes them.
- **Refusals come before events.** People routes, invitation acceptance and
  access requests decide against current state before they invoke their
  command, so a refused request appends nothing.
  Authority is checked before a refusal can reveal a person's standing, and
  self-service callers get applicant wording (`AccessRefusal.toApplicantError`).
- **People transitions write through `AppPeople.drafts`:** membership rows,
  app roles and the invitation email intent persist in one batch, instants
  come from the command's server clock, a role change touches only roles
  inside the actor's assignable budget, and no people operation changes a
  framework-reserved scope such as `marcel:admin`.
- **Email-proof tokens stay out of the log,** except the password-reset link
  above. Each flow derives its token from `authSecret` under its own key type;
  invitation delivery re-derives it at send time, and `SensitiveValue` redacts
  tokens from command arguments.
- **The framework chooses the async principal** (`FrameworkAsyncWork`); a
  handler never picks its own.
- **Boot reconciles pending applications on entry-mode changes.** The
  reconciliation persists as events. A User row alone confers no membership.
- **The builder bootstrap happens once per app:** a later attempt gets
  `ALREADY_BOOTSTRAPPED`, so it never undoes a people decision.
- `GET /__marcel/admin/access` answers only the supervisor's token; everyone else, `marcel:admin`
  holders included, gets 403 `SUPERVISOR_ONLY`.
- `AppAccessLifecycleSpec` proves the lifecycle through the real auth routes,
  across restarts; a new transition extends it.

## Language: English source, translated at runtime

Generated apps are authored **entirely in English** and shown in another
language through runtime catalogs. App copy definitions live in the single
`app.Copy` manifest; framework copy lives in `FrameworkCopy`. Framework code
builds every `Message` from a definition too; only the codec reads a legacy
bare-string message from the event log. Catalogs are data,
not compile inputs, so translation values can change without rebuilding the
app. Locale configuration is parsed once at boot and an undeclared locale is a
boot error. Read `docs/i18n.html` before changing this boundary.

## Cross-site defense, abuse protection, and what an error body may say

Three invariants of the HTTP boundary, all in `framework/jvm`:

- **Origin defense precedes every route.** Cookie-authenticated mutations and
  WebSocket upgrades require an allowed origin reconstructed from trusted
  forwarded host/protocol headers. Keep `OriginPolicy.decide` pure and directly
  tested.
- **Unexpected failures are opaque on the wire.** A refusal the App user
  cannot resolve is an `OperationError.Defect`, which the wire renders as the
  fixed `FrameworkCopy.serverError` sentence; route every throwable-backed
  response through `ClientFacingErrors`. Diagnostics belong only in the event
  log, server logs, the incident ring and the simulator.
- **Failure budgets run before invocation.** Refused guesses must not reach the
  runtime or create durable rejection events. Client identity is derived from
  the trusted right side of the forwarded chain; per-account and app-wide
  limits must not become attacker-controlled lockouts.
