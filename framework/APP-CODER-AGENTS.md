# Marcel framework — agent reference

> **Audience**: this document is for the agent (LLM) that uses the
> Marcel framework to **build apps**. When the user says "I want an app
> for X", this is the reference for generating entities, handlers, and
> frontend.
>
> Don't confuse with the Marcel framework repository's `AGENTS.md` files
> (root and `framework/AGENTS.md`), which are for an agent working on the
> framework itself.
>
> Workflows for specific tasks (bootstrap, create-entity, add-field,
> http-request, …) are auto-discovered skills in
> `<workspace>/.agents/skills/<name>/SKILL.md` — read the relevant body
> when its trigger matches.
>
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
- **Timezones: store `Instant`, but never do display/input date math in
  UTC.** "Today", a `<input type=datetime-local>` value, and any date
  label live in a real zone — UTC gives users the wrong calendar day
  (off-by-one after 21:00 BRT). Use `marcel.core.AppTime` (cross-compiled):
  `AppTime.today()`, `AppTime.toLocal` / `AppTime.formatLocal`. NEVER
  write `ZoneOffset.UTC`, `Clock.systemUTC()`, or a bare `LocalDate.now()`
  in view/handler code. A live query's `run` reads no clock: the page passes
  the date as an argument (`live-query` skill).
  Crons follow the same `AppTime.zone` automatically. For `<input
  type=date>` fields use `marcel.ui.DateInput`, so the model holds
  `DateInput.State` and preserves incomplete native editing. For `<input
  type=month>` use `marcel.ui.MonthInput`; for `<input type=week>` use
  `marcel.ui.WeekInput`. Keep each control's `State` in the model and parse its
  draft only at validation or submission. Apply native
  observations and explicit resets to the current owner; cached initialization
  cannot express reset intent. Follow `frontend-tyrian` for standalone and form usage.
- **Always `derives MarcelCodec, MarcelEntity`** on the entity, never
  `Codec.AsObject` — the macro fails compile if you forget. Same rule for
  command-arg case classes and `New<E>` shapes (`derives MarcelCodec` —
  single derive, drop-in for `Codec.AsObject`).
- **Which time type: five types for a point, an interval for a span;
  when in doubt, `Instant`.** The arithmetic has to stay in the right
  domain too.
  - **`Instant`** — a point on the timeline. **ALL duration and interval
    arithmetic lives here** (never wraps at midnight). No `plusMinutes` —
    use `startAt.plus(Duration.ofMinutes(n))`. Derive an end in one place
    (`def period`) and reuse it; never recompute it a second way.
  - **`LocalDate`** — a calendar day with no time-of-day (a birthday,
    grouping rows by day via `AppTime.toLocal(i).toLocalDate`).
  - **`YearMonth`** — a calendar month with no day (a billing month, a
    reporting period).
  - **`marcel.values.YearWeek`** — an ISO week and its week-based year, with no day
    (a weekly reporting period).
  - **`LocalTime`** — a RECURRING wall-clock time of day (a daily
    reminder at 09:00), and nothing else. Entity and command fields take
    it directly (`remindAt: LocalTime`); recurring hours with an end are
    one `TimeOfDayInterval`. **NEVER add a duration to a `LocalTime` or
    build a concrete start/end out of one** — `LocalTime.plusMinutes` wraps past
    midnight (23:30 + 60 min → 00:30) and silently corrupts every
    business-hours / overlap check downstream.
- **A span of time is ONE interval value, never a start field and an end
  field.** `DateTimeInterval`, `DateInterval` and `MonthInterval` check
  their order when they are built, and `TimeOfDayInterval` refuses only
  equal hours, so a span its type refuses is a field error at the boundary:
  - `DateTimeInterval` — two instants, a span that can cross days (a
    rental from Friday 18:00 to Sunday 10:00).
  - `DateInterval` — whole days. The field's type says which end the
    person names. A holiday of whole days is `holiday:
    DateInterval.Inclusive`, built with `DateInterval.Inclusive.of(first,
    last)`: it includes the last day; show `interval.last`. A multi-day
    stay (a hotel, a pousada) is `stay: DateInterval.Exclusive`, built with
    `DateInterval.Exclusive.of(checkIn, checkOut)`: the check-out day stays
    free for the next check-in; show `interval.end` as the check-out.
  - `MonthInterval` — whole months, a season: `season:
    MonthInterval.Inclusive` from `MonthInterval.Inclusive.of(first,
    last)` includes the last month; show `interval.last`.
  - `TimeOfDayInterval` — recurring hours. An end earlier than the start
    ends the next day (22:00–02:00, or 18:00–00:00 until midnight); equal
    start and end are refused.

  `FormUi.dateInterval` and `FormUi.monthInterval` read that end from the
  field's type: an `Inclusive` field asks for the last day or month, an
  `Exclusive` one for the day or month it ends. A field typed as the bare
  `DateInterval` or `MonthInterval` does not compile.

  All four are half-open `[start, end)` and share three operations, each
  taking its own type: `contains(point)`, `overlaps(other)` (touching
  spans do not overlap) and `encloses(other)` (an interval encloses
  itself; `TimeOfDayInterval` counts overnight hours). Use them instead
  of comparing endpoints. Entity fields, operation args and query results
  hold them directly. A constructor from two ends returns an `Either`:
  `DateTimeInterval.exclusive` and each `Exclusive.of` refuse an end not
  after the start with `INTERVAL_END_NOT_AFTER_START`,
  `TimeOfDayInterval.exclusive` refuses only equal hours with
  `TIME_OF_DAY_INTERVAL_EMPTY`, and each `Inclusive.of` refuses a last day
  or month before the first with `DATE_INTERVAL_LAST_BEFORE_FIRST` or
  `MONTH_INTERVAL_LAST_BEFORE_FIRST`. `DateTimeInterval.starting`,
  `TimeOfDayInterval.on` and `DateInterval.toInterval` cannot fail and
  return the interval itself. A malformed value fails with
  `INVALID_INTERVAL`.
  - **An interval is atomic.** Both ends exist or the value does not:
    never an `Option` end. A span still in progress is a start plus a
    lifecycle mark set later (`checkedOutAt`, `cancelledAt`), each its
    own field.
  - **A same-day booking whose hours the person picks** (a meeting room
    for an afternoon) stores `date: LocalDate` plus
    `hours: TimeOfDayInterval`; `hours.on(date)` is its `DateTimeInterval`
    in `AppTime.zone`, and `noOverlap` checks it with
    `.range(b => b.hours.on(b.date))`. Hours may run into the next day, so
    a booking that must end the same day refuses them with a field rule
    that still accepts an end at midnight:
    `.field(_.hours).satisfies(code)(hours =>
    !hours.crossesMidnight || hours.end == LocalTime.MIDNIGHT)`.
    A temporal rule or `min-time-before` anchors only on a `datetime`
    field or a `datetime-interval` endpoint, so a booking that needs a
    reminder or a cancellation window stores `period: DateTimeInterval`
    instead.
  - **Store an interval only when the person enters the end.** A
    fixed-length service (a haircut) has `duration: PositiveDuration`
    (`PositiveDuration.ofMinutes(45)`); the booking stores `startAt` plus
    `serviceDuration: PositiveDuration` captured from it and derives
    `def period = DateTimeInterval.starting(startAt, serviceDuration)`,
    which cannot fail. A contract `duration` with a positive minimum is a
    `PositiveDuration`; any other is a `NonNegativeDuration`.
  - **A duration has no unit.** Both types hold whole milliseconds. The
    contract's `unit` only counts its bounds; the page picks the unit a
    person types in (`FormUi.duration(form, _.length, DurationUnit.Hours,
    ...)`, which takes `1,5`) and `fmt.duration(length.value)` shows it
    (`1 h 30 min`). Never store a duration as a `Long` count of minutes.
  - **An existing start/end pair stays** until the user agrees to fold it.
    Folding can lose a past edit that moved only one end, so ask before
    writing it. Once the fold is approved, follow the `data-migration`
    skill, which repairs rows whose end is not after their start. While
    approval is outstanding, keep the pair and state the open decision in
    your final reply.
  - **Checking a booking against recurring hours** lifts the hours UP to
    instants and compares instants; NEVER pull the booking DOWN into
    `LocalTime`. A booking after midnight falls in the overnight hours
    that began the day before, so check both occurrences:

    <!-- compile-check -->
    ```scala
    def fitsOpeningHours(hours: TimeOfDayInterval, period: DateTimeInterval): Boolean =
      val day = AppTime.toLocal(period.start).toLocalDate
      hours.on(day).encloses(period) || hours.on(day.minusDays(1)).encloses(period)
    ```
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
  framework lints both directions (see "Refs are bidirectional" below)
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
- **Storage is JSON; framework and generated code are typed.**
  Conversion happens at the boundaries.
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

| User request                                                              | Skill              |
|---------------------------------------------------------------------------|--------------------|
| "I want an app for X", first message with empty app                       | `bootstrap-app`    |
| "Create a type X", "Add the concept of Y"                                 | `create-entity`    |
| "Add field X in Y", "Y also needs to store Z"                             | `add-field`        |
| Reading data inside a handler (`db.<entity>.all`, `find`, `where`, …)     | `query-db`         |
| Non-trivial query/transformation, including any value computed from data the page holds, or deciding which file owns it | `db-aggregates` |
| Value computed from app data the reader does not fully hold (a `live-query` use case) | `live-query` |
| Read through an external service, a secret or a port (an `external-query` use case) | `server-query` |
| Any handler that touches the outside world (SDK, HTTP, file, clock, random) — start here | `external-effect`  |
| "Fetch X from URL", "POST/PUT/PATCH/DELETE to API X"                      | `http-request`     |
| Calling an LLM (chatbot, AI, text generation, embeddings), or showing its Markdown/LaTeX reply | `llms` |
| "Send email", signup confirmation, receipt, notification email            | `email-sender`     |
| Login, sign-up, login codes / OTP sign-in, forgot/reset password, roles   | `users-and-auth`   |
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

## Frontend auth gates are framework-owned

Declare `enum Page[+M]`. Every stateful case has a field named `model`
whose type exactly matches its parent, such as
`case Room(roomId: RefTo[Room], model: RoomPage.Model) extends
Page[RoomPage.Model], PublicPage`. Updates return only that current
model; the framework puts it back into the same case while preserving
route and identity fields. A stateless case extends `Page[Nothing]` and
does not receive page messages. Use `Page[Any]` for the shell-level
`initialPage`, routes, page tiers, handle scan, init, and subscriptions.
Changing page identity is always explicit through
`PageEffect.Navigate(AppRoutes.table.urlFor[Page.ItemDetail](ref))`; returning a `Page` from an
update or confirmation does not compile.

Page addresses live in `shared/AppPaths.scala`. Pages meant for people outside the app also get a
title, description and image in `shared/AppPublicPages.scala`, which feeds search engines, link
previews and the browser tab (`frontend-tyrian`, "Public pages"). A page that is the same for
everyone, such as a landing page, is a `StaticPage` there, with its view in
`js/AppStaticViews.scala` and no route (`frontend-tyrian`, "Static pages").

Links and navigation come from `AppRoutes.table.urlFor[Page.X](...)` (`js/AppRoutes.scala`): pages
link with `Link(...)`, menus in `viewApp` mark the page shown with `NavLink(..., currentUrl)`, and
`update` opens a page with `PageEffect.Navigate(...)`. Full rules: `frontend-tyrian`, "Navigation
links".

Page updates return their model with one `PageEffect`; `initPage` returns the effect alone, while
confirmation and presence-rejection hooks optionally return a model-effect pair. Use
`PageEffect.Run(cmd)` for page-local browser work and the other cases for shell work such as
commands, queries, navigation, presence, toasts, logout, and errors. Lift a page module's effect
into `PageMsg` with `effect.map(PageMsg.MyPage.apply)`. Use `PageEffect.batch(first, second)` only
when two independent effects must start from the same update; dependent work should have `Run` emit
a message whose next update returns the shell effect.

Every `Page` case declares its auth tier in the type: `extends
Page[PageModel], PublicPage` renders for everyone; `extends
Page[PageModel], AuthedPage` waits for a current server-validated admitted
user. `PageTiers.derived[Page[Any]]` rejects a case with no tier. Never
decide access from browser storage. The JWT lives in an httpOnly cookie;
`localStorage["marcel-uid"]` is only a non-secret session hint.

The framework synchronizes visible rows, the admitted User and application
AuthContext as one authorized view. Optimistic rows are presentation;
command authorization and navigation guards use confirmed facts. App code
never refreshes authentication per page or invalidates context after a
command. Authed pages receive `user: User` directly in
`viewAuthed`/`updateAuthed`; public pages receive `viewer: Viewer`
(`Viewer.Anonymous | Viewer.LoggedIn(user)`) in
`viewPublic`/`updatePublic`.

Anonymous cache may paint historical public content during validation.
Credential-associated cache never opens protected pages. Page initialization
and subscriptions wait for the current authorized view. Admission loss
closes protected pages and uses the existing `/auth/login` entry flow;
valid credentials remain available to native membership handling. Once the
page is current, an empty list means zero rows. `Slice.Pending` on
`@unbounded` entities uses `.fold(skeleton)(rows => ...)`, with no manual
loading flags (see `partial-entities`). Brand the initial loading screen by
overriding `MarcelTyrianApp.loadingView`.

If a user can log in, they MUST be able to log out: any app with an
`AuthedPage` (or a logged-in viewer) needs a visible logout control.
Emit `PageEffect.Logout` on click — the shell runs the canonical teardown
(drop the JWT, wipe caches, go to login). The framework imposes no
chrome, so YOU place the control (top bar, sidebar, account menu, near
the signed-in user's name). A missing logout is a bug. See
`users-and-auth`.

Which login METHODS the app offers (email/password, Google, GitHub) is
operator config, set where the app runs. It is never app code.
For a new app, AppContract `identity` is `public-only`, `logged-in`, or `mixed`;
a `public-only` app needs no login method. Never hand-roll OAuth, provider
buttons or password reset. The framework owns them. See `users-and-auth`.

## App authorization

Authorization is app-owned and deliberate — never implicit. Everything
lives in `shared/Access.scala`: `AppReadPolicy` (row visibility),
`AppWritePolicy` (row mutability — side by side, so asymmetries like
"can't see it but can delete it" are visible in one screen of code), and
`AppAccess` domain helpers (`sameOrganization`, `memberOfProject`,
`ownerOrAdmin`, …). Helpers return `AccessRule` first; adapt
them with `ReadRule.fromAccess(...)` / `WriteRule.of(...)` and return the
same helper from command `access` (custom contract access, see "Command
access") so the three never drift. Full
patterns, predicate combinators, enforcement semantics, and tests: the
`permissions-read-policy` skill.

`AuthContext` is precomputed access facts for the current viewer (NOT
OAuth scopes), built once from `(actor, db)`. The runtime builds the SAME
`AuthContext` for read visibility and for command authorization, so a
domain rule like "same organization" runs identically on both sides.

The examples in this document share one running app: an organization's
projects and tasks, plus room bookings. Its `AppAccess`:

<!-- compile-check -->
```scala
// shared/repositories/MembershipRepository.scala
/** Root aggregate: Membership, the link between a user and an organization. */
object MembershipRepository:
  def organizationIds(userId: RefTo[User])(using db: Db): Set[String] =
    db.memberships.where(_.userId == userId).map(_.orgId).toSet

// shared/Access.scala
object AppAccess:
  import Copy.given

  enum AppScope extends MarcelScope derives ScopeRegistry:
    case ViewProjects, ManageProjects, ManageMembers, Approver

  case class AuthContext(orgIds: Set[String]) derives MarcelCodec

  def buildAuthContext(actor: Option[User])(using db: Db): AuthContext =
    AuthContext(
      actor.fold(Set.empty[String])(user => MembershipRepository.organizationIds(user.id))
    )

  def sameOrganization[T](orgOf: T => String): AccessRule[Schema, AuthContext, T, User] =
    AccessRule
      .authenticated[Schema, T]
      .and(AccessRule.when[Schema, AuthContext, T]((row, ctx) => ctx.authContext.orgIds(orgOf(row))))

  def memberOfProject[T](projectOf: T => RefTo[Project]): AccessRule[Schema, AuthContext, T, User] =
    AccessRule
      .authenticated[Schema, T]
      .and(AccessRule.when[Schema, AuthContext, T]((target, ctx) =>
        ctx.db.projects.find(projectOf(target)).exists(p => ctx.authContext.orgIds(p.orgId))
      ))
```

The skeleton's `shared/Entities.scala` declares `type AuthContext =
AppAccess.AuthContext` and one spec alias per operation kind and proof. The
handler of an `Authed[X]`, `AuthedQuery[X, R]` or `AuthedLiveQuery[X, R]` spec
receives the `User`; the handler of a `Public[X]`, `PublicQuery[X, R]` or
`PublicLiveQuery[X, R]` spec receives `Unit`.

### Read policy: every entity, exhaustively

<!-- compile-check -->
```scala
object AppReadPolicy extends ReadPolicy[Schema]:
  type AuthContext = AppAccess.AuthContext

  def buildAuthContext(actor: Option[User])(using db: Db): AuthContext =
    AppAccess.buildAuthContext(actor)

  def rules =
    ReadRules.exhaustive[Schema, AuthContext](
      ReadRuleEntry.of(
        ReadPredicate.auth[Schema, AuthContext, Project]((project, auth) =>
          auth.orgIds.contains(project.orgId)
        )
      ),
      ReadRuleEntry.of(
        ReadPredicate.viaRef[Schema, AuthContext, Task, Project](_.projectId)(
          ReadPredicate.where(project => !project.archived)
        )
      ),
      ReadRuleEntry.of(ReadRule.authenticated[Schema, AuthContext, Comment]),
      ReadRuleEntry.of(ReadRule.sameUser[Schema, AuthContext, Membership](_.userId)),
      ReadRuleEntry.of(ReadRule.sameUser[Schema, AuthContext, Approval](_.approverId)),
      ReadRuleEntry.of(ReadRule.fromAccess(AppAccess.sameOrganization[Document](_.orgId))),
      ReadRuleEntry.of(ReadRule.public[Schema, AuthContext, Booking]),
      ReadRuleEntry.of(ReadRule.hidden[Schema, AuthContext, FeedbackEntry]),
      ReadRuleEntry.of(ReadRule.hidden[Schema, AuthContext, ImportCheckpoint])
    )
```

A rule or predicate that takes a lambda carries its type arguments itself,
where the lambda is typed; `ReadRuleEntry.of` is overloaded and cannot pass
them inward.

Choosing the rule — answer this per entity, in the same edit that adds it
to `Schema` (the macros fail the build if you forget):

- Anonymous visitors may read it → `ReadRule.public`, explicitly.
- Any logged-in user, every row → `ReadRule.authenticated`.
- App-internal state, debug data, integration payloads →
  `ReadRule.hidden`, explicitly (handlers can still read it server-side).
- Owner-only rows → `ReadRule.sameUser[Schema, AuthContext, X](_.ownerId)`.
- Depends on viewer facts (role, membership) → precompute in
  `AuthContext`, use `ReadPredicate.auth[Schema, AuthContext, X]((row, auth) => ...)`.
- Depends on a row this row POINTS AT (task → project) →
  `ReadPredicate.viaRef[Schema, AuthContext, X, Parent](_.projectId)(innerPredicate)` — the framework
  derives the live-update invalidation edge; never hand-roll the join in
  a lambda (stale-WS hazard).
- Unsure whether it's public? It isn't. Default closed
  (`authenticated` or stricter).

`marcel app verify` compares each rule in `shared/` with the entity's contract
`visibility`: `ReadRule.public` and `ReadPredicate.always` are `public`,
either module's `authenticated` is `authenticated` and its `sameUser` is
`owner`, `ReadRule.hidden` and `ReadPredicate.never` are `hidden`, and every
other rule (`auth`, `viaRef`, `fromAccess`, `where`) is `custom`.

Don't list system entities (`User`, tracked jobs/effects, migrations) —
they are always hidden from `/__marcel/db`; expose app-owned projections such as
`UserProfile` when the UI needs profile data. Visibility is row-level in
V1: a visible row ships whole to the browser — if one field is private,
split it into its own entity.

**Prove each rule in a scenario, in both directions.** Inside `.expect(...)`,
`world.viewedBy("ana")` / `world.viewedBy(Anonymous)` read the app through its
own read routes with that viewer's session, so this policy is what filters the
answer — one viewer who may see the row, one who may not, plus the omniscient
`world` confirming the row exists. See the `tests` skill.

### Write policy: who may mutate each entity's rows

Command `access` answers "who may INVOKE this command". The **write policy**
answers a different question — "which ROWS may this actor mutate" — and is
declared once per entity in `shared/Access.scala`, mirror of the read policy:

<!-- compile-check -->
```scala
val AppWritePolicy: WriteRules[Schema, AppAccess.AuthContext] =
  WriteRules.exhaustive[Schema, AppAccess.AuthContext](
    WriteRule.ownedBy[Task],
    WriteRule.authenticated[Comment],
    WriteRule.public[FeedbackEntry],
    WriteRule.frameworkOnly[ImportCheckpoint],
    WriteRule.requireScope[Project](AppAccess.AppScope.ManageProjects.permission),
    WriteRule.requireScope[Membership](AppAccess.AppScope.ManageMembers.permission),
    WriteRule.assignedTo[Approval](_.approverId),
    WriteRule.of(AppAccess.sameOrganization[Document](_.orgId)),
    WriteRule.authenticated[Booking]
  )
```

`ownedBy` uses the entity's `@ownedBy` field (below), `authenticated` admits
any logged-in user to any row, `public` admits anonymous callers too (loud on
purpose), `frameworkOnly` leaves the entity to migrations and jobs, and
`assignedTo` admits the user the row names.
`WriteRule.requireScope` takes the scope's `PermissionScope`
(`AppScope.X.permission`); `AccessRule.requireScope` takes the `AppScope` case.

Wire it in `jvm/AppMain.scala` next to the read policy:
`override val writePolicy: WriteRules[Schema, AuthContext] = AppWritePolicy`.

The writer enforces these rules on every COMMAND-driven entity event —
including cascade-expanded children and scheduled drafts — inside the
lock, below all handler code. A command handler that forgets its
ownership check no longer ships an IDOR: the batch is rejected and
persisted as `CommandRejected`. `WriteRules.exhaustive` is compile-time
exhaustive: adding an entity to `Schema` without deciding who may mutate
it does not build. `WriteRule.perVerb(create = ..., update = ..., delete
= ...)` refines when the policies genuinely differ. Handler-level checks
remain welcome for richer error messages; they are no longer the only
line of defense.

**Event/job handler writes are NOT row-gated** (framework authority, no
actor — same trust as migrations; scope grants still rejected there). If
an event handler's write depends on who triggered the chain, check it in
the handler body explicitly. Enforcement fine print (pre-state
authorization, cascade root-actor, scheduled-draft rules): the
`permissions-read-policy` skill.

**Deliberate cross-user admin commands** opt out per command with
`overridesWritePolicy`: row write rules and owner immutability stop applying,
so `access` is the only gate:

<!-- compile-check -->
```scala
case class AdminDeleteTaskCommand(taskId: RefTo[Task]) derives MarcelCodec

object AdminDeleteTaskCommand extends Authed[AdminDeleteTaskCommand]:
  def access = AccessRule.requireScope[Schema, AdminDeleteTaskCommand](AppAccess.AppScope.ManageProjects)
  override def overridesWritePolicy = true

  def validate(args: AdminDeleteTaskCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: AdminDeleteTaskCommand, db: Db) =
    db.tasks.find(args.taskId).map(_.delete).toList
```

### Per-user ownership: `@ownedBy`

For per-user rows ("my tasks", "my notes") declare the owner field with
`@ownedBy` — it becomes framework-managed, same category as `id`/`createdAt`:

<!-- compile-check -->
```scala
@ownedBy("ownerId")
case class Task(
    id: RefTo[Task], createdAt: Instant, updatedAt: Instant,
    title: NonEmptyString,
    projectId: RefTo[Project],
    dueAt: Option[Instant],
    done: Boolean,
    ownerId: RefTo[User]
) extends Entity[Task] derives MarcelCodec, MarcelEntity:
  def project(using db: Db): Option[Project] = projectId.resolve
  def owner(using db: Db): Option[User] = ownerId.resolve
  def comments(using db: Db): List[Comment] = db.comments.referencing(_.taskId, this.id)

object Task extends MarcelEntityCompanion[Task]

case class NewTask(title: NonEmptyString, projectId: RefTo[Project], dueAt: Option[Instant], done: Boolean)
    derives MarcelCodec
```

The owner field is a required `RefTo[User]`, never an `Option`.
The runtime stamps the owner from the logged-in actor on create (server
AND optimistic client — "my items" views show creates instantly);
`New<Entity>` shapes and patches cannot carry the field, so spoofing is
unrepresentable; the field is immutable through updates. Pair with
`WriteRule.ownedBy[Task]`. Handlers never mention the owner:
`Task.create(NewTask(title, projectId, dueAt = None, done = false))`. Caveats (preview placeholder owner,
anonymous actors, migrations/system paths): `permissions-read-policy`.

The decision test when modeling: **if the session determines the user value,
it's ownership → `@ownedBy`. If the user picks the value (assignee, approver,
reviewer), it's domain data → plain `RefTo[User]` field in args, gated with
`WriteRule.assignedTo`/custom rules.** A Linear-style task has both:
`@ownedBy("creatorId")` plus a mutable `assigneeId` field.

### Coarse permissions: scopes

For app-global "can this role do X" checks, prefer **scopes** over inventing
helper functions; keep row-level rules (`@ownedBy`, `sameOrganization`) for
ownership. Scopes are a SEALED catalog — one `AppScope` enum per app, inside
`object AppAccess` in `shared/Access.scala` (shown above), with a case per
contract role (the scaffold adds missing ones), no string literals anywhere,
so a typo'd scope is a compile error. `jvm/AppMain.scala` wires the registry
once: `override def scopeRegistry = summon[ScopeRegistry[AppAccess.AppScope]]`.
`derives ScopeRegistry` needs the enum's `EnumCopy`, which labels each role
on the framework's People page in the app's locale: declare
`given appScope: EnumCopy[AppAccess.AppScope] = enumCopy[AppAccess.AppScope]`
in `Copy`, list it in `definitions`, and keep `import Copy.given` above the
enum (the scaffold writes all three). A given declared anywhere else is a
compile error.
A scope gates a command (REQUIRES_LOGIN for anonymous, FORBIDDEN without the
scope); its contract access is `scoped`:

<!-- compile-check -->
```scala
case class ArchiveProjectCommand(projectId: RefTo[Project]) derives MarcelCodec

object ArchiveProjectCommand extends Authed[ArchiveProjectCommand]:
  def access = AccessRule.requireScope[Schema, ArchiveProjectCommand](AppAccess.AppScope.ManageProjects)

  def validate(args: ArchiveProjectCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: ArchiveProjectCommand, db: Db) =
    db.projects.find(args.projectId).map(_.update(_.copy(archived = true)).draft).toList
```

Adding `.and(AppAccess.memberOfProject(...))` to that rule makes it scope AND
project membership, which reads as custom: the contract then declares custom
access.

**Granting/revoking is capability-gated with an explicit budget.** A granting
command extends `ScopeGrantingHandler` and declares `grantable` — the EXACT
scopes it may hand out; the app declares who may grant at all via
`.userScopesGrantedBy(...)` on `AppWritePolicy`. Do NOT try
`user.update(_.copy(scopes = ...))` — every `User` field update from app code
is rejected (`SYSTEM_ENTITY_NOT_WRITABLE`). Grants happen synchronously in
the gated command only, never from event/job handlers or scheduled drafts.
Worked example: the `users-and-auth` skill.

**Who may join, and the first privileged user, come from the contract's
`accessPolicy`, never from app code or a hardcoded credential.** Its entry mode
(`invite-only`, `open-sign-up`, `approval-required`) decides who may enter:
only `open-sign-up` opens `POST /__marcel/auth/register`. The framework serves
the whole entry flow, its waiting and decision screens and the People page; the
app builds none of these screens or entities, and app UI that offers people
management links there with `Link(NativePage.People)` (`frontend-tyrian`,
"Framework pages"). A one-time
bootstrap call grants its `builderRoles` plus `marcel:admin` to the builder's
email, in every entry mode. `marcel app scaffold` generates the policy into
`shared/ContractAccess.scala`, which `AppMain` receives as a `given`, and the
contract's record kinds and reference policies into
`shared/ContractPolicies.scala`; never edit either. ⚠️ **NEVER hardcode an
admin email/password in a migration or seed** — `Password.hash` makes a
literal argument a COMPILE ERROR for exactly this reason. See `users-and-auth`,
which owns the admission rules, the roleless case and the upgrade steps for an
old app that no longer compiles.

- **Never build a second admission gate.** No entity (members, invitations,
  access requests), allowlist, "approved" flag or custom rule that decides who
  may use the app at all, and no open sign-up plus a role check standing in for
  approval. `contract validate` warns `SECOND_ADMISSION_GATE` on a rule that
  guards every signed-in operation or visible entity; a rule over particular
  data (a person's own group's rows) stays ordinary business logic.
- **Business role workflows are not admission.** A command that lets a
  coordinator grant a business role (`ScopeGrant`, above) acts on people the
  framework already admitted. Keep it, and keep every business rule applying
  to the builder, whatever roles they hold.

The `marcel` prefix is **reserved for framework scopes** (an app enum case
shadowing it fails boot); the one reserved scope today is
`PermissionScope.MarcelAdmin` (`marcel:admin`). It gates the framework
`/__marcel/admin/` routes except `/__marcel/admin/access`, which answers only
a hosting supervisor. It decides access applications while the contract declares
no approvers, and the builder always holds it.

### Public creation; authenticated changes

Use `AccessRule.public` deliberately for no-login operations such as creating a
booking, submitting a contact request, or registering. A public operation does
not establish ownership of the row it creates. Reading or changing an existing
customer record requires an authenticated actor and the corresponding
`authenticated`, `sameUser`, scope, or custom access rule. For appointment
changes, the customer contacts the business and authenticated staff performs
the mutation.

### Command access

Every command declares `access` next to validation, and `marcel app verify`
compares it with the contract's access:

- Contract `public`, `authenticated` or `scoped` → write that builder
  directly as the access expression: `AccessRule.public`,
  `AccessRule.authenticated`, `requireScope`/`requireAnyScope`/
  `requireAllScopes` with `AppScope` cases, or an `.or` chain of
  `requireScope`/`requireAnyScope` rules (any-of).
- Every other rule reads as `custom`: any `.and`, an `.or` with any other
  rule, `sameUser`, a named val, a helper that is not `transparent inline`,
  a statement other than an import before the rule, a `return` inside it.
  Declare it in the contract as `{"kind":"custom","rule":"<id>"}`, whose
  `access` rule describes who may call it.
- Contract `owner` access (argument + entity) stays `owner` in the contract.
  The framework has no owner builder, so write a custom `AccessRule` that
  loads the row the argument references and checks that the actor owns it
  (`CompleteTaskCommand` below); `marcel app verify` expects a custom rule
  there. Compare the actor with a stored row, never with a user id the
  arguments carry: the caller chooses that id.
- On a transition no use case drives, `access` is only the contract's
  builder; a custom rule goes on the command of a use case that drives the
  edge.

`RenameProjectCommand` declares custom contract access, and
`CompleteTaskCommand` declares
`{"kind":"owner","argument":"taskId","entity":"task"}`. Each
`optimisticHint` mirrors its handler: an update on an existing row is
optimistic too. A rename is an edit, so it takes a patch ("Edits send
per-field patches").

<!-- compile-check -->
```scala
case class ProjectName(name: String) extends PatchShape[Project] derives PatchSchema

case class RenameProjectCommand(project: Patch[ProjectName]) derives MarcelCodec

object RenameProjectCommand extends Authed[RenameProjectCommand]:
  def access =
    AppAccess.memberOfProject[RenameProjectCommand](_.project.ref)
  override def whenDataChangedSinceSeen(conflict: Conflict[RenameProjectCommand]) = Overwrite

  def validate(args: RenameProjectCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: RenameProjectCommand, db: Db) =
    List(EventDraft.updateEntity(args.project))

case class CompleteTaskCommand(taskId: RefTo[Task]) derives MarcelCodec

object CompleteTaskCommand extends Authed[CompleteTaskCommand]:
  def access =
    AccessRule
      .authenticated[Schema, CompleteTaskCommand]
      .and(AccessRule.when[Schema, AuthContext, CompleteTaskCommand]((args, ctx) =>
        ctx.db.tasks.find(args.taskId).exists(task => ctx.actor.exists(_.id == task.ownerId))
      ))

  def validate(args: CompleteTaskCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: CompleteTaskCommand, db: Db) =
    db.tasks.find(args.taskId).map(_.update(_.copy(done = true)).draft).toList
```

Most app commands are `authenticated`, scoped, or domain-scoped (a named
`AppAccess` helper with custom contract access, not an inline lambda).
`AccessRule.public` only for genuinely anonymous actions (signup, public
booking, public contact) — never because the UI hides the button.

Frontend authed pages receive the verified `user: User` in
`viewAuthed`/`updateAuthed`; public pages receive `viewer: Viewer`. Use
`CommandSpec.canRun(...)` or `CommandFormHandle.submit(...)` to hide,
disable, or locally reject controls — that's UX, not security; the server
runs the same rule with the JWT-derived actor before the handler.

Dispatch is NOT confirmation: `form.submit`/`handle.run` only emit the
command — the server can still reject it. Derive every command UI state
from the handle (`submitting`/`pending`, one-shot `confirmed`,
`errorsOf`/`formErrors`/`lastError` — always rendered somewhere); never
keep a parallel `submitted`-style boolean in the model. Post-confirmation
behavior goes in the generic `commandConfirmed[M]` hook, guarded with
`confirmed.is(SomeCommand)`. It returns the current `M`; navigation is a
typed `PageEffect.Navigate(AppRoutes.table.urlFor[Page.ItemDetail](ref))`. Full patterns: the
`frontend-tyrian` skill.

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
"Name a definition after its sentence"). The running app's
`shared/Copy.scala`, which every later example draws its sentences from:

<!-- compile-check -->
```scala
package app

import marcel.i18n.*

object Copy:
  val bookARoom = copy("Book a room")
  val helloName = copy("Hello, {name}!")
  val bookingCount = plural(one = "{n} booking", other = "{n} bookings")
  val slotTaken = copy("The {time} slot is already taken.")
  val moreHighChairsThanGuests = copy("A booking cannot need more high chairs than guests.")
  val projectHasMaximumOpenTasks = copy("{project} takes up to {limit} open tasks. This would make {count}.")
  val dueAfterProjectStart = copy("The due date must be after the project starts.")
  val emptyName = copy("Name cannot be empty.")
  val taskChanged = copy("Someone else changed this task. Check the current value and save again.")
  val limitChanged = copy("Someone else set this limit to {current}. Save again to replace it.")
  val limitRemoved = copy("Someone else removed this limit. Save again to create it.")
  val assistantCouldNotAnswer = copy("The assistant could not answer right now. Please try again.")
  val assistantNotConnected = copy("The assistant isn't connected yet. Ask an admin to check its API key.")
  val assistantRefusedRequest = copy("The assistant refused this request (code {code}). Contact support with this code.")
  val projectNotFound = copy("Project not found.")

  given bookingStatus: EnumCopy[BookingStatus] = enumCopy[BookingStatus]
  given appScope: EnumCopy[AppAccess.AppScope] = enumCopy[AppAccess.AppScope]

  // Always the final declaration in this object.
  val definitions = CopyCatalog.complete[Schema](
    bookARoom, helloName, bookingCount, slotTaken, moreHighChairsThanGuests,
    projectHasMaximumOpenTasks, dueAfterProjectStart, emptyName, taskChanged,
    limitChanged, limitRemoved,
    assistantCouldNotAnswer, assistantNotConnected, assistantRefusedRequest, projectNotFound,
    bookingStatus, appScope
  )
```

- client: `t(Copy.bookARoom)`, `t(Copy.helloName, "name" -> …)`,
  `tn(n, Copy.bookingCount)` for every count, `t(enumValue)` (with
  `import app.Copy.given`), `Select.forEnum[E]`, and
  `PageEffect.Error(t(Copy.x))` and `ToastIntent.*(t(Copy.x))`, which
  take a `String`;
- shared/server: a sentence without placeholders goes in directly
  (`OperationError.Field("name", RuleErrors.EmptyName, Copy.emptyName)`); one
  with placeholders goes in a `Message`
  (`OperationError.Field("period", RuleErrors.SlotTaken, Message(Copy.slotTaken, "time" -> Arg.Instant(period.start)))`),
  `Message.plural(n, Copy.bookingCount)` for a count, and
  `ValidationCode.custom("HIGH_CHAIRS_EXCEED_GUESTS", Copy.moreHighChairsThanGuests)`;
- enums get an `EnumCopy` in `Copy` (`enumCopy[E]`, `.withLabels(...)` to
  override a label), the `AppScope` enum included; dates/money/numbers through
  `fmt.*`, never a hand-rolled
  `dd/MM/yyyy` or `R$`;
- a sentence that shows a calendar month (`YearMonth`) or a date in a chosen
  format is typed copy, called by position:
  `copy("Review: {period}", "period" -> param[YearMonth](DateFormat.MonthYear))`
  renders "novembro de 2026" through `Copy.reviewMonth(month)` in a view,
  `Arg(month, DateFormat.ShortMonthYear)` overrides the format, and
  `Copy.reviewMonth.message(month)` is the `Message` (`i18n` skill, "Months
  and dates in a sentence");
- an amount in a server sentence is a placeholder filled with
  `Arg.Money(cents, currency)` in the amount's own currency code; the build
  checks none of this;
- a `{placeholder}` carries data (a name, number, date, amount), never a
  word: wording that changes with a value is one `copy` per case, picked
  with `match`. A helper that returns translated text declares
  `Translated` (`import marcel.i18n.Translated`), so the compiler keeps it
  out of placeholders;
- a write constraint rejects with `WriteConstraint.reject` /
  `rejectWhen` / `rejectUnless`, never a bare `Some(...)` / `Option.when(...)`.

**The COMPILER enforces all of it, and it touches no files.** A raw English
literal where the framework takes a definition (there is no such overload), a `copy(...)`
source that is not a literal, placeholders that do not match the arguments
supplied, translated text (`t(...)`, an enum label) passed as an argument, a
plural whose two forms disagree, a definition you declared and did
not register in `definitions`, a `definitions` that is not the object's last
field, a schema enum with no `EnumCopy`, and a `t`/`tn`/`fmt` in a field
evaluated at construction (`val title = t(Copy.x)` on an object — use `def`)
are all BUILD errors at the call site.

**You translate the app, in `web/i18n/pt-BR.json` and nowhere else.** Once its texts are
final, run `marcel i18n sync` with `marcel dev` running: it creates an entry for each
definition, empties the ones whose English changed and removes the unused ones. Then write
the translations it lists. `marcel dev status` lists what is still missing, and
`marcel build` refuses an app with a definition that has no translation, was translated from
English that has since changed, or whose translation contradicts its shape or placeholders.
Only the languages in `AppMain`'s `locales` count, and English needs no file. The app build's
test step sets `MARCEL_LOCALE=en`, so an app that a spec starts through `AppRunner` shows the
English copy you wrote. Full rules: the `i18n` skill.

AppContract v13 represents per-row temporal behavior in top-level `temporalRules`. Commands that
establish or move the anchor use `schedule: "temporal-rule"`. The CLI compares only the stable
declaration surface visible without execution: registration, entity, literal rule/step keys,
anchor (a datetime field, or one endpoint of a datetime-interval field: `_.period.start`), and
literal offsets. Conditions, emitted event/effect refs, event arguments, and
arbitrary calculations remain JSON-owned English managed context and are not sync checks.

## Entity record kinds and mutability

**An entity that represents a fact, commitment, or transaction must be
immutable and semantically self-contained.** An entity may be mutable
only when it represents current replaceable state, an ephemeral
operational projection, or one explicitly declared lifecycle field.
Every AppContract v13 entity declares one kind: `current-state`
(replaceable truth about now — ordinary updates allowed),
`immutable-record` (something that happened or was accepted — correct
mistakes by appending a correction/superseding record, never by
rewriting), or `lifecycle-record` (frozen business terms plus one
controlled status field, e.g. a `Booking`). If a proposed current value
accumulates from discrete, attributable facts — a board, balance, score,
or stock level — read
["Model discrete changes as immutable facts"](.agents/skills/create-entity/SKILL.md#model-discrete-changes-as-immutable-facts)
before choosing the contract or code shape. Creating another entity is
a no-brainer, not a modeling failure — drafts, corrections, attempts and
submissions are first-class entities whenever that keeps records
immutable. Show who changed a record, and its past states, from its
history (next section). References held by
immutable/lifecycle records declare `identity` or `capture` semantics;
durable records default to `Restrict` (never cascade-delete them).
The writer enforces the kinds
from `shared/ContractPolicies.scala` on every app write: it rejects an
update to an immutable record, a change to a lifecycle record's frozen
terms, and a delete of an immutable record or of a lifecycle record outside
its deletable states. Current-state rows stay deletable, and trusted
migrations bypass these checks. Full doctrine, examples, and transition-fact
rules: the `create-entity` skill.

## Edits send per-field patches

Creating a row and editing one are different intents, so they are different
commands. A create carries the whole value and rejects if the row already
exists. An edit names the row by its ref and carries a patch, so it can
never bring back a deleted row or overwrite a field nobody changed.

By itself, a create finds an existing row only by ref: for one row per email
or per person, declare `@uniqueKeys` (`unique-keys`).

A single create-or-update command means "this is now the whole value". Use it
when the person does not care which of the two happens: an RSVP, a
preference, a limit per category. It takes plain arguments and declares what
happens when someone else got there first, as below. Never use it to edit part
of a row.

A command that saves what a person edited on an existing row takes a
`Patch` of a `PatchShape`: the entity fields that screen edits, named for
what the person sees (`TaskDetails`, `ProjectName`), never for the verb
(`EditTask`); one shape name is one case class, so reusing it for other
fields fails with `PATCH_SHAPE_NAME_COLLISION`. The patch carries only the
fields the person changed. A field it leaves out keeps its latest stored
value, so two people editing different fields of one row both land, even
from an offline browser. When both edit the same field, the command decides.

<!-- compile-check -->
```scala
case class TaskDetails(title: NonEmptyString, dueAt: Option[Instant])
    extends PatchShape[Task] derives PatchSchema

case class EditTaskCommand(task: Patch[TaskDetails], shouldNotifyProject: Boolean)
    derives MarcelCodec

object EditTaskCommand extends Authed[EditTaskCommand]:
  def access = AccessRule.authenticated[Schema, EditTaskCommand]
  override def whenDataChangedSinceSeen(conflict: Conflict[EditTaskCommand]) =
    Reject(Copy.taskChanged)
  def validate(args: EditTaskCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: EditTaskCommand, db: Db) =
    List(EventDraft.updateEntity(args.task))
```

A command that writes what a person typed to a row that may already exist
declares `whenDataChangedSinceSeen`. With a `Patch` it does not compile without
it; with plain arguments `marcel build` reports `MISSING_CONFLICT_DECISION`. It
answers one question: this person changed the limit from 500 to 800, but
meanwhile someone else made it 600. What happens?

- `Reject(message)` stores nothing. Choose it when overwriting would lose a
  decision another person made: an amount, a limit, a date, a price, a text
  several people write. The copy says what happened in the app's words
  ("Someone else changed this budget. Check the current value and save
  again."). The framework does the rest: it shows that message, marks each
  field that changed with its current value, keeps what the person typed, and
  takes a second save as their confirmation.
- `Overwrite` stores the edit over the newer value. Choose it when only one
  person edits the row, or the latest answer is the right one: a preference, a
  personal note, a display name.

The framework calls it only when there is a conflict, and the answer covers the
whole command. Read `conflict` to decide per field or to write a richer message:

<!-- compile-check -->
```scala
import marcel.i18n.Message

case class SetBudgetCommand(category: String, limit: Int) derives MarcelCodec

object SetBudgetCommand extends Authed[SetBudgetCommand]:
  def access = AccessRule.authenticated[Schema, SetBudgetCommand]
  override def whenDataChangedSinceSeen(conflict: Conflict[SetBudgetCommand]) =
    conflict.current(_.limit) match
      case Some(limit) => Reject(Message(Copy.limitChanged, "current" -> limit))
      case None if conflict.kind == Conflict.Kind.Removed => Reject(Copy.limitRemoved)
      case None => Overwrite
  def validate(args: SetBudgetCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: SetBudgetCommand, db: Db) = createOrUpdateBudget(args, db)
```

`changed(_.limit)` says whether someone else changed that field, `seen` and
`current` give the value the person saw and the one stored now. In a `Patch`
name the field with `FormPath.within[EditTaskCommand](_.task)(_.title)`. `kind`
is `Changed`, `Created` (the row appeared after the form opened) or `Removed`
(it was deleted; found through the entity's `@uniqueKeys`).

Only a field both people changed, to different values, is a conflict. A field
the person left as they saw it keeps the newer value.

A form knows what the person saw: one bound with `bind(db)` for a `Patch`, any
command form for plain arguments. For plain arguments the framework compares
only an argument named like the entity field it writes, so keep the names
equal. A `setValue` or `setDraft` counts as showing the stored value, so apply
what the person types or picks with `setInput` and the other observation
methods, or through `FormUi`. A command sent without a form, by a button or a
job, overwrites.

For a `Patch` outside a form, such as a button on a row or a test, build it
from the row on screen:
`Patch.fromRow[TaskDetails](task).set(_.dueAt, None)`. `Patch.of(taskId)` does
not know what was seen, so `Reject` refuses it with `UNVERIFIABLE_EDIT`. It
refuses an edit of a row the person's read rule hides with `FORBIDDEN`. Hold a
`Patch` in a case class or a standard collection such as `List`: the compiler
refuses one inside any other container.

Prove a `Reject` of a `Patch` with a scenario of two people editing one field: the `tests`
skill, "An edit through a `Patch`".

- Every command that edits an existing row takes a patch, even for one field.
  `row.update(_.copy(...))` stays for values the command decides itself
  (`done = true`) and for the whole value a create-or-update command writes.
- A command may take several patch arguments, and plain arguments beside
  them (the checkbox above).
- The owner field, the lifecycle status, `SensitiveValue` and `file` fields
  never go in a shape: `derives PatchSchema` rejects the owner field and a
  `SensitiveValue`, the lifecycle status fails when the shape's schema is
  first used, and the contract refuses a `file` field
  (`FILE_PLACEMENT_FORBIDDEN`). Reassigning an owner or moving a status is
  its own command.
- When that hint is the whole write, the handler is a `PureHandler`. A
  patch of a deleted row is rejected with `MISSING_REF`.
- The page edits through `EditTaskCommand.form.editing(_.task, taskId)`
  (`frontend-tyrian`, "Edit forms").

The contract declares the argument as
`{"kind":"patch","entity":"task","shape":"TaskDetails","fields":["title","dueAt"]}`
(`app-contract`).

## Entity history: who changed what, and when

Every durable entity has a history: each committed change to a record,
with who made it and when. Show change logs, audit trails, previous
values and "who changed what and when" from it.

- `db.<entity>.history(ref)` in shared code and pages answers
  `SliceOne[NonEmptyList[HistoryEntry[E]]]` (`cats.data.NonEmptyList`),
  oldest first. In the browser it is `Pending` until the session delivers
  it, then `Found` or `Absent`, and it stays live as commits land. On the
  server it is never `Pending`, so JVM code calls the total
  `db.<entity>.readHistory(ref): List[HistoryEntry[E]]`, empty when the
  record has none.
- A history the server cannot read is `Absent` in the browser, so the
  page's empty state covers it, and the framework shows its own "could
  not be loaded" notice once; on the JVM the read throws
  `HistoryReadException`, so a command that reads it fails.
- An entry is one transaction's effect on the record. `change` is
  `EntityChange.Created(after)`, `Updated(before, after)` or
  `Deleted(before)`, whole records with migrations and defaults applied,
  so a previous value is never unknown: in versions written before a
  field existed, it reads as the value its schema evolution supplies.
  `change.changed(_.field)` is `Some(FieldChange(before, after))` only for
  an `Updated` that changed the field. `origin` is
  `ChangeOrigin.Command(name, actor)`,
  `Async(principal)` (event handlers, jobs, timers, crons),
  `Migration(name)` or `DirectAppend`. `at` is the commit time, `txn`
  groups the entries one transaction wrote across records, and
  `transitions` are the workflow moves it recorded. `versions` on a
  `List[HistoryEntry[E]]` gives every committed state; on the shared
  result, call `history.toList.versions`.
- The browser filters strictly by the entity's read rule: the reader gets
  the history only when the rule allows the current row (for a deleted
  record, its last state), and an entry whose `before` or `after` the
  rule refuses is left out. Server code reads every entry, so a live
  query over history returns only what its `access` entitles the reader
  to (a count, a date, a name they may see), never an entry or a field
  value the read rule refuses.
- `@ephemeral` entities have no history. The read throws
  `HistoryReadException` on them, inside `Migration.run`, and on a
  detached db: in a scenario read it from `world.db`, never from
  `world.viewedBy(...).db` or `TestDb`.
- A command whose handler reads history re-runs whenever another commit
  lands while it runs, and a live query whose `run` reads history re-runs
  after every commit. Read history there only when the result needs it.

A page reads history over its own `db` through a Repository function,
like this task page's due-date log: newest first, and `Absent` when there
is nothing to show. A value computed from histories the reader does not
fully hold is a live query (`live-query` skill). The `frontend-tyrian`
skill's "Show a record's history" renders this log, with the changer's
name from the app's profile entity, since `User` rows never reach the
browser:

<!-- compile-check -->
```scala
import cats.data.NonEmptyList

final case class DueDateChange(
    at: Instant,
    changedById: Option[RefTo[User]],
    dueAtChange: FieldChange[Option[Instant]]
)

object TaskRepository:
  def dueDateChanges(taskId: RefTo[Task])(using db: Db): SliceOne[NonEmptyList[DueDateChange]] =
    db.tasks.history(taskId).fold(SliceOne.Pending)(
      history =>
        NonEmptyList
          .fromList(history.toList.reverse.flatMap(dueDateChange))
          .fold(SliceOne.Absent)(SliceOne.Found(_)),
      SliceOne.Absent
    )

  private def dueDateChange(entry: HistoryEntry[Task]): Option[DueDateChange] =
    entry.change.changed(_.dueAt).map(DueDateChange(entry.at, actorOf(entry.origin), _))

  private def actorOf(origin: ChangeOrigin): Option[RefTo[User]] = origin match
    case ChangeOrigin.Command(_, actor) => actor
    case ChangeOrigin.Async(JobPrincipal.Actor(actor)) => actor
    case _ => None
```

**History is for reading the past, not for enforcing rules.** Read it
only to show or return the past: page views, Repository reads, a live
query's `run`, a handler's result. Decide every rule over current state
or over a field recorded when the fact happened: `validate`, `access`,
`optimisticHint`, invariants, write constraints, read and write
policies, `buildAuthContext`, workflow guards and handler decisions. In
the browser history can still be `Pending`, and an invariant that reads
it fails boot.

Record the past yourself, in a field or an entity written when it
happens, only for what history cannot give:

- a past fact that a rule reads ("who first approved");
- an action the app performs that changes no record, such as an export
  or a report it sends;
- one feed across many records.

## Domain validation is typed first

Do not default to raw `String` / `Int` when the domain already tells
you the invariant. Prefer Marcel primitives:

<!-- compile-check -->
```scala
case class Product(
    id: RefTo[Product],
    createdAt: Instant,
    updatedAt: Instant,
    name: NonEmptyString,
    slug: Slug,
    website: Option[UrlString],
    supportPhone: Option[PhoneNumber],
    title: MaxLengthString[80],
    rating: BoundedInt[1, 5],
    price: MoneyCents["USD"]
) extends Entity[Product]
    derives MarcelCodec, MarcelEntity
```

Available primitives today: `NonEmptyString`, `Email`, `UrlString`,
`Slug`, `PhoneNumber`, `HexColor`, `MinLengthString[N]`, `MaxLengthString[N]`,
`LengthString[Min, Max]`, `PositiveInt`,
`NonNegativeInt`, `PositiveLong`, `NonNegativeLong`,
`BoundedInt[min, max]`, `MoneyCents["USD"]` (or another currency code).
They decode/validate at the boundary, export `fieldConstraints` to the
schema, and are reused by frontend forms.

**Most primitives check; canonical primitives also rewrite.** For ordinary validated strings,
`parse` hands the value back exactly as given — `NonEmptyString.parse(" ab ")` is `Right(" ab ")`,
and length bounds count the raw value. What every presence-carrying
string type rejects is a whitespace-only value (`NonEmptyString`,
`MinLengthString[N≥1]`, `LengthString[Min≥1, _]`): `"   "` is an
unfilled field, not a 3-character name. Trimming is the input layer's
job and Marcel forms already do it — `SchemaForm.coerce` trims every
submitted field, so a form that sends `"   "` for a required field gets
`REQUIRED_FIELD_MISSING`. When you parse a raw string yourself (a page
model, an external payload), trim it explicitly first. The exceptions are the primitives whose
whole point is a canonical form: `Email` (trims + lowercases), `UrlString` (trims), `Slug`,
`PhoneNumber`, and `HexColor`. `PhoneNumber` removes separators such as spaces, dashes, dots, parentheses, and
slashes while preserving an optional leading `+`, so `PhoneNumber.parse("(11) 98765-4321")` stores
the same value as `PhoneNumber.parse("11987654321")`. `HexColor` accepts exactly `#` followed by
six ASCII hex digits and lowercases them without trimming: `HexColor.parse("#Aa00FF")` stores
`#aa00ff`; surrounding whitespace is invalid.

**Name the domain's nouns — value objects.** When several fields travel
together as one noun of the domain (a slot, a score, a period), define
ONE shared `case class` for it, named by the domain's own word, and
reuse that exact type everywhere the noun appears: repository return,
query result, command arg, page rendering. (Entity fields are the
exception: persist the VO's fields flattened into the entity — a nested
case class falls through to opaque JSON storage.) Never re-declare the
shape ad-hoc per use case, and never name it after a use case
(`XResult`, `XPayload`) when it is a domain word. Domain primitives
cover one-field nouns; a multi-field noun deserves the same treatment.
Not every noun is an entity: a concept the app *computes* from existing
state (current availability, a computed total, an eligible option) is
returned by a repository method, not stored as a Schema entry.

Use `MarcelValidator` for object-level invariants that depend on more
than one field:

<!-- compile-check -->
```scala
case class CreateBookingCommand(
    room: String,
    period: DateTimeInterval,
    guests: PositiveInt,
    highChairs: NonNegativeInt
) derives MarcelCodec

object CreateBookingCommand extends Authed[CreateBookingCommand]:
  def access = AccessRule.authenticated[Schema, CreateBookingCommand]

  given MarcelValidator[CreateBookingCommand] =
    MarcelValidator.rules(
      Validate[CreateBookingCommand]
        .form(ValidationCode.custom("HIGH_CHAIRS_EXCEED_GUESTS", Copy.moreHighChairsThanGuests))(
          args => args.highChairs.value <= args.guests.value
        )
    )

  def validate(args: CreateBookingCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: CreateBookingCommand, db: Db) =
    List(
      Booking
        .create(
          NewBooking(args.room, args.period, args.guests, args.highChairs, BookingStatus.Confirmed)
        )
        .draft
    )
```

Its `optimisticHint` mirrors the handler's events, so the booking shows
instantly.

Keep `CommandSpec.access` for permission checks. The runtime turns it
into `CommandSpec.authorize(args, actor, db, authContext)`, runs it after args
validation and before the handler, and persists denials as
`CommandRejected`. Keep `CommandSpec.validate(args, db, clock)` for
command-local argument checks against current state and client fail-fast UX. A rule that allows an
action only inside a time window, while the row's state does not change when time passes ("an
outcome is recorded only after the appointment's end time"), goes in `validate` and reads
`clock.now_!()`: on the server that is the instant `handle` reads from `ports.clock`, in the browser
the device's time, so the server's instant decides. A rule where the row's state changes when time
passes ("a reservation expires after 15 minutes") is a temporal rule (`temporal-rules` skill). A
mutation-time rule
that migrations/jobs/events must not bypass belongs in a JVM `WriteConstraint`, registered through
`AppMain.writeConstraints`; intentionally keep a shared `validate` copy when forms or optimistic
dispatch need the same early feedback. Use a declared invariant (`shared/Invariants.scala`) only
for a timeless property that must also hold after replay/at boot. Status-transition legality belongs
in the entity workflow. All three writer mechanisms cover paths `validate` never sees. Field/local
object validation belongs in primitives and `MarcelValidator`. The root Service remains the
canonical implementation path even when the writer supplies the non-bypassable safety floor.

`validate` is enforced server-side, not just in the optimistic client:
the runtime pipeline is args `MarcelValidator` → `access` →
`validate(args, db, clock)` → `handle`, all against the same state
snapshot the handler sees — and the commit only lands if nothing the
pipeline read changed in the meantime (the runtime re-runs the whole
pipeline against fresh state otherwise). A rule written once in the spec rejects a direct
POST exactly like it rejects the optimistic dispatch — there is no
bypass, and you never need to re-check it in the handler body or wrap
handlers to re-run it.

Validation errors use `ValidationCode`, not raw strings. Prefer built-in
codes such as `ValidationCode.MustBeNonEmpty`,
`ValidationCode.MustBePositive`, `ValidationCode.InvalidEmail`, and use
`ValidationCode.custom("APP_SPECIFIC_CODE", Copy.appSpecificReason)` only
for domain-specific codes — the second argument is the sentence a person
reads, declared in `shared/Copy.scala`; there is no one-argument form and
no overload taking an English literal. Raw strings in `ValidationError`
and `Validate` helpers should fail compile.

## Refs are bidirectional (mandatory convention)

Every `RefTo[X]` field (or `Option[RefTo[X]]`) follows a strict naming
+ accessor convention. The framework **lints**, doesn't auto-generate —
the agent writes one-line resolvers; the compiler enforces consistency.

**Naming.** Storage field ends in `Id` (singular) or `Ids` (list, when
list-refs are supported), as `Task.projectId` and `Task.ownerId` above; an
optional ref is `Option[RefTo[X]]` with the same suffix. The framework's own
`id: RefTo[Self]` is exempt — it's the entity's own ref, no `xId/x` split
applies.

The `extends Entity[Self]` marker is mandatory on every `derives
MarcelEntity` case class — the macro rejects without it. It's what
brings the in-place extension methods `entity.update(_.copy(...))` and
`entity.delete` into scope. Declaring the companion `extends
MarcelEntityCompanion[<E>]` is optional and adds the `<E>.create(New<E>)`
shorthand; the equivalent without it is
`EventDraft.createEntity[<E>](...)`. Both forms return `Created[<E>]`
(preview + draft) — destructure with `val Created(item, draft) = ...`
or take `.draft` if you only need the event.

**Forward accessor** (every ref field gets one). Resolves the typed id
to the entity value via the in-scope `Db`, named for the field without its
suffix: `def project(using db: Db): Option[Project] = projectId.resolve` on
`Task` above.

`.resolve` works on `RefTo[X]`, `Option[RefTo[X]]`, and (future)
`List[RefTo[X]]` — same name, three shapes. Returns `Option[X]` /
`Option[X]` / `List[X]`. `None` for dangling refs (logged via
`QueryDiagnostics`).

**Back-ref accessor** on the targeted entity. Whenever entity `S` has a
`RefTo[T]` field, the macro on `Schema.entitiesOf` requires `T` to
declare `def <sLabel>(using db: Db): List[S]`, where `<sLabel>` is the
schema label for `S`. `Task.projectId` points at `Project`, and the schema
labels `Task` as `tasks`:

<!-- compile-check -->
```scala
case class Project(
    id: RefTo[Project], createdAt: Instant, updatedAt: Instant,
    orgId: String,
    name: String,
    archived: Boolean,
    startAt: Instant,
    openTaskLimit: Int
) extends Entity[Project] derives MarcelCodec, MarcelEntity:
  def tasks(using db: Db): List[Task] = db.tasks.referencing(_.projectId, this.id)
```

`referencing(_.<refField>, this.id)` reads only the rows that point at
`this.id`, through the field's index — same result and ordering as
`where(_.<refField>.contains(this.id))`. The selector is a direct field access
lifted to the field name at compile time and type-checked against the
target's ref type. Use the schema-label form (`db.tasks`) in back-ref bodies;
`db.view[X]` is the type-driven escape hatch for code that has no
schema label in scope (generic helpers, tests).

**Refs to `User` are exempt from the back-ref rule.** `User` is a
`@systemEntity` — framework-owned and not in your `Schema` — so the
runtime resolves `RefTo[User]` without you declaring `User` in the
schema, and you never add a back-ref accessor to `User` (you can't
edit it). Just declare the forward accessor on your own entity:
`def owner(using db: Db): Option[User] = ownerId.resolve`. This is the
canonical ownership link (`@ownedBy` + `ownerId: RefTo[User]`, above).
Caveat — that forward accessor resolves **server-side only**: system
rows never reach the client, so `ownerId.resolve` is always `None` in
shared/Tyrian view code. Read owner data in the handler, or denormalize
the field the UI needs (e.g. a `String` display name) onto your entity.

**Ambiguous back-refs** (entity `S` has 2+ `RefTo[T]` fields, `T` an
app entity) = compile error. Declare one explicit accessor per field on
`T`, named `<field-without-Id><S>s` (e.g. `giverId`/`receiverId:
RefTo[Participation]` on `Restriction` → `def giverRestrictions` /
`def receiverRestrictions` on `Participation`, each using
`db.restrictions.referencing(_.giverId, this.id)`). The lint's error
message is copy-pasteable. Two `RefTo[User]` fields are *not* ambiguous:
`User` is a system target — declare only the forward accessors.

**List refs are not yet supported by the framework**
(`tagIds: List[RefTo[Tag]]` errors with a join-entity workaround
suggestion). Use a join entity for many-to-many until lists land:

<!-- compile-check -->
```scala
case class PostTag(
    id: RefTo[PostTag], createdAt: Instant, updatedAt: Instant,
    postId: RefTo[Post], tagId: RefTo[Tag]
) extends Entity[PostTag]
    derives MarcelCodec, MarcelEntity:
  def post(using db: Db): Option[Post] = postId.resolve
  def tag(using db: Db): Option[Tag] = tagId.resolve
```

## Cascade-on-delete policy (`@onDelete`)

Every ref field has a referential-integrity policy enforced by the
runtime when the target is deleted. **Defaults are inferred from
optionality**:

- `RefTo[X]` (required) → `OnDeleteRule.Restrict` — deletion of `X` is
  blocked while a referrer still points at it.
- `Option[RefTo[X]]` (optional) → `OnDeleteRule.Nullify` — referrers
  stay, the optional ref becomes `None`.

Override with a class-level annotation; here deleting a task drops its
comments:

<!-- compile-check -->
```scala
@onDelete("taskId", OnDeleteRule.Cascade)
case class Comment(
    id: RefTo[Comment], createdAt: Instant, updatedAt: Instant,
    taskId: RefTo[Task],
    body: String
) extends Entity[Comment] derives MarcelCodec, MarcelEntity:
  def task(using db: Db): Option[Task] = taskId.resolve
```

Three policies:

- `Cascade` — referrer is deleted in the same batch (recursively).
  Use when the child has no meaning without the parent
  (`Comment ← Task`, `OrderLine ← Order`).
- `Restrict` — the whole batch is rejected with
  `OperationError.Reference(FrameworkErrors.RefsExist, …)`. Default for required
  refs. Use when deletion of the target must require explicit cleanup
  of the children first.
- `Nullify` — referrer keeps existing, its ref becomes `None`.
  **Only valid on `Option[RefTo[X]]`** — compile error otherwise.
  Default for optional refs. Use when the child has independent value
  but had a weak reference to the target (`Task.assigneeId ← User`).

The macro validates the annotation at compile time (unknown field,
non-ref field, `Nullify` on a required ref, duplicate declaration — all
compile errors with clear messages).

**Runtime behavior.** Cascade fires for every `EntityDeleted` event in
the batch regardless of who emitted it, and expansion runs before
structural + uniqueness validation. The persisted log contains the
expanded batch — replay never re-runs cascade, so changing the policy
later does not invalidate old logs. A handler that re-points a referrer
in the same batch *before* deleting the target sees it escape the
cascade (the batch is projected incrementally during expansion).

## Lifecycle state machines (workflows)

**Abandonment and recovery.** Before finalizing a lifecycle specification,
record for every nonterminal state whether remaining there indefinitely is
valid and what happens if the expected next action never occurs. Account for
the responsible user leaving or changing their mind, and the effect on anyone
else waiting. Define the applicable cancellation, recovery, reassignment, or
expiration behavior.

Choose behavior appropriate to the app: a saved draft may remain indefinitely
and be resumed later; an approval request may allow withdrawal or reassignment;
a temporary reservation may expire and release capacity. These are possible
policies, not requirements for every lifecycle.

When an entity has a status enum with movement rules ("only a submitted
ticket can be approved", "shipped never goes back to placed"), declare
the state machine on the entity companion instead of hand-rolling checks —
read the `workflow-state-machine` skill before building any
approval/lifecycle flow:

<!-- compile-check -->
```scala
enum TicketStatus derives EnumCodec:
  case Draft, Submitted, Approved

case class Ticket(
    id: RefTo[Ticket], createdAt: Instant, updatedAt: Instant,
    title: String,
    status: TicketStatus
) extends Entity[Ticket] derives MarcelCodec, MarcelEntity

object Ticket extends MarcelEntityCompanion[Ticket]:
  val submit = transition[Ticket, TicketStatus](
    "submit", from = TicketStatus.Draft, to = TicketStatus.Submitted)
  val approve = transition[Ticket, TicketStatus](
    "approve", from = TicketStatus.Submitted, to = TicketStatus.Approved,
    access = AccessRule.requireScope(AppAccess.AppScope.Approver))

  given workflow: Transitions[Ticket, TicketStatus] =
    Transitions[Ticket, TicketStatus](_.status)(
      initial = TicketStatus.Draft, submit, approve
    )(terminal = Set(TicketStatus.Approved))
```

One declaration buys: writer enforcement of edge legality / terminal
freeze / initial state on EVERY write path (never re-check legality in a
handler); each move in the ticket's history (`transitions`, see "Entity
history"); and `Ticket.workflow.enabled(row, actor, db)` for
rendering exactly the legal action buttons.

Declaring the state machine publishes NO wire commands: every transition is
moved only by a handler you write and register — one extending the
transition's spec (`Handler(Ticket.approve.command)`), or a use-case
command with its own spec that emits `Ticket.approve.draft(ticket.id)`.
`marcel app scaffold` scaffolds an explicit spec + handler for eligible orphan
transitions (no owning use case); orphan edges with custom or
anon-reachable access fail contract validation instead. Async reactions
("email on approve") subclass `OnTransition` — durable, retried, never
blocks the transition. Anonymous-access rules on transitions, the
decision rules, and full patterns: the `workflow-state-machine` skill.

## Cross-entity invariants

When a rule constrains multiple rows together — "max 10 guests per
table", "one active sprint per project", "never oversell stock", "no
double-booking", "task due date after project start" — declare it in
`shared/Invariants.scala`, never in handler or `validate` code. Read
the `invariants` skill before writing any capacity/quota/overlap rule.
A violation message is a `Copy` definition, never a literal. A count bound
reads the hydrated parent row, and its message can carry that row (`group`),
the `limit` and what the refused change would make (`measured`):

<!-- compile-check -->
```scala
import marcel.i18n.Message

val AppInvariants: InvariantSet =
  Invariants.exhaustive[Schema](
    Invariant.count[Task](_.projectId)
      .where(task => !task.done)
      .atMost((project, _) => project.openTaskLimit)
      .message(violation =>
        Message(
          Copy.projectHasMaximumOpenTasks,
          "project" -> violation.group.name,
          "limit" -> violation.limit,
          "count" -> violation.measured
        )
      ),
    Invariant.row[Task](Copy.dueAfterProjectStart)((task, db) =>
      task.dueAt.forall(due =>
        db.view[Project].find(task.projectId).forall(project => due.isAfter(project.startAt))
      )
    ).dependsOn(_.projectId),
    Invariant.noOverlap[Booking](_.room)
      .where(_.status != BookingStatus.Cancelled)
      .range(_.period),
    Invariant.none[Project],
    Invariant.none[Comment],
    Invariant.none[Membership],
    Invariant.none[Approval],
    Invariant.none[Document],
    Invariant.none[FeedbackEntry],
    Invariant.none[ImportCheckpoint]
  )
```

The writer evaluates these on the post-batch projection inside the
single-writer lock: enforced on every write path (commands, generic
updates, migrations, cron emissions), race-free by construction (two
simultaneous "book the last seat" commands cannot both pass), evaluated
identically in the browser before dispatch, and re-validated against
replayed data at boot. Violations reject the batch with
`OperationError.Conflict` (code `INVARIANT_VIOLATION`) — never re-check
the rule in the handler and never catch the rejection.

`Invariants.exhaustive[Schema]` requires every entity to appear
(`Invariant.none[E]` is the explicit opt-out) — add the entry in the
same edit that adds the entity to `Schema`.

## Where to place reactive logic

Reactive behavior ("when X happens, do Y") can live in two places:

**Inside a command handler (backend — via effect ports).** When the
reaction is deterministic, doesn't need human input, and should work
for any client (web, mobile, direct API):
- "look up a provider catalog when the user searches" — the handler
  calls a read-only `_!` method through its typed port. An LLM completion
  belongs inline only when duplicate calls/cost are acceptable, because a
  handler conflict repeats the call and its cost; otherwise emit an
  `EffectRequested` (and use
  `.awaited(timeout)` if the response waits).
- "send email when order is created" — `CreateOrderHandler` emits an
  `EffectRequested`; an explicit captured/materialized effect handler sends it post-commit (see the
  `tracked-effect` skill).

`handle` returns `Either[OperationError, List[EventDraft]]` synchronously.
External interactions go through **effect ports** declared in
`CommandPorts` / `Ports` (see the `external-effect` skill — trait + `derives Effect`
Live + `_!`-suffixed IO methods + fake-by-extension). Handlers never
call SDKs / HTTP / disk / clock directly; they reach them via the
`ports: CommandPorts` parameter (`ports: Ports` in an async handler) so tests can substitute
fakes — via `appOptions.commandPorts.map(_.copy(...))` in a runtime test (`appOptions` from
`AppStartup.optionsIO(AppMain)`), via `test/AppPorts.scala`'s
`fakes` in a scenario. Blocking inside an `_!` body is fine — the runtime
invokes handlers on threads that may block. For
`Future`-returning libs, `scala.concurrent.Await.result(f, timeout)`
inline inside the port. **Never propagate `Future` / `IO` / `Task`
upward** — the `Effect` macro rejects async return types. If the
handler body throws, the runtime turns it into a `HANDLER_THREW`
rejection and persists nothing. The HTTP response carries the code and a
fixed generic message only — the exception class, message and stack go to
the app log and the incident feed, so debug a throw from those
(`inspect-app-log` skill), never from the browser's network tab. Every public `_!` call is traced
automatically (per-call log line + a record with args/result JSON that the
running app serves to `marcel:admin` holders; it lives on local disk, so a
host that discards the disk loses it on restart). A `_!` body reads its
retry-stable idempotency key from its named write capability
(`using write: NonIdempotentWriteEffect`, then `write.idempotencyKey`); a
command handler holds only `ReadEffect`, which carries none.

**An `EffectHandler` never talks to the outside world except through a
port** — a narrow trait per destination, received as a dependency (a
field of the `ports` registry the handler is handed), never an SDK
client built in the handler body or a global Live singleton. Only
handlers that call out need one; an effect that just writes rows needs
nothing. The reason has teeth: a scenario run substitutes a fake for
every registered port at boot and **refuses to start** naming any port
that has none, so the real handler runs, its DB writes land, and nothing
reaches the network. A destination reached outside the registry escapes
that substitution and really goes out.

**Effect capabilities.** Every public `_!` method declares one capability as
a contextual parameter, chosen by two questions. Does it read or write? A
read is a call whose only purpose is its answer (a GET, a query sent by
POST, an LLM call); every other call writes, a write to a fresh key
included. May the call happen twice? A read may, whatever it costs: `(using
ReadEffect)`. A write that may (an upsert, setting a value): `(using
IdempotentWriteEffect)`. A write that must not repeat (money, messages,
creating provider records): `(using NonIdempotentWriteEffect)`, which runs
only from a tracked effect that guards the call. Commands,
server queries, webhooks and migrations hold only `ReadEffect`: **a command
reads, decides and emits**, and a write the app authors happens only as a
consequence of a committed fact. Event and job handlers hold
`IdempotentWriteEffect`; a tracked effect handler holds
`NonIdempotentWriteEffect`; holding a write also grants a read. A write a
command decides goes in an event whose handler makes it, or in an
`EffectRequested` its tracked effect handler fires; an app user's file is a
declared upload, `StoredFileRef.upload`. Mirror state into another system
from a `LatestJobHandler`, whose port method takes `(using
ConvergentWriteEffect)` (the `scheduling` skill). A tracked effect may cross at most one unsafe
registered-port call per attempt — a second is rejected before it runs,
and the attempt follows the first call's recorded answer under the normal
settlement rules; it parks in `NeedsManualReconciliation` with `MultipleUnsafeCalls`
when the second call made that answer unrecordable.
Registered unsafe methods return `Either[PortFailure[Err], A]`
(compile-enforced; `Err` is the port's closed set of known errors), and the
effect's metadata explicitly chooses
`EffectDeliveryMode.ProviderIdempotent` or `AtMostOnce`. A spec holds
`ReadEffect` so `validate` can read its `clock`; other pure code
(projections, helpers) holds no capability at all;
`TestOnlyEffectCapabilities.given` is allowed only under `test/`.

**Effect payloads capture display facts at request time.** Every fact an
outbound message renders to a human (names, prices, times, codes) rides
in the `EffectRequested` payload, snapshotted when the command commits
(`EffectRequested.captured`); the handler's eligibility check
(`currentGuard`, or `prepare` for materialized effects) re-reads ONLY
liveness/authorization state — is the status still eligible? — never
display facts. If the handler joins back to the aggregate to build the
message body, a later edit rewrites what the customer was told; if no
handler re-checks status, a cancel landing before the attempt still
sends. `EffectRequested.materialized` is only for provider input that is
legitimately current-at-send (a payout goes to the payee's bank account on
file) or derived at execution start. Read the `tracked-effect` skill for the
snapshot/guard split, the handler shapes, and the retry semantics.

The boundary is a compile/publish-time fence, not a JVM sandbox — so
ALWAYS do IO through the supplied `ports` value, invoked
synchronously on the handler thread (never move `ports.port.call_!(...)`
into a `Future`/executor: the attempt guard is thread-local; a port may
await a Future-returning SDK internally). Global Live singletons,
captured SDK clients, and direct HTTP/disk/network calls bypass the
trace and fence and lose every guarantee. Fence details, the `derives
Effect` macro rules, and what the publish-time TASTy check does and
doesn't catch: the `external-effect` skill.

When the user needs a write's result in the same response (checkout →
"declined"), mark the emission with `.awaited(15.seconds)`:
the server holds the HTTP response until that effect reaches terminal
status (per-emission timeouts; unmarked emissions never hold) and merges
the effect handler's events into the response patch.

**Command handlers may run more than once per command.** Handlers
execute outside the global writer lock against a state snapshot; if a
concurrent commit touches what the handler read, the runtime
re-evaluates it against fresh state (bounded, transparent — clients
never see a conflict error). A lookup by id reads that one row, even
when it finds none; any other read of rows (`all`, `where`, `count`,
`latest`, rows by reference) reads every row of the entity; a history
read conflicts with any commit. Every `_!` call made through the supplied
`ports` value runs again in each evaluation, and a discarded
evaluation's calls still happened: that is why a command holds only
`ReadEffect` and makes no write. The command's clock and random draws stay the same
across re-evaluations. After three conflicting evaluations the command
runs once more holding the writer lock, port calls included, so every
app write waits out its port latency; declare `serializationKey` on a
command that calls slow ports and writes a contended entity. The key
orders command evaluations only, not the handlers that make the writes a
command emits: an external read-modify-write (check vendor stock, then
decrement it) is one tracked effect. The worker runs one job at a time
per group, the first reference the request carries, counting `Option` and
`List` reference fields in declaration order: declare the contended
resource before every other reference-bearing field. See the
`external-effect` skill.

**File storage.** A file an app user uploads arrives as a `FileContent`
command field, kind `file-content` in the contract. The handler returns `StoredFileRef.upload(content)`'s `draft`
and stores its `file`, a `StoredFileRef`, on an entity in the same batch. The
framework picks the key and writes the bytes before the batch commits, and
deletes the file once nothing names it. A handler reads a stored file with
`ports.fileStorage.read_!(file)`; the app never writes or deletes one. App and
static assets go through `web/assets/` instead (the `app-assets` skill).

**In the Tyrian frontend (transition in Model/update).** When the
reaction needs human input or is UX-specific:
- "open modal asking for a summary when the last task is checked"
- "highlight in red projects without a task for more than 7 days"
- "scroll to the last message when a new one arrives"

Derive visual conditions from the `TypedDb` supplied to the page view. For a
reaction to the app user's successful command, use `commandConfirmed` to
update the page model and return its `PageEffect`. Page subscriptions emit
`PageMsg` for time-driven local behavior. The shell owns synchronized views;
app code does not intercept its protocol messages or replace its database.

## Inbound webhooks (provider → app)

When an external provider must call INTO the app — Stripe/payment
callbacks, GitHub pushes, Mercado Pago notifications, Resend delivery
events — declare a `WebhookHandler` (skeleton alias `AppWebhook`) and
register it via `override def webhooks = List(...)`. The framework
mounts `POST /webhooks/<name>`, runs the declared `WebhookVerifier`
over the raw bytes BEFORE the handler (pick the provider's scheme from
the catalog: `stripe`, `github`, `meta`, `slack`, `shopify`,
`svix`/`resend`, `mercadoPago`, `hmacSha256`, `secretToken`, `custom`,
`none`), dedupes redeliveries durably by the id you return from
`dedupeKey`, and commits the returned drafts on the same write path
commands use. `Left` = permanent 400 (persisted; provider must not
retry); a throw = transient 500 (nothing persisted; the provider's retry
re-runs the handler). Providers that gate endpoint REGISTRATION on a
challenge handshake declare it in one more line from the
`WebhookChallenge` catalog — `metaHub(verifyTokenSecret)` for
Meta/WhatsApp's unsigned `hub.challenge` GET, `slackUrlVerification` for
Slack's signed echo, `none` (default) for everyone else. The framework
answers the handshake itself (Meta's GET is unsigned, so it is answered
before verification; Slack signs its POST, so that one is verified
first) — it never reaches the handler and never appends to the log. A
wrong Meta verify token is 403, an unbound one 500, and a signed Slack
handshake with no challenge value 400; `/__marcel/schema` reports each webhook's
`handshake`, which tells you what the provider dashboard will do.
Direction matters: OUTBOUND calls the app makes go through
effect ports (`external-effect`/`tracked-effect`); this is only for
calls the provider makes to us. See the `inbound-webhook` skill for the
full pattern and the public-URL shape to hand the user.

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
computed a value the person needs and may see, the refusal carries it.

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
  PatchSchema` ("Edits send per-field patches"). A patch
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

## AppEvents: Event is the default workflow primitive

Producing and consuming app domain events is a core framework primitive
for decoupled in-app workflows: a command records a domain fact
(`GenerateReportRequested(report.id).produced`), and after commit a
registered `DomainEventHandler` reacts — creating/updating entities,
emitting more AppEvents, requesting Effects, or scheduling future
emissions. Crons and delayed emissions (`EventDraft.emitAt`/`emitAfter`)
emit AppEvents too. Use it when the work is domain-level and can happen
after the current transaction commits (report generation, invoice paid,
search reindex, retryable internal workflows). Do NOT use it for
synchronous decisions the user is waiting on in the same command (call a
sync effect port), or to hide validation/permission failures (reject the
command before emitting anything).

Rules that bite if forgotten:

- **Every emitted event needs a subscriber.** An `AppEvent` with no
  handler in `eventHandlers` is rejected at append with
  `APP_EVENT_UNHANDLED` — register the handler in the same change as the
  first `.produced` (checked at enqueue for delayed/cron templates too).
- **The scheduling decision rule:** an instant derived from a row field
  that can move, or an obligation valid only while the row is in a
  status → a **temporal rule** (`temporal-rules` skill). A due handler
  that re-reads the row to check status, or timers re-armed by hand on
  reschedule, is a hand-rolled temporal rule — declare it instead. A
  one-shot instant with no mutable anchor and no status condition →
  `EventDraft.emitAt`/`emitAfter`, scheduled ONCE (or the rare
  `JobRequested.runAt`/`runAfter` when a job handler must execute IO at
  fire time); a recurring sweep
  with no target instant → `Cron`/`AppCron`. A sub-hour cron that
  polls "is it time yet?" for an instant you already know is wrong
  design. Full table + the hand-rolled-rule before/after: the
  `scheduling` skill.
- **Outbound calls unsafe to re-fire** (email, webhook delivery, charges,
  non-idempotent API writes) are `EffectRequested` + a tracked effect
  handler — see `tracked-effect`. Async reads and idempotent writes
  (`IdempotentWriteEffect`) run in an AppEvent handler. Durable background jobs
  (`JobRequested`) are advanced; most app code should prefer AppEvent.
- **Email bodies are ScalaTags `Frag`s, never hand-written HTML** — see
  `email-sender`.
- **Async handlers are capability-bounded.** Event/job/effect handlers
  default to NO system writes — declare the smallest `systemWriteScope`
  (`AsyncWriteScope(...)`); omitting it fails closed. Migrations and
  webhooks that originate async work declare `asyncWriteScope`.

Wire shapes and registration, AppCron vs handler-driven Cron,
EffectRequested/JobRequested modes, async authority in full, and the
idempotency-key catalog: the `app-events` skill.

## Tests: the scenario proves the use case

A use case is proven by a **scenario test** — `MarcelSimulator` runs it
against a real, throwaway, in-process instance of the app: the real
command pipeline, writer, projection, timers, crons and effect worker,
on a clock the test moves. For live query access, cover the denied actor
with `.watchExpecting` as shown in the `tests` skill. Use unit tests for
spec validation, page updates, port helpers and exact live query rule codes.

A scenario lives in a `CatsEffectSuite` under `test/`, here
`test/BookingScenarioSpec.scala`:

<!-- compile-check -->
```scala
import marcel.simulator.*
import munit.CatsEffectSuite

class BookingScenarioSpec extends CatsEffectSuite:

  private val period = DateTimeInterval
    .exclusive(Instant.parse("2026-01-05T18:00:00Z"), Instant.parse("2026-01-06T10:00:00Z"))
    .fold(error => fail(error.code.value), identity)

  private def booking = Scenario
    .of(AppMain, AppPorts.fakes)
    .register("ana@example.com", as = "ana")
    .command(
      "ana",
      CreateBookingCommand(
        "Blue room",
        period,
        guests = PositiveInt.unsafe(2),
        highChairs = NonNegativeInt.unsafe(0)
      ),
      creates = "booking".as[Booking]
    )
    .expect("the room is booked for the requested period")(world =>
      val booked = world.entityFor("booking")
      assertEquals((booked.room, booked.period), ("Blue room", period))
      assertEquals(booked.status, BookingStatus.Confirmed)
    )

  test("booking a free room confirms it for the requested period"):
    booking.run().map(trace => assertEquals(trace.rejections, Nil))
```

Three rules you cannot get wrong:

- **Every port needs a fake.** The simulator replaces every port in
  `CommandPorts` / `Ports` with a fake and REFUSES to boot naming any
  that has none — an effect handler writes to the DB and calls its
  destination in one body, so an unmediated port would really send.
  Bind one per app-declared port in `test/AppPorts.scala`
  (`val fakes = PortFakes.forApp(AppMain.ports).withPort[MyPort](new FakeMyPort)`,
  never annotated) in the same edit that adds the port, and read
  it back through `world.ports.<field>` —
  never through a fake the test holds, which is a different instance from
  the one the run used. `Clock`, `Random`, `EmailSender` and `FileStorage`
  already have simulator-shipped fakes, and binding a `Clock` is
  refused: the simulator owns time, which moves with `.advance`.
- **A scenario asserts WHAT was requested and OF WHOM**: that the effect
  executed (`trace.requestedEffects`, `trace.producedEvents`,
  `trace.createdRefs[E]`), the rows an `.expect` reads, and — through
  `world.ports.<field>`, the fake the run itself called — the recipients,
  the counts and the order of what went out. The `Trace` carries no
  transport capture of its own; the fake's record is where a send is read.
- **What a message SAYS, and how the port fails, are unit tests** — body
  copy, formatting, and the port's own failure branches belong in a direct
  test of the handler or of the port, not in a scenario.

Full DSL, the assertion surface, the fragment/`pipe` compile errors and
the per-layer checklist: the `tests` skill. It is called "the simulator"
/ `MarcelSimulator`.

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

## Library documentation (Context7)

Use the Context7 MCP server whenever you have any doubt about API, syntax,
or behavior of Tyrian, Scala 3, Scala.js, or Scala CLI. When it is not among
your tools, read the library's own documentation site instead. **Tyrian in
particular: always check — your training data is outdated and the API changes
between versions.**

- **`query-docs`** — the one you usually want.
  - `libraryId` (string, required): e.g. `/websites/tyrian_indigoengine_io`.
  - `query` (string, required): a specific question, not a keyword. Good:
    `"HtmlAttributes — list of attributes including draggable, title, disabled"`.
    Bad: `"attributes"`, `"hooks"`.
- **`resolve-library-id`** — only when you don't have a `/org/project`
  ID yet. Skip it for the libraries below; their IDs are pre-resolved.

Pre-resolved IDs:

| Library | libraryId |
|---|---|
| Tyrian (Scala.js frontend) | `/websites/tyrian_indigoengine_io` |
| Scala 3 | `/scala/scala3` |
| Scala Docs (official site) | `/scala/docs.scala-lang` |
| Scala.js | `/scala-js/scala-js-website` |
| Scala CLI | `/virtuslab/scala-cli` |

**Forbidden workarounds.** Do NOT use `javap`, `jar tf`, `scaladoc -d`,
or grepping Coursier's cache to discover Tyrian/Scala APIs. Read the
documentation first. Introspection is fine only for libraries Context7
doesn't cover (e.g. Playwright Java).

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

The skills below describe **what to edit in `app-contract.json`** for each
kind of change (Phase 1 proposal) and **what code to write in Phase 2**
to satisfy the spec. The `app-contract` skill itself documents the spec
file's strict v13 AppContract primitives, mechanism checklist, and the CLI
validator's cross-reference checks.
