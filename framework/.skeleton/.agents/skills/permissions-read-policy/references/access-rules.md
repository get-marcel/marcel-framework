# App authorization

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

The examples in this file share one running app: an organization's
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

## Read policy: every entity, exhaustively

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

## Write policy: who may mutate each entity's rows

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

## Per-user ownership: `@ownedBy`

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

## Coarse permissions: scopes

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

## Public creation; authenticated changes

Use `AccessRule.public` deliberately for no-login operations such as creating a
booking, submitting a contact request, or registering. A public operation does
not establish ownership of the row it creates. Reading or changing an existing
customer record requires an authenticated actor and the corresponding
`authenticated`, `sameUser`, scope, or custom access rule. For appointment
changes, the customer contacts the business and authenticated staff performs
the mutation.

## Command access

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
optimistic too. A rename is an edit, so it takes a patch (`edit-patches`
skill).

<!-- compile-check -->
```scala
case class ProjectName(name: String) extends PatchShape[Project] derives PatchSchema

case class RenameProjectCommand(project: Patch[ProjectName]) derives MarcelCodec

object RenameProjectCommand extends Authed[RenameProjectCommand]:
  def access =
    AppAccess.memberOfProject[RenameProjectCommand](_.project.ref)
  override def onConflict = OnConflict.LastWins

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
