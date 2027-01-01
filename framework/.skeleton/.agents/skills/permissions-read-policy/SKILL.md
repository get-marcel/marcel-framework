---
name: "permissions-read-policy"
description: "Use when adding or changing permissions, visibility, ownership, roles, private data, command access, row-level read or write rules, or anything phrased as who can see/run/edit/delete something. Covers shared AccessRule/AuthContext, command `access`, ReadPolicy rules, WriteRules/@ownedBy row mutability, UI authorization hints, and tests."
---

# Permissions, read policy and write policy

Use this skill whenever a feature depends on **who the current user is** or on
**which rows a user may see or act on**. In Marcel, visibility and command
authorization must be declared in shared code so the JVM server and Scala.js UI
use the same rules.

`references/access-rules.md`, beside this file, holds the full rules: choosing
each read, write and command rule, `@ownedBy`, scopes, who may join, and how the
contract's access maps to code. Read it before adding an entity or a command.

## Mental model

- `actor: Option[User]` is the logged-in user, resolved by the framework.
- `AuthContext` is app-owned precomputed authorization facts for that actor
  (for example: profile, role, organization ids, project ids).
- `AccessRule[S, AuthContext, Target, P]` is the shared predicate primitive;
  `P` is the proof a passing rule hands the handler (`User` for logged-in
  rules, `Unit` for public ones). Commands spell it through the skeleton
  aliases `Authed[X]` and `Public[X]`.
- `ReadRule[S, AuthContext, Entity]` is a row visibility rule.
- `ReadPolicy[S]` builds the `AuthContext` and lists exhaustive row rules.
- `WriteRules[S, AuthContext]` is the write-side mirror: one rule per entity
  declaring who may create/update/delete its rows, enforced by the writer
  below all handler code — the command's events, cascade-expanded
  children, and scheduled (delayed/cron) drafts, authorized against the
  scheduling actor at enqueue time. Async work (event, job and effect
  handlers) an actor started is row-gated by these rules against that actor;
  system-started async work is bounded by its `AsyncWriteScope` instead
  (`app-events` skill, "Async authority"). Scope grants are rejected on every
  async path.
- `@ownedBy("ownerId")` marks an entity's owner field as framework-managed:
  stamped from the actor on create (server + optimistic client), excluded from
  input shapes, immutable through updates.

Never rely on frontend-only checks. The UI hint is for UX; the server always
authorizes commands, filters reads, and gates rows on write again.

## Files

```text
shared/Access.scala      app AuthContext + AccessRule helpers + ReadPolicy + AppWritePolicy
shared/Commands.scala    each CommandSpec declares `access`
jvm/AppMain.scala        AppMain exposes `readPolicy` and `writePolicy`
js/pages/...             forms use shell-provided actor/authContext/db where needed
test/...                 command authorization + read visibility + write-rule tests
```

## Implementation order

1. Identify the permission facts the app needs.
   - Simple login-only: use `Unit` as `AuthContext`.
   - Ownership/roles/org membership: build a small case class or collection in
     `shared/Access.scala`.
   - If you need custom user data, model it as app entities such as
     `UserProfile`; do not add fields to framework `User`.

2. Keep reusable access rules in `shared/Access.scala`, next to the app's
   scope catalog (`marcel app scaffold` adds a case per contract role). The
   skeleton already ships `sameActor` for rows that belong to one user; add
   a rule only when no existing one says it.

<!-- compile-check-skip: a member of the skeleton's object AppAccess, which the fixture declares -->
```scala
// inside `object AppAccess`, shared/Access.scala
import Copy.given

enum AppScope extends MarcelScope derives ScopeRegistry:
  case ManageProjects, ManageMembers
```

3. Every `CommandSpec` must declare `access`.

<!-- compile-check -->
```scala
import AppAccess.AppScope
import marcel.effects.Clock

case class ProjectName(name: String) extends PatchShape[Project] derives PatchSchema

case class RenameProjectCommand(project: Patch[ProjectName]) derives MarcelCodec

object RenameProjectCommand extends Authed[RenameProjectCommand]:
  def access = AccessRule.requireScope(AppScope.ManageProjects) // contract access: scoped
  override def onConflict = OnConflict.LastWins
  def validate(args: RenameProjectCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: RenameProjectCommand, db: Db) = List(EventDraft.updateEntity(args.project))
```

4. Declare `ReadPolicy` exhaustively. Here the app's `AppAccess.AuthContext`
   also carries the actor's `orgIds`.

<!-- compile-check-skip: ReadRules.exhaustive must cover every entity of the app's own Schema -->
```scala
object AppReadPolicy extends ReadPolicy[Schema]:
  type AuthContext = AppAccess.AuthContext

  def buildAuthContext(actor: Option[User])(using db: Db): AuthContext =
    AppAccess.buildAuthContext(actor)

  def rules: ReadRules[Schema, AuthContext] =
    ReadRules.exhaustive[Schema, AuthContext](
      ReadRuleEntry.of(ReadRule.hidden[Schema, AuthContext, PrivateThing]),
      ReadRuleEntry.of(ReadRule.public[Schema, AuthContext, PublicThing]),
      ReadRuleEntry.of(ReadRule.sameUser[Schema, AuthContext, Note](_.ownerId)),
      // Cross-row visibility goes through ReadPredicate combinators — the
      // invalidation edges are DERIVED, you never declare them:
      ReadRuleEntry.of(
        ReadPredicate.viaRef[Schema, AuthContext, Task, Project](_.projectId)(
          ReadPredicate.where(project => !project.archived)
        )
      ),
      ReadRuleEntry.of(
        ReadPredicate.auth[Schema, AuthContext, Project]((project, auth) =>
          auth.orgIds.contains(project.orgId)
        )
      )
    )
```

`ReadRuleEntry.of` is overloaded, so it cannot pass its types down: give a
standalone `ReadPredicate` its `[Schema, AuthContext, Row]` (plus the target for
`viaRef`), as above.

Rules for choosing the predicate (NEVER write a visibility rule as a raw
`ctx.db`-reading lambda — live WS connections would silently keep stale rows):

- row-local condition: `ReadPredicate.where(_.published)`; it takes the filters
  `query-db` lists, and for any other row test use
  `ReadPredicate.auth((row, _) => ...)`. A value from outside the row is read
  once, when the rule is built. Never read the clock in a read rule: no commit
  marks the moment and open pages keep the row. Have a temporal rule write the
  change to the row (`temporal-rules` skill);
- viewer facts (role, org membership): precompute them in `AuthContext`, read
  with `ReadPredicate.auth((row, auth) => ...)` — this includes reverse joins
  ("a Membership row links the actor to this row");
- the row's visibility depends on a row it POINTS AT: `ReadPredicate.viaRef
  (_.refField)(innerPredicate)` (or `viaRefOptional`); nested
  `viaRef` handles task -> project -> org chains;
- combine with `.and` / `.or`; presets `always`/`never`/`authenticated`/
  `sameUser(_.ownerId)`/`requireScope(...)` cover the simple cases.

If a rule truly cannot be expressed, `ReadRule.unsafeOpaque(invalidation =
Invalidation.byRef(_.projectId), dependsOnAuthContext = true)((row, ctx) => ...)
` accepts arbitrary logic — but you must declare every cross-row read in
`invalidation` (or assert `Invalidation.selfRowOnly`), and the entry is flagged
UNSAFE OPAQUE in the boot visibility report. Treat it as a smell.

After a framework upgrade, if a read rule reads the clock, or a row that should
have disappeared stays on an open page until it is reloaded, follow
`UPGRADING-TIMED-READ-RULES.md` beside this skill.

Every app boot logs an effective-visibility report (one line per entity,
also on `/__marcel/schema` as `visibility`) — read it after changing rules and check
it says what you meant.

5. Declare the write policy exhaustively, right below the read policy.

<!-- compile-check-skip: WriteRules.exhaustive must cover every entity of the app's own Schema -->
```scala
val AppWritePolicy: WriteRules[Schema, AppAccess.AuthContext] =
  WriteRules.exhaustive[Schema, AppAccess.AuthContext](
    WriteRule.ownedBy[Task],                      // per-user rows: pairs with @ownedBy("ownerId")
    WriteRule.authenticated[Comment],             // genuinely collaborative rows
    WriteRule.public[FeedbackEntry],              // anonymous writes — loud on purpose
    WriteRule.frameworkOnly[ImportCheckpoint],
    WriteRule.requireScope[Project](AppScope.ManageProjects.permission),
    WriteRule.assignedTo[Approval](_.approverId), // row's responsible user (mutable domain field)
    WriteRule.of[Schema, AppAccess.AuthContext, Document](
      AppAccess.sameActor[Document](_.ownerId)
        .or(AccessRule.requireScope[Schema, Document](AppScope.ManageProjects))
    ),
  )
```

Choosing the rule:
- Rows belong to the user who creates them ("my tasks")? Add
  `@ownedBy("ownerId")` on the entity (required `RefTo[User]` field, no
  `ownerId` on `New<Entity>` — the framework stamps it) + `WriteRule.ownedBy`.
- The responsible user is PICKED by someone (assignee/approver)? That's domain
  data: plain `RefTo[User]` field carried in args + `WriteRule.assignedTo`.
- Update and delete differ from create? `WriteRule.perVerb(create = ...,
  update = ..., delete = ...)`.
- A rule no built-in says (owner or a manager, org membership)?
  `WriteRule.of(...)` over the same `shared/Access.scala` helpers the read
  rules and commands use.
- Only migrations, jobs and event handlers write it, never a command (an
  import checkpoint)? `WriteRule.frameworkOnly`.
- Cross-user admin mutation? Per command:
  `override def overridesWritePolicy = true` + a strict `access` scope rule.
- Granting scopes? A `ScopeGrantingHandler` with an explicit `grantable`
  budget, plus `.userScopesGrantedBy(AccessRule.requireScope(...))` on the
  policy — without it every scope grant is rejected.

6. `jvm/AppMain.scala` already wires both: the skeleton's `readPolicy` and
   `writePolicy` overrides point at `AppReadPolicy` and `AppWritePolicy`.

## Writer enforcement semantics

How the writer applies `WriteRules` — relevant when reasoning about edge cases:

- Enforcement runs after cascade expansion, inside the single-writer lock,
  below all handler code. A command handler that forgets its ownership check
  no longer ships an IDOR: the batch is rejected (`NOT_OWNER` /
  `WRITE_FORBIDDEN`) and persisted as `CommandRejected`.
- Update/delete are authorized against the **pre-state** row (what the row IS,
  not what the patch would make it); creates against the candidate row.
- Cascaded child deletes are checked against the **root actor** — deleting a
  parent cannot launder privileges over child rows the actor couldn't touch
  directly.
- Scheduled (delayed/cron) drafts are authorized against the **scheduling
  actor at enqueue time** — a `DelayedEmission`-wrapped delete of someone
  else's row is rejected when the command runs. Scheduled updates/deletes must
  target rows that exist at scheduling time
  (`SCHEDULED_WRITE_TARGET_MISSING`), and scope grants cannot be scheduled at
  all.
- `WriteRules.exhaustive` is a compile-time exhaustiveness check: adding an
  entity to `Schema` without deciding who may mutate it does not build.

`@ownedBy` specifics beyond the basics:

- The owner field is immutable through updates (`OWNER_FIELD_IMMUTABLE`);
  reassignment needs a migration or an `overridesWritePolicy` admin command.
- Anonymous actors cannot create owned rows (nothing to stamp → rejected).
  For anonymously-creatable entities, skip `@ownedBy` and use
  `WriteRule.authenticated`/`public` instead.
- The preview from `Task.create(...)` carries a placeholder owner
  (`Created.PlaceholderOwnerId`) — in the handler, read the `actor`
  parameter, not `created.entity.ownerId`.
- Async work an actor started stamps that actor. Migrations, seeds and
  system-started async work (no actor) supply the owner explicitly via a
  raw draft:
  `EventDraft.EntityCreated(EntityName("task"), encodeAsMap(...) + ("ownerId" -> ref.asJson))`.
- A granting handler's budget is enforced: minting a scope outside its
  declared `grantable` set fails with `SCOPE_BUDGET_EXCEEDED`.

## Rules of thumb

- Default closed: if unsure, use `ReadRule.hidden` or `AccessRule.deny`.
- Prefer one reusable `AccessRule` for read, write and command paths. This
  keeps "can see" and "can act on" from drifting — `ReadRule.sameUser(_.ownerId)`
  on an entity whose write rule is merely `authenticated` means rows you cannot
  SEE remain destructible; with `@ownedBy` + `WriteRule.ownedBy` declare both
  from the same field. A command whose `access` is such a helper declares
  custom access in its contract (`references/access-rules.md`, "Command access").
- Handler-level ownership checks are optional extra UX (better messages); the
  write rule is the enforcement. Don't skip declaring the rule because the
  handler "already checks".
- Do not show framework/system entities in app UI; the framework hides them from
  read policies anyway.
- Row-level visibility is not field-level redaction. If one field is private,
  split it into a different entity with its own read rule.
- If a visible row references a hidden row, either make the referenced row
  visible too or render the reference as unavailable. Add a test for the chosen
  behavior.

## Tests

Add focused tests for:

- **a scenario asserting every read rule in BOTH directions** — this is the one
  that catches "publicly visible and should not be". In `.expect(...)`,
  `world.viewedBy(actor)` reads the app through its own read routes with that
  actor's session, so this policy is what filters the answer. A viewer seeing
  nothing proves nothing unless the omniscient `world` confirms the row is
  there. The full example is below; the machinery is in the `tests` skill;
- command denied before handler runs (`CommandRejected`, handler call count `0`);
- command allowed with the expected actor/auth facts;
- `GET /__marcel/db` or `ReadPolicy.visibleDb` hides denied rows;
- `patchForCommit` upserts/deletes rows when relationship-dependent
  visibility changes;
- UI command forms show authorization errors when the shell can know them;
- cross-user write rejected at the writer (`NOT_OWNER`): user B invokes the
  update/delete command against user A's row and the batch is rejected even
  though the handler does no ownership check;
- create as user A persists `ownerId = A` (the stamp) on the `EntityCreated`.

The both-directions scenario in full:

<!-- compile-check -->
```scala
// test/InvoiceVisibilitySpec.scala
package app

import marcel.simulator.*
import munit.CatsEffectSuite

import java.time.Instant

class InvoiceVisibilitySpec extends CatsEffectSuite:

  private def invoiceOwnership = Scenario
    .of(AppMain, AppPorts.fakes)
    .startingAt(Instant.parse("2026-01-01T09:00:00Z"))
    .register("cliente@example.com", as = "cliente")
    .register("outro@example.com", as = "outro")
    .command("cliente", IssueInvoiceCommand(total = 4200), creates = "invoice".as[Invoice])
    .expect("an invoice is its own customer's business")(world =>
      assertEquals(world.entityFor("invoice").total, 4200)        // the app holds it
      assert(world.viewedBy("cliente").canSee("invoice"))         // the customer reads it
      assert(!world.viewedBy("outro").canSee("invoice"))          // another customer does not
      assertEquals(world.viewedBy(Anonymous).db.invoices.all, Nil) // not the web
    )

  test("an invoice is readable by its customer and nobody else"):
    invoiceOwnership.run().map { trace =>
      assertEquals(trace.rejections, Nil)
    }
```
