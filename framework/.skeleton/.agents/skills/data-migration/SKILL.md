---
name: "data-migration"
description: "Use when an evolution needs ANY of: emitting new events touching multiple entities at boot ('create a default Workspace and point every existing Project at it', 'attach legacy comments to a real Post'), or reshaping the stored Json for an entity (add/remove/rename/transform a field). Both facets — `run` for data emission, `schemaEvolutions` for shape changes — live on a single `Migration` object; either can be empty. Runs ONCE per name at boot via the `MigrationRecord` system entity (idempotent, framework-enforced)."
---

# data-migration — Unified Migration (data + schema)

Before emitting drafts for a real domain operation, call the same
`jvm/services/<Root>Service` method used by commands, jobs and event handlers. A migration does not
run `CommandSpec.validate`; registered writer constraints are the non-bypassable floor and reject
the whole migration batch. Direct drafts are reserved for mechanical backfills that do not
reimplement an aggregate operation, and trusted account/admission changes described below.

## When to use

The `Migration` trait covers everything that evolves an app's domain
model. It carries TWO independent facets, both optional:

- **`schemaEvolutions`** — lazy on-read reshape applied during projection
  (add a field with a default, remove one, rename, transform a value's
  type). Cheap: never writes events, just rewrites the `Map[String, Json]`
  for stored rows when they're projected. Use for "the case class
  changed — apply this reshape to existing rows on the way out of the
  log."
- **`run`** — one-shot boot-time emission of `List[EventDraft]`. Reads
  the whole `Db`, emits events in a single atomic batch. Use for
  "materialize a new entity from existing data", "backfill a required
  ref by reading another entity", "atomic cross-entity rewire via
  tempids".

Either can be empty. A pure rename → only `schemaEvolutions`. A pure
backfill of one new global Workspace → only `run`. A migration that
adds a required `workspaceId` field AND creates the default workspace
all the existing rows should point at → both.

## Where it touches

```
jvm/<MigrationName>Migration.scala   NEW: object extending Migration[Schema]
jvm/AppMain.scala                    register: override val migrations = List(...)
shared/Entities.scala                if the case class shape is changing
shared/Commands.scala                if validation tightens after a backfill
js/pages/...                         if the UI no longer needs legacy fallbacks
test/<MigrationName>Spec.scala       NEW: pure spec via `Migrations.runAllPure`
```

## Mental model

- **Runs once per `name`.** First boot after the migration ships, the
  framework checks `MigrationRecord.all.map(_.name)`; if your name is
  not there, it runs (applies the marker + any emitted events from
  `run`). Subsequent boots skip. Schema-only migrations write only the
  marker — the marker alone records "this version bump was observed."
- **Order across the app is lex by `name`.** The framework re-sorts
  `AppMain.migrations` by name before running. Declaration order in
  the list is irrelevant. `name` is derived as `s"$date" + "_" + slug`
  (so `2026-05-11_attach_comments_to_post`); lex sort == chronological sort.
- **Atomic single batch.** The events `run` returns plus a marker
  (`MigrationRecord` create, LAST in the batch) get one `txn` and one
  `fsync`. Marker last so a crash mid-write leaves no marker → next
  boot retries.
- **`run` receives `TypedDb[Schema]`, `Clock`, `Random` and the
  `ReadEffect` capability via `using`.** Read freely through
  `db.<label>` and the `<Root>Repository` helpers. The full signature is
  `def run(using db: TypedDb[Schema], clock: Clock, random: Random, cap:
  ReadEffect): List[EventDraft]` — list all four even when you only use `db` (it's an `override`; the
  contextual params you don't touch are harmless). `ReadEffect` lets `run`
  read, never write: a crash before the marker re-runs it. An `AppEvent`
  or `EffectRequested` among the returned drafts must be listed in the
  migration's `asyncWriteScope`, which defaults to none: otherwise boot
  fails with "exceeded its async write scope" (`app-events`, "Async
  authority").
- **`schemaEvolutions` apply at projection.** Versioning is derived:
  an entity with 3 evolutions registered is at v4 (1 + count). Events
  stamped at older versions get migrated through the evolution chain
  on every read. Log is NEVER rewritten.
- **Reads are allowed in `run`.** You may call HTTP / read a secret / etc.
  Replay determinism still holds because subsequent boots read the
  emitted events from the log, never re-executing the IO.
- **Tempids are intra-batch only.** `RefTo.temp[Post]()` linked
  inside one migration is fine. To reference an entity created by an
  earlier migration in the SAME boot, look it up in the `db` you
  receive — it's already projected.

## Account and admission changes

Trusted boot-time migrations may directly create, update or delete
`AppMembership` and `AccessApplication` with their existing typed constructors.
They may create or update `User` and JVM-only `UserCredential`, and grant or
revoke scopes with `scopeGrant`. Use the `users-and-auth` headless examples
for a complete new account: User, Active ID-linked membership, matching login
credentials, and any explicitly requested roles in one atomic batch. Create
the User before records referencing it. Provider shells need no credential.

Migrations have full authority, so ordinary people-command authorization,
role budgets and last-manager rules do not apply. Structural writer checks
still reject the complete batch and its marker on invalid identities,
missing references or non-unique records. Cross-record checks see the completed
batch. Linked identities cannot be reassigned. Membership determines admission
when present; application history determines standing only without a membership.
`BuilderBootstrap` remains framework-owned and admission writes cannot be
delayed or scheduled.

For a shipped incomplete seed, add a NEW repair migration that targets known
User and access-record IDs. Keep the applied migration unchanged. Email can
change, so never use it as the durable repair key. Choose explicitly whether
to restore admission, alter roles or replace credentials for a pre-existing
account. Do not make a seed retry an upsert or restoration. The migration
marker skips later boots after removal or block. Users without membership
remain valid, including declined and blocked applicants.

## Reading the clock (and randomness) in a migration

A migration **may** read the wall clock and draw random bits — `run`
receives `clock: Clock` and `random: Random` for exactly this. Use the
injected ports, never `Instant.now()` / `new SecureRandom()` directly:

<!-- compile-check -->
```scala
/** Seeds three sample orders from the last week so a demo app looks alive. */
object SeedDemoOrders extends Migration[Schema]:
  val date = LocalDate.of(2026, 5, 9)
  val slug = "seed_demo_orders"

  override def run(using
      db: Db,
      clock: Clock,
      random: Random,
      cap: ReadEffect
  ): List[EventDraft] =
    val now = clock.now_!()
    List(1L, 3L, 6L).map { daysAgo =>
      val reference = random.nextUuid_!().toString.take(8)
      DemoOrder.create(NewDemoOrder(now.minus(Duration.ofDays(daysAgo)), reference)).draft
    }
```

Why this is safe (and not a replay-determinism violation): `run`
executes **once**, at boot, **outside** replay. The `Instant` it reads
is frozen into the events it emits; every subsequent boot reads those
events back from the log and never re-runs `run`. So the value is
captured once and stays stable forever — the same guarantee a handler
gets from `ports.clock`.

**Dates relative to boot in a demo/seed migration are intended, not a
smell.** Seeding "3 sample orders created over the last week" by
computing `clock.now_!().minus(...)` is a legitimate, desirable use —
it makes a freshly-instantiated demo app look alive. Don't apologize
for it in a comment and don't hardcode a fixed literal date to dodge
the clock; read the injected `clock`.

Both `clock.now_!()` and `random.next*_!()` require exactly the
`ReadEffect` capability the migration already holds — no extra
wiring. Tests pin them deterministically by passing `FrozenClock` /
`SeededRandom` to `Migrations.runAllPure` (see Tests below), so a
clock-reading migration still has reproducible specs.

Note the injected `clock`/`random` are the framework's `SystemClock` /
`SecureRandomPort` at boot — NOT whatever you wired into your app's
`CommandPorts`. That's deliberate: migrations run once at boot, before
any request, and want the real wall clock; a custom app clock only
applies to handlers. Determinism for specs comes from the `runAllPure`
override, not from `CommandPorts`.

## Hard rules (framework-enforced)

1. **Never edit, rename or delete a migration that has already
   shipped.** The boot integrity check compares
   `MigrationRecord.all.map(_.name)` against
   `AppMain.migrations.map(_.name)`; if any recorded name is missing
   from the declared list, boot crashes loud with a message naming
   the migration. To "fix" a shipped migration, write a NEW one with
   a new `name`.
2. **Declare `date: LocalDate` and `slug: String` on the Migration
   object.** `name` is derived as `s"$date" + "_" + slug`. The date is
   typed (`LocalDate.of(2026, 5, 11)`) so invalid dates fail at
   construction. Slugs should be lowercase snake_case identifiers (any
   string is accepted technically; convention matches the rest of the
   codebase).
3. **Don't iterate millions of rows.** Migrations block boot, and a
   host fails an app that does not become healthy in time. Keep the work proportional to the change.
4. **Write `run` to be re-runnable.** Crash mid-write strands
   half-applied state with no marker (the next boot will retry).
   Defensive `run`: filter `db` for rows that still need the change,
   never emit blindly.
5. **Trust the marker — don't redundantly defend in `run`.** The
   framework's idempotency check (skip if `MigrationRecord.all`
   contains `name`) already guarantees `run` is called at most once
   per name across boots. Do NOT add `if alreadyCreatedThread`-style
   defense on top of it — that's dead code that confuses readers. The
   only legit guard in `run` is "do I have rows to act on?" (e.g.
   `if orphans.isEmpty then Nil`), because on a fresh log the migration
   is a no-op by design.
6. **Lead with a docstring on the `Migration` object.** A 2–3 line
   `/** ... */` explaining the SHAPE CHANGE in domain terms (not just
   the steps) — why the field is being added/required, what stable
   refs mean, what app behaviour stops working without this. Future-
   you reads this in 3 months without context; the body alone is not
   enough.

## Schema evolution builder

Inside `schemaEvolutions`, build per-entity evolution chains with
`evolutionFor[E]` and the typed step methods. Each step is a macro
that checks the case class's CURRENT shape — typos and type mismatches
fail at compile time:

<!-- compile-check -->
```scala
object ReshapeEmployee extends Migration[Schema]:
  val date = LocalDate.of(2026, 5, 13)
  val slug = "reshape_employee"

  override val schemaEvolutions: List[SchemaEvolution] = List(
    evolutionFor[Employee]
      .addField("email", "not-informed@example.com")
      .renameField("fullName", "displayName")
      .transformField[Seniority]("level", _.ordinal)
      .removeField("legacyMode")
      .build
  )
```

Compile errors you'll see if you slip up:
- `addField` on a field that doesn't exist → lists available fields.
- `addField` default whose type isn't a subtype of the field's type.
- `removeField` on a field still present on the case class.
- `renameField` where `from` is still there or `to` is missing.
- `transformField` whose lambda returns the wrong type.
- `Migration.stableRef("...")` with a slot that isn't a kebab-case
  string literal, or repeated within the same migration.

Choose each step by what must happen to the stored values. A rename is always
`renameField`: a `removeField` and an `addField` in its place lose every value.

The steps also differ in what the first boot of the release costs. It applies
`addField` and `removeField` to the stored rows. With `renameField`,
`transformField` or `custom` it reads the app's whole history again, which takes
longer the more data there is. After a `transformField` or `custom`, so does each
later release that changes the entity.

Rows hold only the fields that the case class declares. To use the value of a
field you are taking off it, read it in a `custom` step, or keep the field until
`run` has used it: `db.rawDb` no longer has it.

For reshapes the typed methods can't express (collapsing two fields,
splitting one, conditional logic on the row's content), use the
untyped escape hatch, a function from the stored row to the rewritten one:

<!-- compile-check -->
```scala
val collapseEmployeeName: SchemaEvolution =
  evolutionFor[Employee]
    .custom { data =>
      val parts = List("firstName", "lastName").flatMap(data.get(_).flatMap(_.asString))
      (data -- List("firstName", "lastName"))
        .updated("displayName", Json.fromString(parts.mkString(" ")))
    }
    .build
```

### Pattern: folding two fields into an interval

A start field and an end field become one interval field (`startAt` and
`endAt` into `period: DateTimeInterval`) through a `custom` step. Fold an
existing pair only when the user agrees to it, never on your own:

- **Ask first.** The fold runs on every stored event, and an update event
  carries only the fields whose value changed. A past edit that moved only
  the start or only the end reaches the fold with one endpoint, so after
  the release that row shows its span from before the edit. Older handlers
  are not in the code, so you cannot rule this out. Before writing the
  fold, say this to the user in plain words and write it only when
  they accept.
- **An optional end does not fold.** A row created without an end has
  nothing to fold, keeps no `period`, and stops decoding. A span that could
  be open is a start plus a lifecycle mark recorded later (`checkedOutAt`),
  not an interval.

Rows written before had nothing keeping the end after the start, and a
row whose interval fails its own check no longer decodes: boot refuses
the release. So the fold REPAIRS each pair
instead of copying it. Build the value with the interval's own
constructor and store it with its own encoder, never a hand-written
`{start, end}`:

<!-- compile-check -->
```scala
import io.circe.syntax.*

val foldRoomBookingPeriod: SchemaEvolution =
  evolutionFor[RoomBooking]
    .custom { data =>
      def instantAt(field: String): Option[Instant] =
        data.get(field).flatMap(_.as[Long].toOption).map(Instant.ofEpochMilli)
      val usualLength = PositiveDuration.ofMinutes(60).toOption
      val repaired =
        for
          startAt <- instantAt("startAt")
          endAt <- instantAt("endAt")
          period <- DateTimeInterval
            .exclusive(startAt, endAt)
            .orElse(DateTimeInterval.exclusive(endAt, startAt))
            .toOption
            .orElse(usualLength.map(DateTimeInterval.starting(startAt, _)))
        yield period
      repaired.fold(data)(period =>
        (data -- List("startAt", "endAt")).updated("period", period.asJson)
      )
    }
    .build
```

- Choose the repair with the domain and say it in your reply: a reversed
  pair swaps; an empty one takes the domain's usual length (one slot, one
  night). For `DateInterval`, `MonthInterval` and `TimeOfDayInterval` use their
  own constructors the same way.
- Match the field type and constructor to what the old end meant, or every
  folded row shifts by a day. A check-in/check-out pair folds into a
  `DateInterval.Exclusive` with `DateInterval.Exclusive.of(checkIn, checkOut)`:
  the check-out day is not a night. A first/last-day pair whose last day counts
  (a vacation) folds into a `DateInterval.Inclusive` with
  `DateInterval.Inclusive.of(first, last)`.
- A start with no end field, gaining an end the person will enter, folds
  from `startAt` alone: each old row takes the domain's usual length
  (`DateTimeInterval.starting(startAt, usual)` with `usual: PositiveDuration`).
  Ask the user for that length first. When the end follows from a set
  length, add a captured `PositiveDuration` field instead; the start stays
  and nothing folds.
- Boot also checks the invariants, so repaired spans must keep
  them: a swapped or lengthened span that now overlaps another under
  `noOverlap` fails the release too.

### Pattern: `stableRef` as the bridge between `schemaEvolutions` and `run`

The hardest mixed-migration case is "old rows need to point at an
entity that this same migration is creating". Example: `Comment` gains a
required `postId: RefTo[Post]`; comments written before posts existed
have no post; the migration must create a default post AND make every
old comment point at it.

You can't use `RefTo.temp[X]()` in `addField`'s default — tempid
substitution runs only on `EventDraft`s emitted by `run`, never on
schema evolutions. The default in `addField` is frozen at compile
time (the macro encodes it once into the registered
`SchemaEvolutionStep.AddField(name, Json)`).

The pattern: declare a `stableRef[E](slot)` as a `val` at the top of
the Migration object, use it as the evolution default, and force the
`run`-created entity to be born at that exact ref via
`refOverride = Some(RefTarget.Resolved(thatRef))`. The template below
applies it.

How `stableRef` works:
- `slot` is a kebab-case literal you choose (e.g. `"earlier-comments"`).
  Each `stableRef("...")` call within the same migration MUST use a
  distinct slot — the framework crashes at boot if you repeat a slot
  string. Slot literals are macro-validated at compile time.
- The resulting `RefTo[E]` is a real UUIDv7 (passes `UUID.fromString`,
  lex-sorts with runtime-minted refs), derived deterministically from
  `(date, name, slot)`. Same on every boot, so the addField default and
  the run's refOverride always agree.
- Need more than one bridge ref? Add more `val`s with different slots:
  `val workspace = stableRef[Workspace]("default-workspace")`.

On read: the `addField` evolution writes `postId = <uuid>` into every
old comment's projected Json. The `run` creates the Post at that exact
ref. Both writes land in the same atomic batch alongside the marker, so
a partial-success crash leaves no marker and the migration retries
cleanly. On every subsequent boot the evolution still fires on old
rows; the run is skipped (marker present), but the post exists in the
log so refs resolve.

When `RefTo.temp` IS appropriate: pure intra-`run` cross-references
(parent + N children in the same batch, neither's ref needs to be
known to `addField`). For that, see the `tempids` skill.

## Template — full mixed migration

The canonical case: `Comment` gains a required `postId: RefTo[Post]`.
Every existing comment must end up pointing at a post; the migration
creates that post and the schema evolution defaults the field on read.

<!-- compile-check -->
```scala
//> using target.platform jvm

package app

import marcel.core.*
import marcel.evolution.*
import marcel.effects.{Clock, ReadEffect, Random}
import java.time.LocalDate

/** Comments now belong to a post. Comments written before posts existed
  * have no postId; this migration creates an "Earlier comments" post and
  * defaults every legacy comment's postId to it.
  *
  * Both halves are needed:
  *   - the schema evolution (lazy, every read) defaults the field on rows
  *     stored without it;
  *   - the run (once, at boot) creates the post at the same stable ref the
  *     evolution defaults to, so the legacy refs actually resolve.
  */
object AttachCommentsToPost extends Migration[Schema]:
  val date = LocalDate.of(2026, 5, 11)
  val slug = "attach_comments_to_post"

  val earlierComments = stableRef[Post]("earlier-comments")

  override val schemaEvolutions: List[SchemaEvolution] = List(
    evolutionFor[Comment].addField("postId", earlierComments).build
  )

  override def run(using
      db: Db,
      clock: Clock,
      random: Random,
      cap: ReadEffect
  ): List[EventDraft] =
    if db.comments.all.isEmpty then Nil
    else
      List(
        EventDraft
          .createEntity[Post](
            NewPost(title = "Earlier comments"),
            refOverride = Some(RefTarget.Resolved(earlierComments))
          )
          .draft
      )
```

Register in `jvm/AppMain.scala`:

<!-- compile-check-skip: an AppMain member, which compiles only inside the AppMain object -->
```scala
override val migrations: List[Migration[Schema]] =
  List(AttachCommentsToPost)
```

That's the only wiring — the same field carries both schema and data
migrations.

## Tests

Use the pure helper — no real disk, no Runtime ceremony. Seed the legacy
rows as projection reads them, run `Migrations.runAllPure`, and assert what
the migration made: here, every legacy ref resolves to the created post.
Feeding the resulting `RawDb` back in proves the second boot skips:

<!-- compile-check -->
```scala
import marcel.testkit.*
import marcel.evolution.MigrationRecord
import munit.CatsEffectSuite

class AttachCommentsToPostSpec extends CatsEffectSuite:
  private val defs: Map[EntityName, EntityDef[?]] =
    (Schema.entitiesOf[Schema] :+ MarcelEntity.of[MigrationRecord])
      .map(entity => entity.name -> entity)
      .toMap

  private val legacyComment = row(
    Comment(RefTo("c1"), Instant.EPOCH, Instant.EPOCH, postId = AttachCommentsToPost.earlierComments, body = "Hi")
  )
  private val legacyDb: RawDb =
    Map(legacyComment.entity -> Map(legacyComment.ref -> legacyComment.instance))

  test("legacy comments resolve to the created post, and the next boot skips"):
    Migrations.runAllPure(legacyDb, defs, List(AttachCommentsToPost)).flatMap {
      case (afterFirstBoot, _) =>
        val db = TypedDb.detached[Schema](afterFirstBoot).assertConsistent()
        assertEquals(db.expectRow(AttachCommentsToPost.earlierComments).title, "Earlier comments")
        Migrations.runAllPure(afterFirstBoot, defs, List(AttachCommentsToPost)).map {
          case (_, secondBootEvents) => assertEquals(secondBootEvents, Nil)
        }
    }
```

If the migration reads the clock or randomness, pin them so the seed is
deterministic — `runAllPure` takes `clock` / `random` params:

<!-- compile-check -->
```scala
import marcel.effects.{FrozenClock, SeededRandom}
import marcel.evolution.MigrationRecord
import munit.CatsEffectSuite

class SeedDemoOrdersSpec extends CatsEffectSuite:
  private val defs: Map[EntityName, EntityDef[?]] =
    (Schema.entitiesOf[Schema] :+ MarcelEntity.of[MigrationRecord])
      .map(entity => entity.name -> entity)
      .toMap

  test("seeds orders placed 1, 3 and 6 days before the boot time"):
    val bootTime = Instant.parse("2026-05-09T12:00:00Z")
    Migrations
      .runAllPure(
        Map.empty,
        defs,
        List(SeedDemoOrders),
        clock = FrozenClock.at(bootTime),
        random = SeededRandom.seeded(42L)
      )
      .map { case (after, _) =>
        assertEquals(
          TypedDb.detached[Schema](after).demoOrders.all.map(_.placedAt).toSet,
          Set(1L, 3L, 6L).map(days => bootTime.minus(Duration.ofDays(days)))
        )
      }
```

After a framework upgrade, if a migration reads `RawDb`, or its spec fails because
raw rows gained `null` fields or lost undeclared ones, follow
`UPGRADING-NULL-FIELDS.md` beside this skill.

## Verification

```bash
marcel build     # spec passes
```

End-to-end smoke (after the app is rebuilt):
1. With legacy rows in the log, boot once: the server log shows
   `migration done name=… events=N duration=Mms`.
2. Restart: the log shows `migration skip name=… already-applied`. No
   new events.
3. Any command that emits an event on `MigrationRecord` is rejected with
   `SYSTEM_ENTITY_NOT_WRITABLE`.

## Don'ts

- **Don't put `MigrationRecord` in your `Schema`.** It's
  framework-injected; declaring it again is redundant and the runtime
  dedupes.
- **Don't try to "manually" mark a migration applied** by emitting a
  `MigrationRecord` from a handler. The writer rejects with
  `SYSTEM_ENTITY_NOT_WRITABLE`. The event log is append-only and
  framework-owned; a migration that must stop doing work gets a guard on
  the rows it acts on.
- **Don't delete a shipped migration to "redo" it cleanly.** The boot
  integrity check will crash with a clear pointer to the missing name.
  Write a new migration with a new name instead.
