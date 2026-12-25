---
name: "tempids"
description: "Use when a single command needs to create a PARENT entity plus one or more CHILD entities that reference it in the same atomic batch (e.g. 'create a project with a first task', 'register a user and their first workspace'). Covers `RefTo.temp[E]()`, the `Pending`/`Resolved` `RefTarget` sealed type, how the runtime substitutes a real UUIDv7 before persistence, and how `New<Entity>` shapes widen ref fields to `RefTarget[E]`."
---

# tempids — Creating parent + child in one atomic batch

When a single command creates a parent entity AND one or more children
that reference it, the child needs the parent's id — but `id: RefTo[Self]`
is minted by the runtime, so at draft-construction time the parent's ref
doesn't exist yet. The framework solves this with **tempids**:

<!-- compile-check -->
```scala
def projectWithFirstMilestone(name: String): List[EventDraft] =
  val parentRef = RefTo.temp[Project]()
  val Created(_, projectDraft) = EventDraft.createEntity[Project](
    NewProject(name = name),
    refOverride = Some(parentRef)
  )
  val Created(_, milestoneDraft) = EventDraft.createEntity[Milestone](
    NewMilestone(title = "Kickoff", projectId = Some(parentRef))
  )
  List(projectDraft, milestoneDraft)
```

`RefTo.temp[E]()` returns a `RefTarget[E]` — a sealed type that carries
either a real ref (`Resolved`) or a tempid (`Pending`). Pass the same
value into the parent's `refOverride` AND any child draft's ref field;
the runtime substitutes a real UUIDv7 (server-side) or `local:` ref
(optimistic preview) before persistence. Both events end up linked.

**Shortcut: implicit tempid via `Created.entity.id`.** When you call
`EventDraft.createEntity[A](value)` (or `A.create(value)` via the
companion shortcut) WITHOUT a `refOverride`, the macro mints an internal
tempid and threads it through `Created.entity.id` AND the draft's
`refOverride`. Pass `Created.entity.id` to a sibling draft's ref field
in the same batch and substitution links them just like the explicit
`RefTo.temp[E]()` pattern above:

<!-- compile-check -->
```scala
def projectWithFirstSprint(name: String): List[EventDraft] =
  val Created(project, projectDraft) = Project.create(NewProject(name = name))
  val Created(_, sprintDraft) =
    Sprint.create(NewSprint(projectId = project.id, status = SprintStatus.Planned))
  List(projectDraft, sprintDraft)
```

Use `Created.entity.id` when the child's input shape takes a plain
`RefTo[E]` (`NewSprint.projectId` above). Use the explicit
`RefTo.temp[E]()` when it takes `RefTarget[E]` or `Option[RefTarget[E]]`
(`NewMilestone.projectId`, optional because a milestone may have no
project).

**Input shape**: a `New<X>` ref field that takes an explicit tempid uses
`Option[RefTarget[E]]` (or `RefTarget[E]`) instead of `Option[RefTo[E]]`. The persisted entity's
field stays `Option[RefTo[E]]` — tempids are an internal protocol, never
materialized in the db. The `createEntity` macro accepts this divergence
as the only relaxation of "input shape fields == entity data fields".

`RefTo` field naming follows the framework convention: every ref field
ends in `Id` (singular), and the entity declares a one-line resolved
accessor with the same name minus the suffix (required by lint; see the
create-entity skill).

<!-- compile-check -->
```scala
// Entity (persisted): always resolved
case class Milestone(
    id: RefTo[Milestone],
    createdAt: Instant,
    updatedAt: Instant,
    title: String,
    projectId: Option[RefTo[Project]]
) extends Entity[Milestone] derives MarcelCodec, MarcelEntity:
  def project(using db: Db): Option[Project] = projectId.resolve

object Milestone extends MarcelEntityCompanion[Milestone]

// Input shape: ref field widens to RefTarget so the handler can pass
// either an existing Project ref or a tempid for one being created
// in the same batch. Same `Id` suffix.
case class NewMilestone(title: String, projectId: Option[RefTarget[Project]])
    derives MarcelCodec
```

**Tempids in scheduled work (DelayedEmission / CronScheduled).** Both
just work; the semantics differ in one direction:

- A draft inside a **delayed emission** resolves like any other batch
  member — fires once, references stay linked.
- A **cron** stores its drafts as a template re-emitted on every fire.
  A tempid referencing a row created by the SCHEDULING batch is resolved
  into the template once, at scheduling time — every fire references
  that same row. A tempid the template itself mints (a create the cron
  performs each run) is reminted fresh on every execution — a daily
  cron creating a report gets a new report id each day, with any
  same-template child links preserved per fire.

<!-- compile-check -->
```scala
import scala.concurrent.duration.DurationInt

// "create the subscription, then send a digest about it every day"
def subscribeToDailyDigest(email: Email): List[EventDraft] =
  val Created(subscription, subscriptionDraft) =
    DigestSubscription.create(NewDigestSubscription(email))
  List(
    subscriptionDraft,
    // subscription.id resolves to the real row on every fire
    Cron.every(1.day)(SendDigestRequested(subscription.id).produced)
  )
```

**NEVER** mint a UUID by hand (`java.util.UUID.randomUUID()`) — that's
UUIDv4, not the UUIDv7 the framework uses everywhere else, and it
bypasses the tempid linkage. **NEVER** add a string-key field parallel
to `id` to fake a foreign key — `id` IS the key, and `RefTo.temp[E]()`
is the idiomatic way to forward-reference an unminted entity.
