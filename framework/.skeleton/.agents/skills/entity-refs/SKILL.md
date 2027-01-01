---
name: "entity-refs"
description: "Use when an entity points at another one, when adding a RefTo field, or when deciding what happens to children on delete. Covers ref naming, forward and back-ref accessors, many-to-many, and @onDelete (Cascade, Restrict, Nullify)."
---

# entity-refs: references and deletes

## Refs are bidirectional (mandatory convention)

Every `RefTo[X]` field (or `Option[RefTo[X]]`) follows a strict naming
+ accessor convention. The framework **lints**, doesn't auto-generate —
the agent writes one-line resolvers; the compiler enforces consistency.

**Naming.** Storage field ends in `Id` (singular) or `Ids` (list, when
list-refs are supported), as `Task.projectId` and `Task.ownerId`; an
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
`Task`.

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
canonical ownership link (`@ownedBy` + `ownerId: RefTo[User]`, `permissions-read-policy` skill).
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
