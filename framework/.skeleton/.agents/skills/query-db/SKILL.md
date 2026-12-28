---
name: "query-db"
description: "Use when implementing a handler that needs to read entity data — covers `db.<entity>.all`, `find`, `findByRef`, `where`, `findOrReject`, `requireExists`, `.resolve` extensions for navigating refs, forward + back-ref accessors on entities, sorting, the type-driven `db.view[A]` escape hatch, and the underlying `RawDb`. Reference for the `TypedDb[Schema]` API exposed inside handlers."
---

# query-db — Reference: querying the `Db`

> **Where do these calls live?** This skill is the **API surface** of
> the typed `Db` (`.all`, `.find`, `.where`, `.resolve`, back-refs,
> sorting). For **where to put non-trivial queries** — one file per
> DDD root aggregate under `shared/repositories/<Root>Repository.scala`, with `object
> <Root>Repository.method(using db: Db)` helpers — see the `db-aggregates`
> skill. Use the two together: `db-aggregates` decides the file
> layout, `query-db` is the cheat-sheet for the `db.X.where(...)` API
> the helpers call into.

Inside a handler, `db: Db` is `TypedDb[Schema]` and arrives as a
contextual parameter: `def handle(args, actor, ports: CommandPorts)(using
db: Db)`. That gives `db` two faces in the body — a regular `val` for
`db.checklists.find` calls AND an implicit instance for `.resolve`,
back-ref accessors, AND every `<Root>Repository.method(...)` call (because
Repository helpers also take `(using db: Db)`). The `ports: CommandPorts`
parameter is the effect registry; see `external-effect`. The shape of
`handle` is fixed by the `Handler[A, P]` base class in `jvm/Handlers.scala`.

Each Schema entity is exposed as a label-typed view: `db.employees`,
`db.projects`, `db.<entity>`. `User` is a framework system entity outside
`Schema`: read it with `db.view[User]`. Each view has these methods:

- `db.employees.all: List[Employee]` — every instance, decoded. Sorted
  ascending by `createdAt` (oldest first), with the entity's `id.value`
  as tiebreaker.
- `db.employees.find(ref: RefTo[Employee]): Option[Employee]` — typed
  lookup. Cross-entity ref mismatch is a compile error.
- `db.employees.findByRef(ref: Ref): Option[Employee]` — for cases
  where the ref came in untyped (URL path, JSON arg).
- `db.employees.where(filter): List[Employee]` — see "What a filter can say"
  below.
- `db.employees.count: Int` / `db.employees.count(filter)`
- `db.employees.findOrReject(ref, code)` — `Either[OperationError, Employee]`,
  with the framework's own generated sentence.
- `db.employees.findOrReject(ref, code, reason: Copy.x)` — same, with the
  sentence a person reads. `reason` is a definition from `shared/Copy.scala`;
  when it carries an argument use `findOrRejectWith(ref, code, Message(Copy.x, …))`.
- `db.employees.findByRefOrReject(ref, code[, reason])` — same for
  untyped `Ref`.
- `db.employees.findOrReject(ref, err: OperationError)` — overload that
  takes a caller-supplied `OperationError` (use when the canned
  `Reference(code, reason)` shape isn't enough).
- `db.employees.requireExists(ref, err: OperationError)` — existence
  check that returns `Either[OperationError, Unit]`. Cleaner than
  `findOrReject(...).void` when the handler only needs to assert the
  ref points at something.
- `db.employees.firstOrReject(code, reason: Copy.x)(filter)` — first match or
  `Either[OperationError, Employee]`; `reason` is a definition too.
- `db.employees.entityDef` — escape hatch for the underlying schema
  metadata.

## What a filter can say

Filters are written in a query DSL built on kyo-sql, a Scala library that turns
typed queries into SQL. In `where`, `count(filter)`,
`firstOrReject(code, reason)(filter)` and `ReadPredicate.where(filter)`, the
`item` of `item => ...` is not a `ChecklistItem`: it is the entity's columns.
You need no kyo-sql import. The filters below are all there is, and they read
like Scala:

- `==` and `!=` on a field stored as one value: text, number, Boolean, date,
  instant, ref, enum of plain cases or framework primitive such as `Email`;
- a Boolean field by itself: `_.isActive`;
- `<`, `<=`, `>`, `>=` on numbers; `isBefore` and `isAfter` on instants and
  dates;
- `startsWith`, `endsWith`, `contains`, `isEmpty` and `nonEmpty` on text, with
  case and accents told apart;
- `isEmpty`, `isDefined`, `nonEmpty`, `contains`, `exists` and `forall` on an
  `Option` field;
- `_.id.in(ids)`, for any collection or `Option` of values;
- `.value` of a framework primitive, `_.price.value > 0`, and `.millis` of a
  duration;
- `&&`, `||` and `!`.

Almost anything else is a compile error. What to write instead:

| Does not compile | Write |
| --- | --- |
| `id == _.ownerId` | `_.ownerId == id`: the field comes first |
| `ids.contains(_.id)` | `_.id.in(ids)` |
| `_.ownerId == id`, for an `Option` field | `_.ownerId.contains(id)` |
| `item => showAll \|\| item.isDone` | `if showAll then db.checklistItems.all else db.checklistItems.where(_.isDone)` |
| `db.checklistItems.where(isOpen)`, with `def isOpen(item: ChecklistItem)` | `val isOpen: RowFilter[ChecklistItem] = !_.isDone`, with `import marcel.read.RowFilter` |
| a method of the entity, `toLowerCase`, arithmetic, two fields compared, a list or nested case class | `db.checklistItems.all.filter(...)`, which decodes every row; in a read rule, `ReadPredicate.auth((row, _) => ...)` |

Every query is a method of its aggregate's Repository, which handlers, live
queries and pages all call (`db-aggregates` skill):

<!-- compile-check -->
```scala
// shared/repositories/ExpenseRepository.scala
import marcel.read.RowFilter

/** Root aggregate: Expense. The approver is a User, an independent root. */
object ExpenseRepository:
  private val isOpen: RowFilter[Expense] =
    _.status.in(List(ExpenseStatus.Draft, ExpenseStatus.Submitted))

  def open(using db: Db): List[Expense] = db.expenses.where(isOpen)

  def openWithoutApprover(using db: Db): List[Expense] =
    db.expenses.where(expense => isOpen(expense) && expense.approverId.isEmpty)

  def awaiting(approverId: RefTo[User], since: Instant)(using db: Db): List[Expense] =
    db.expenses.where(expense =>
      expense.approverId.contains(approverId) &&
        expense.status == ExpenseStatus.Submitted && expense.createdAt.isAfter(since)
    )

  def costingAtLeast(minimum: MoneyCents["USD"])(using db: Db): List[Expense] =
    db.expenses.where(_.amountCents.value >= minimum.value)

  /** Ignores case, which a filter cannot, so it tests the rows in memory. */
  def titledLike(search: String)(using db: Db): List[Expense] =
    db.expenses.all.filter(_.title.toLowerCase.contains(search.toLowerCase))
```

On the server the rows are in SQLite: `where` runs as SQL and returns only the
matching rows, while `.all.filter(...)` reads and decodes the whole entity. In
a test the filter cannot express, narrow with `where` first and filter what it
returns.

The lambda runs once to build the query, not once for every row, so three
mistakes compile:

- **A field handed to other Scala code.** `s"${item.title}!"` and
  `if ids.contains(item.id) then ...` throw "uses a field as a plain value" when
  the filter is written. Write `item.id.in(ids)`, or test the row in memory.
- **A named field handed to a collection.** `contains` or `indexOf` of a list,
  given a field that also has a name, can select the wrong rows with no error:
  `checklist.note.exists(note => if notes.contains(note) then ... else ...)`.
  Write `note.in(notes)`.
- **A value that changes,** such as a clock or a `var`. `where`, `count` and
  `firstOrReject` read it once for each call; `ReadPredicate.where` reads it
  once, when the rule is built.

The `.where` of an `Invariant` is not a query: it takes any test of the row.

## Lookup absence versus domain outcomes

`find(ref)` and `findOrReject` model a direct identity lookup: absence means
that specific ref does not resolve. `firstOrReject` is appropriate only when
every non-match has the same domain meaning by construction.

If selecting or filtering candidates can fail for distinct business reasons,
do not use these APIs to collapse those cases. Follow the always-on domain
outcomes rule: return a domain result type and map it to `OperationError` at
the command boundary.

## Resolving refs with `.resolve`

Every `RefTo[X]` field has a 1-line resolver method (mandatory by lint;
see the create-entity skill). Inside handler code you can also call
`.resolve` directly on the typed id; both return the same row:

<!-- compile-check -->
```scala
def checklistOf(itemId: RefTo[ChecklistItem])(using db: Db): Option[Checklist] =
  val maybeItem: Option[ChecklistItem] = db.checklistItems.find(itemId)
  val viaResolve: Option[Checklist] = maybeItem.flatMap(_.checklistId.resolve)
  val viaAccessor: Option[Checklist] = maybeItem.flatMap(_.checklist)
  viaAccessor.orElse(viaResolve)
```

`.resolve` works in three shapes — same name, return matches the input:

| Input                    | `.resolve` returns |
|--------------------------|--------------------|
| `RefTo[X]`               | `Option[X]`        |
| `Option[RefTo[X]]`       | `Option[X]`        |
| `List[RefTo[X]]`         | `List[X]`          |

Dangling refs (the target entity was deleted, or a malformed instance
fails to decode) yield `None`/`Nil` — no exception, but
`QueryDiagnostics.report` fires so the technical detail is visible in
logs.

## Back-ref accessors (parent → children)

Whenever an entity `S` has a `RefTo[T]` field, the targeted entity `T`
must declare a back-ref method. The framework lints the existence (via
`Schema.entitiesOf`), the user writes the body. The accessor takes the schema
label (`checklistItems: ChecklistItem` in `Schema` gives `checklistItems`):

<!-- compile-check -->
```scala
case class Checklist(
    id: RefTo[Checklist],
    createdAt: Instant,
    updatedAt: Instant,
    title: String,
    completedAt: Option[Instant]
) extends Entity[Checklist] derives MarcelCodec, MarcelEntity:
  def checklistItems(using db: Db): List[ChecklistItem] =
    db.checklistItems.referencing(_.checklistId, this.id)

object Checklist extends MarcelEntityCompanion[Checklist]
```

Inside a handler. `Copy.couldNotFindChecklist` is a `copy(...)` definition in
`shared/Copy.scala`: the reason a person reads is a definition, never a literal.
Omit it to keep the framework's own generated sentence.

<!-- compile-check -->
```scala
def itemsOf(checklistId: RefTo[Checklist])(using
    db: Db
): Either[OperationError, List[ChecklistItem]] =
  db.checklists
    .findOrReject(checklistId, "CHECKLIST_NOT_FOUND", Copy.couldNotFindChecklist)
    .map(_.checklistItems)
```

**Body convention**: `db.<label>.referencing(_.fkId, this.id)` — it reads
only the rows that point at `this.id`, through the field's index. Same
result and ordering as the equivalent `where(_.fkId == this.id)` /
`where(_.fkId.contains(this.id))`; the
ref-field selector is lifted to the field name at compile time and
type-checked against the target ref. The lint just enforces the method
exists and has the right name.
Prefer the schema-label form (`db.checklistItems`) over `db.view[X]`
in back-ref bodies — `view[X]` is the type-driven escape hatch for
when no schema label is in scope (generic helpers, tests).

Type-driven access (works without label-resolution macro, useful when
you have an `EntityDef[A]` in scope but not the schema label):

- `db.view[Employee]: EntityView[Employee]` — same API as `db.employees`,
  resolved via `EntityDef[Employee]` (auto-summoned from the
  `derives MarcelEntity` on the case class).

Escape hatch:

- `db.rawDb: RawDb` — the underlying `Map[EntityName, Map[Ref, EntityInstance]]`.
  Use only in framework-level glue.

**Decoded entity carries every field you declared** — `id`, `createdAt`,
`updatedAt` are populated by the projection from the event envelope.
There is no `Entity[A]` wrapper anymore: `db.employees.all.head.id`,
`.createdAt`, `.updatedAt` work as direct case-class field access.

**Default order**: `db.<entity>.all` and `.where` sort ascending by
`createdAt`, with `id.value` as tiebreaker. Oldest first, newest last —
what users expect for todo lists, feeds, comments. This default exists
because the underlying storage is a `HashMap`, whose iteration order is
unstable across mutations (e.g., when the optimistic overlay swaps a
`local:<reqId>:0` ref for the real UUIDv7 ref the server returns) — without
a stable order, every add would flicker.

**To override**, sort explicitly on the result, in the Repository method:

<!-- compile-check -->
```scala
/** Root aggregate: Report. */
object ReportRepository:
  def newestFirst(using db: Db): List[Report] =
    db.reports.all.sortBy(_.createdAt)(using Ordering[Instant].reverse)

  def alphabetical(using db: Db): List[Report] =
    db.reports.all.sortBy(_.title)

  def pendingAlphabetical(using db: Db): List[Report] =
    db.reports.where(_.generatedAt.isEmpty).sortBy(_.title)
```
