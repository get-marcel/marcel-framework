---
name: "entity-history"
description: "Use when the app shows who changed what and when, a change log, an audit trail, or previous values of a record. Covers db.<entity>.history, HistoryEntry, EntityChange, and why rules never read history."
---

# entity-history: who changed what, and when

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
