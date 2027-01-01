---
name: "edit-patches"
description: "Use when a command saves what a person edited on an existing row, when deciding between create, edit and create-or-update, or when two people may edit the same row. Covers Patch, PatchShape, whenDataChangedSinceSeen (Reject or Overwrite) and the patch argument in the contract."
---

# edit-patches: an edit sends only what changed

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

The answer covers the whole command. Read `conflict` to decide per field or to
write a richer message, and nothing else: the framework may also ask without a
save in conflict, to learn whether the answer is always `Overwrite`.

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
is `Changed`, `Created` (every change is in a row the person did not see, such as
one that appeared after the form opened) or `Removed` (no field changed, but the
row was deleted; found through the entity's `@uniqueKeys`).

Only a field both people changed, to different values, is a conflict. A field
the person left as they saw it takes the newer value. If the command refuses
that value, or the rows it writes hold different ones, the field becomes a
conflict like any other.

A form knows what the person saw: one bound with `bind(db)` for a `Patch`, any
command form for plain arguments. For plain arguments the framework compares
only an argument named like the entity field it writes, so keep the names
equal. A command sent without a form, by a button or a job, overwrites.

On the page, who chose the value decides the call. `setValue` and `setDraft` say
"this is the stored value". What the person types goes through `FormUi`, `setInput`
or the other observation methods, and what they pick, with any control, through
`form.chooseValue(_.field, picked)`: a radio group, a combobox, a checkbox, a
switch, a calendar day, a button. A pick applied with `setValue` overwrites what
someone else changed before it.

After a framework upgrade, if a page applies what a person picks with `setValue` or
`setDraft`, which still compiles, follow `UPGRADING-CHOSEN-VALUES.md` beside this
skill.

For a `Patch` outside a form, such as a button on a row or a test, build it
from the row on screen:
`Patch.fromRow[TaskDetails](task).set(_.dueAt, None)`. `Patch.of(taskId)` does
not know what was seen, so `Reject` refuses it with `UNVERIFIABLE_EDIT`. It
refuses an edit of a row the person's read rule hides with `FORBIDDEN`. Hold a
`Patch` in a case class or a standard collection such as `List`: the compiler
refuses one inside any other container.

Prove a `Reject` of a `Patch` with a scenario of two people editing one field:
the `tests` skill, "An edit through a `Patch`".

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
