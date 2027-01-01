---
name: "edit-patches"
description: "Use when a command saves what a person edited on an existing row, when deciding between create, edit and create-or-update, or when two people may edit the same row. Covers Patch, PatchShape, onConflict (Reject or LastWins) and the patch argument in the contract."
---

# edit-patches: an edit sends only what changed

Creating a row and editing one are different intents, so they are different
commands. A create carries the whole value and rejects if the row already
exists. An edit names the row by its ref and carries a patch, so it can
never bring back a deleted row or overwrite a field nobody changed.

By itself, a create finds an existing row only by ref: for one row per email
or per person, declare `@uniqueKeys` (`unique-keys`).

A single create-or-update command means "this is now the whole value,
whatever was there before". Use it only when that is the intent: an RSVP, a
preference, an import. Never use it to edit part of a row.

A command that saves what a person edited on an existing row takes a
`Patch` of a `PatchShape`: the entity fields that screen edits, named for
what the person sees (`TaskDetails`, `ProjectName`), never for the verb
(`EditTask`); one shape name is one case class, so reusing it for other
fields fails with `PATCH_SHAPE_NAME_COLLISION`. The patch carries only the
fields the person changed. A field it leaves out keeps its latest stored
value, so two people editing different fields of one row both land, even
from an offline browser. When both edit the same field, the command's
`onConflict` decides.

<!-- compile-check -->
```scala
case class TaskDetails(title: NonEmptyString, dueAt: Option[Instant])
    extends PatchShape[Task] derives PatchSchema

case class EditTaskCommand(task: Patch[TaskDetails], shouldNotifyProject: Boolean)
    derives MarcelCodec

object EditTaskCommand extends Authed[EditTaskCommand]:
  def access = AccessRule.authenticated[Schema, EditTaskCommand]
  override def onConflict = OnConflict.Reject(Copy.taskChanged)
  def validate(args: EditTaskCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: EditTaskCommand, db: Db) =
    List(EventDraft.updateEntity(args.task))
```

A command with a `Patch` argument declares `onConflict`, or it does not
compile. It answers one question: this person changed the limit from 500 to
800, but meanwhile someone else made it 600. What happens?

- `OnConflict.Reject(Copy.x)` stores nothing. Choose it when overwriting would
  lose a decision another person made: an amount, a limit, a date, a price, a
  text several people write. The copy says what happened in the app's words
  ("Someone else changed this budget. Check the current value and save
  again."). The framework does the rest: it shows that message, marks each
  field that changed with its current value, keeps what the person typed, and
  takes a second save as their confirmation. The page adds nothing beyond
  `FormUi.fieldErrorsPath` for each field, except for a reference or a JSON
  field: there the framework only says that the value changed, and the page
  names the current one from `form.conflictOf(field)`.
- `OnConflict.LastWins` stores the edit over the newer value. Choose it when
  only one person edits the row, or the latest answer is the right one: a
  preference, a personal note, a display name.

Only a field both people changed, to different values, is a conflict.

`Reject` compares the stored value with the one the person saw. A form bound
with `bind(db)` records it. Anywhere else, such as a button on a row or a
test, build the patch from the row on screen:
`Patch.fromRow[TaskDetails](task).set(_.dueAt, None)`. `Patch.of(taskId)` does
not know what was seen, so `Reject` refuses it with `UNVERIFIABLE_EDIT`. It
refuses an edit of a row the person's read rule hides with `FORBIDDEN`. Hold a
`Patch` in a case class or a standard collection such as `List`: the compiler
refuses one inside any other container.

Prove a `Reject` with a scenario of two people editing one field: the `tests`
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
