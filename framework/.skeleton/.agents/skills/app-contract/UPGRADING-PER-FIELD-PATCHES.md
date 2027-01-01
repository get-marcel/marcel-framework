# Per-field patches in framework 118.0.0

An edit of an existing row can now send a `Patch`: only the fields the person
changed, so an edit no longer writes back fields someone else changed
meanwhile.

## The upgrade

Done when `marcel build` passes. Edit commands and their contract entries stay
as they are: a command that takes a reference and the values it writes onto
that row remains valid.

The compiler reports what changed. `form.values` is now `edits`, which holds
only what was set on the form, keyed by draft key (an interval's two ends are
separate keys); a page that read a field's shown value reads
`form.valueOf(field)`, or `form.parse` for the typed command. `touched` is
gone (use `edits.keySet`), a `FormHandle`'s `initialValues` is now
`defaults`, and `EventDraft.updateEntity[E](id, EPatch(...))` with its
`EPatch` class becomes
`EventDraft.updateEntity(Patch.of[Shape](id).set(_.field, v).clear(_.other))`.

## Migrating an edit command

Migrate an edit command in the next change to it or its page. Find
edit commands by reading handlers: an edit command takes a reference to a row
and writes its arguments back onto that row (`_.copy(title = args.newTitle)`).

1. **Give it a `patch` argument.** In `.studio/app-contract.json`, replace the
   reference and the arguments the handler writes back with one argument, at
   the reference's position:

   ```json
   { "name": "task", "label": "Task", "type": { "kind": "patch", "entity": "task", "shape": "TaskDetails", "fields": ["title", "description"] }, "required": true }
   ```

   List exactly the fields those arguments wrote, and name the shape for what
   the edit screen shows. Keep the command's other arguments, such as a
   checkbox. Where the command's `owner` access names the reference argument,
   name the patch argument. Then run `marcel app scaffold`.

2. **Declare the shape and take it in the command.** Each shape field
   repeats the entity field with its type, and the hint writes the patch:

   <!-- compile-check-skip: a sketch over the app's own Task entity -->
   ```scala
   case class TaskDetails(title: NonEmptyString, description: Option[String])
       extends PatchShape[Task] derives PatchSchema

   case class EditTaskCommand(task: Patch[TaskDetails], shouldNotify: Boolean)
       derives MarcelCodec

   object EditTaskCommand extends Authed[EditTaskCommand]:
     override def whenDataChangedSinceSeen(conflict: Conflict[EditTaskCommand]) =
       Reject(Copy.taskChanged)
     def optimisticHint(args: EditTaskCommand, db: Db) =
       List(EventDraft.updateEntity(args.task))
   ```

   `whenDataChangedSinceSeen` says what happens when someone else changed the
   same field meanwhile (`APP-CODER-AGENTS.md`, "Edits send per-field patches").

   A handler or access rule that read `args.taskId` reads `args.task.ref`.
   `args.task.get(_.title)` is the edit alone: `None` when the person left
   the field untouched, `Some(None)` when they cleared an optional one. Code
   that needs the value the row will hold (a rule across fields, a
   notification's text) overlays the patch on the row:
   `args.task.get(_.title).getOrElse(task.title)`, which keeps a clear.
   Replace a `_.copy(...)` of the written-back fields with
   `EventDraft.updateEntity(args.task)`.

   A delta, an argument the handler adds to the stored value (`quantity` in
   `AddStockCommand`), keeps its arithmetic: the handler reads the delta from
   the patch, `args.item.get(_.quantity)`, and writes the sum itself.

   An argument typed stricter than its entity field (`newTitle:
   NonEmptyString` for a stored `title: String`) keeps that rule: the shape
   field takes the entity's type, and `validate` rejects an empty
   `args.task.get(_.title)`. Keep the existing rejection tests.

3. **Bind each edit page to its row.** Build the form with
   `EditTaskCommand.form.editing(_.task, taskId)` and read it through
   `bind(db)` in `view` and `update`, handling `SliceOne.Found`, `Pending`
   and `Absent`. Delete the seeding of the form from the row
   (`setValue`/`setDraft`), and any re-seeding after a save in
   `commandConfirmed`. Address the shape's fields with
   `FormPath.within[EditTaskCommand](_.task)(_.title)` and the `*Path`
   controls. A select on the form keeps the row's current value among its
   choices. Pattern: `frontend-tyrian`, "Edit forms".

Verify that editing one field of a row and saving changes only that field,
and that an edit form shows a change saved elsewhere in its untouched fields.
