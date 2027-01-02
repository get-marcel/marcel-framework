---
name: "frontend-tyrian"
description: "Use when creating or editing the Scala.js Tyrian frontend (`js/App.scala` and `js/pages/XxxPage.scala`) — pages, forms, edit forms bound to a row, lists, navigation, page-as-sum-type architecture, PageEffect typed shell communication, lift extensions, controlled and typed number/date/money/time inputs, HTML5 constraints layered on top of CommandSpec.validate, per-field error highlighting, and Tyrian 0.14 pitfalls (no disabled := Boolean, form+onSubmit, ZERO hand-written JavaScript)."
---

# frontend-tyrian (reference)

Tyrian patterns and pitfalls used by the other skills. **Not a
standalone workflow.** Toolchain versions are owned by the framework's
project directives; app code must not pin or override them.

> **Every literal below that a person reads stands for a `shared/Copy.scala` definition.**
> The snippets spell literals to keep the pattern in view. Read the `i18n` skill once
> before writing a page: it owns how real code renders copy, enum labels and values.

The skeleton's `js/App.scala`, `js/AppRoutes.scala` and
`js/pages/HomePage.scala` show the canonical shape: `Page` enum (every
case declares its auth tier), `PageMsg` enum, the route table,
`viewPublic`/`viewAuthed` + `updatePublic`/`updateAuthed` dispatch,
per-page Model/Msg/init/update/view, `MarcelTyrianApp` shell trait.
**Read those files** instead of re-deriving the architecture — they are heavily
commented and current. This skill covers what is NOT in the skeleton:
the inviolable rules, lift idiom, and the pitfalls.

Beside this file, `references/` has one document per subject. Open the one you need,
each in its own command, since a long output is cut:

- `page-access.md`: the page model, the auth tier of each page and the logout rule;
- `navigation.md`: pages, routes, links, public, static and framework pages;
- `form-controls.md`: text, numbers, dates, money, files and selects;
- `subscriptions.md`: timers, countdowns and state that survives navigation;
- `library-docs.md`: where to check a Tyrian, Scala or Scala.js API.

A page file imports `marcel.page.*` (handles, `Link`, `PageEffect`),
`marcel.ui.*`, `tyrian.*` and `tyrian.Html.*`, plus each framework subpackage it
names: `marcel.core.*`, `marcel.entity.*`, `marcel.values.*`, `marcel.forms.*`
(`FormSchema`, `FormPath`), `marcel.policy.*` (`Viewer`, page tiers) and
`marcel.routes.*` (`Routes`, `NativePage`). The build rejects an unused import.
Snippets below leave that header out. `js/App.scala` adds `marcel.shell.*`, and
a widget or port file `marcel.interop.*`.

After a framework upgrade, if a custom shell `view` or developer fixture no longer
compiles because `AuthState`, `Model.auth`, `cursor`, `snapshotArrived` or
`slicesInFlight` is missing, follow `UPGRADING-AUTHORIZED-SHELL.md` beside this skill.

After a framework upgrade, if Date reset code still compiles but leaves native partial
segments, or styling expects a direct-child date input, follow `UPGRADING-DATE-RESETS.md` beside this skill.

After a framework upgrade, if Month reset code still compiles but leaves native partial
segments, cached initial state is reused as a reset, or styling expects a direct-child month input,
follow `UPGRADING-MONTH-RESETS.md` beside this skill.

After a framework upgrade, if a button with `busy` still compiles but no longer reacts to
clicks, or a `disabled:` style no longer applies while a form submits, follow
`UPGRADING-BUSY-BUTTONS.md` beside this skill.

After a framework upgrade, if a form control, its styling or a money, number, date or
duration value breaks, find the symptom in `references/form-controls.md`. If a route, a
link, a `PageEffect` or a URL breaks, or `marcel app verify` reports
`FRONTEND_STRING_URL`, find it in `references/navigation.md`.

## Auth tiers and the loading gate (framework-owned)

Every `Page` case binds its model type and extends exactly one tier
marker — forgetting either is a compile error:

<!-- compile-check-js -->
```scala
object TieredPages:
  object MemberPage:
    final case class Model(isEditing: Boolean)

  enum Page[+M]:
    case Home(model: HomePage.Model) extends Page[HomePage.Model], PublicPage
    case Member(userId: RefTo[User], model: MemberPage.Model)
        extends Page[MemberPage.Model], AuthedPage
    case About extends Page[Nothing], PublicPage
```

Every stateful case has a field named `model` whose type matches
`Page[M]`. Updates return that model, and the framework puts it back in
the current case while retaining fields such as `userId`. A stateless
case extends `Page[Nothing]` and does not receive page messages. The
framework shell holds the sum as `Page[Any]`; use that type in
`initialPage`, `routes`, `pageTiers`, `handleLifecycle`, `initPage`, and
`pageSubscriptions`.

- **Public pages** render for everyone and receive `viewer: Viewer`
  (`Viewer.Anonymous | Viewer.LoggedIn(user)`; `viewer.actor` gives the
  `Option[User]` for `canRun` checks).
- **Authed pages** render after a current server-validated view admits the
  user and receive `user: User` directly. Anonymous visitors follow the
  shell's native entry flow. A credential alone does not prove admission.
- **Loading belongs to the shell.** Anonymous cached history may paint a
  public page while validation is pending. Protected pages, initialization,
  subscriptions and updates wait for the current authorized view. Once
  validated, an empty query result means zero rows. Brand the loading screen by overriding
  `loadingView` in `App` (optional; framework default is fine). The one
  typed exception: slices of `@unbounded` entities return
  `Slice.Pending` while hydrating — render them with
  `.fold(skeleton)(rows => ...)` or `SliceView(slice)(render)`, never a
  hand-rolled loading flag (see the `partial-entities` skill).

## ⚠️ INVIOLABLE: pages in their own files

Each `object XxxPage` lives at `js/pages/XxxPage.scala`. **NEVER define
`object HomePage`, `object ProjectPage` etc. inline in `App.scala`.**
The `App.scala` file is the shell only (Page enum, PageMsg enum,
router, viewPublic / viewAuthed / updatePublic / updateAuthed).

Why:
1. App.scala becomes large and unreadable.
2. If a legacy `pages/HomePage.scala` survives with a different Msg,
   you get invisible duplication (the compiler picks one silently).
3. Page tests expect `XxxPage.Msg.YyyMsg` — they need the stable name.

If you inherited an App.scala with inline pages, **move them out**
before continuing.

## ⚠️ Commands dispatch ONLY through handles

Every page update returns `(Model, PageEffect[Msg, Schema, AuthContext])`.
Use `PageEffect.None` for a model-only update, `PageEffect.Run(cmd)` for
browser work, and the named shell effects for command/query dispatch,
navigation, logout, presence, toasts and errors. A toast is
`PageEffect.Toast(ToastIntent.success(t(Copy.saved)))` (also `message`,
`error`, `warning`, `info`); the shell owns its queue. `PageEffect.batch(first,
second)` returns two effects at once, such as a toast and a navigation. Never
return a separate `Cmd` beside the effect. `PageEffect.map` lifts any messages
carried by a `Run` effect when `App.scala` wraps the page module.

Raw `PageEffect.Command` is framework-private. A page dispatches a command
through exactly two surfaces, both declared as fields of the page Model:

- **`CommandFormHandle`** for forms: `CreateItemCommand.form.clearOnConfirm`.
  Owns typed field state, parse + validate + local authorize, per-field
  errors, and the submit lock. `.clearOnConfirm` empties the fields when
  the server confirms (create-style); omit for edit-style forms.
- **`ActionHandle`** for button-shaped commands (delete, approve, toggle):
  `RemoveTagCommand.action`. Same lock/reqId semantics, no form.

<!-- compile-check-js -->
```scala
object ItemsPage:
  final case class Model(
      newItem: CommandFormHandle[Schema, AuthContext, CreateItemCommand] =
        CreateItemCommand.form.clearOnConfirm,
      removeTag: ActionHandle[Schema, AuthContext, RemoveTagCommand] =
        RemoveTagCommand.action
  )

  enum Msg:
    case NameEdited(observation: Input.Observation)
    case SubmitNewItem
    case RemoveTagClicked(tag: String)

  def update(
      m: Model,
      db: Db,
      viewer: Viewer,
      authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.NameEdited(observation) =>
      (m.copy(newItem = m.newItem.setInput(_.name, observation)), PageEffect.None)
    case Msg.SubmitNewItem =>
      val (form, effect) = m.newItem.submit(viewer.actor, db, authContext)
      (m.copy(newItem = form), effect)
    case Msg.RemoveTagClicked(tag) =>
      val (handle, effect) =
        m.removeTag.run(RemoveTagCommand(tag), viewer.actor, db, authContext)
      (m.copy(removeTag = handle), effect)
```

The validation that runs here is the SAME function the server runs —
instant feedback without a roundtrip. **Lifecycle completion is
framework-owned**: the shell unlocks the handle and attaches server
rejection errors to it automatically. There is nothing to wire, no way
to leave a button spinning forever, and a double-click while pending is
a no-op (no duplicate commits).

## Edit forms: bind to the row

A form that edits an existing row submits a command whose argument is a
`Patch` (`edit-patches` skill). Name the row
with `editing` when the form is created, and read the form through
`bind(db)` in `view` and at the top of `update`: the bound form shows each
field the person has not edited as the row is now, so a change saved
elsewhere appears in it. Address the shape's fields with `FormPath.within`
and the `*Path` controls. Submit sends only the edited fields. Its confirmed
save drops every edit that submission carried, a plain argument's (a
checkbox) too, and keeps the edits made while it was in flight. The form
stays open showing the saved row, and the next save sends only what was
edited after it: no `clearOnConfirm`, nothing to re-seed in
`commandConfirmed`. A required `Boolean` argument with no default has to be
set again before the next save.

<!-- compile-check-js -->
```scala
object ItemPage:
  final case class Model(edit: CommandFormHandle[Schema, AuthContext, UpdateItemCommand])

  def init(itemId: RefTo[Item]): Model = Model(UpdateItemCommand.form.editing(_.item, itemId))

  val name = FormPath.within[UpdateItemCommand](_.item)(_.name)
  val notes = FormPath.within[UpdateItemCommand](_.item)(_.notes)

  enum Msg:
    case Edited(field: String, observation: Input.Observation)
    case Save

  def update(
      m: Model,
      db: Db,
      viewer: Viewer,
      authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) =
    m.edit.bind(db) match
      case SliceOne.Found(form) =>
        msg match
          case Msg.Edited(field, observation) =>
            (m.copy(edit = form.setInput(field, observation)), PageEffect.None)
          case Msg.Save =>
            val (saved, effect) = form.submit(viewer.actor, db, authContext)
            (m.copy(edit = saved), effect)
      case SliceOne.Pending | SliceOne.Absent => (m, PageEffect.None)

  def view(m: Model, db: Db): Html[Msg] =
    m.edit.bind(db) match
      case SliceOne.Found(form) =>
        Html.form(onSubmit(Msg.Save))(
          FormUi.inputPath(form, name, onInput = Msg.Edited(name.name, _)),
          FormUi.fieldErrorsPath(form, name),
          FormUi.textareaPath(form, notes, onInput = Msg.Edited(notes.name, _)),
          FormUi.fieldErrorsPath(form, notes),
          FormUi.formErrors(form),
          FormUi.submitButton(form, idle = "Save", busy = "Saving…")
        )
      case SliceOne.Pending => p(text("Loading…"))
      case SliceOne.Absent => p(text("This item is no longer available."))
```

A Save with no edit (or only edits typed back to the row's value) emits
nothing and returns the form with no edits. A page that reacts to Save itself,
such as closing an inline editor, branches first:
`if form.hasEdits then form.submit(...) else (m.copy(isEditing = false), PageEffect.None)`.

When the command refuses a save because someone else changed the same data
(`whenDataChangedSinceSeen`), the page needs no code, on an edit form or any
other command form: the form's errors show the command's message, the field's
errors show its current value, the person's text stays, a field they left alone
takes the newer value, and a second Save confirms. So render the errors of
every editable field, `FormUi.formErrors` beside the Save button, and `bind(db)`
in `update` as above, which is what records the value the person saw. For a
reference or a JSON field it only says that the value changed: name the current
one, such as the assignee's name, from `form.conflict.flatMap(_.current(field))`.

Until the view draws that message it is a toast, which can cover the Save button
on a phone. `FormUi.formErrors`, `form.conflictMessage` (the message alone, for a
page that does not draw the form's errors) and an action's `lastError` remove the
toast, so read the last two only to draw them. Drawing `form.formErrors` by hand
keeps it. A form inside a closed `<details>` counts as drawn.

`form.useCurrent(field)` replaces what the person typed with the current value,
for a "Use the current value" button beside the field.

`Absent` is rare (someone deleted the row while it was open); a short message
is enough. Never seed an edit form with `setValue`/`setDraft` from the row:
a seeded field counts as edited and writes back the value it showed. A
select on an edit form shows the row's current value, so its choices include
that value (`references/form-controls.md`, "Selects in command forms").

After a framework upgrade, if `form.values`, `touched` or `initialValues` no
longer compile, or a change touches an edit page that seeds its form from the
row with `setValue`, follow `UPGRADING-PER-FIELD-PATCHES.md` beside the
`app-contract` skill.

## ⚠️ Render form controls with `FormUi`, not raw markup

`marcel.ui.FormUi` binds a control directly to the handle AND carries the
minimum accessibility a form needs — so you never hand-roll it wrong.
`FormUi.input`/`select`/`textarea` derive the field `id`/`name`, set
`aria-invalid` + `aria-describedby` when that field has an error, and
lock themselves while submitting; `FormUi.fieldErrors`/`formErrors`
render into a `role="alert"` container whose `id` matches the
`aria-describedby`; `FormUi.submitButton` ignores clicks, sets `aria-busy` and
swaps in a spinner while in flight. The keyboard focus stays in the form, and
a refusal moves it to the first field with an error. Color, file, slider and
select controls are disabled while in flight, so they lose the focus and get it
back afterwards. Use it as the DEFAULT. The view of the page above:

<!-- compile-check-js -->
```scala
object ItemsPageView:
  import ItemsPage.{Model, Msg}

  def view(m: Model): Html[Msg] =
    Html.form(onSubmit(Msg.SubmitNewItem))(
      FormUi.input(m.newItem, _.name, placeholder = "Name", onInput = Msg.NameEdited(_)),
      FormUi.fieldErrors(m.newItem, _.name),
      FormUi.formErrors(m.newItem),
      FormUi.submitButton(m.newItem, idle = "Save", busy = "Saving…")
    )
```

`onSubmit` calls `preventDefault`, so the page never reloads and Enter submits
without a hand-written key handler.

Only hand-roll a control when the design genuinely can't be expressed
through `FormUi`/`marcel.ui` (a bespoke widget). When you do, you OWN the
accessibility the components would have given you — see the checklist
below.

`FormUi.sliderPath` and `FormUi.slider` already render one linked field alert.
Place either helper in the form without a second `FormUi.fieldErrors` call for
that field. Register the field once with `form.registerSlider(field, rules,
SliderRangeEvaluator.browser)` when the page model is initialized; later
`withSliderRules` calls keep the registered evaluator and recheck the draft.
Apply each `SliderObservation` to the latest form model with
`currentForm.setSliderInput(field, observation)`. This carries native
`badInput` evidence; `setDraft(field, observation.raw)` does not.

## RawDb / cursor / optimistic state are framework-internal

The shell owns the initial authorized view, positioned WS updates and
optimistic dispatch + rollback. **Never write shell protocol messages,
`decode[RawDb]`, `Optimistic.dispatch`,
`ClientReqId(...)`, or `c.spec.name.value` in app code** — those are
inside `marcel.shell.MarcelTyrianApp` and you don't touch them. Dispatch through
`CommandFormHandle.submit` or `ActionHandle.run`; the shell does the roundtrip.

## Show a record's history

Read a record's history through a Repository function over
`db.<entity>.history(ref)`, like `TaskRepository.dueDateChanges` in the
`entity-history` skill. Fold it like any slice: a skeleton
while `Pending`, the rows when `Found`, the empty state when `Absent`.
`User` rows never reach the browser, so name who changed it from the
app's `UserProfile` (`users-and-auth` skill):

<!-- compile-check-js -->
```scala
// js/pages/TaskPage.scala
import marcel.i18n.fmt
import scala.annotation.unused

object TaskPage:

  case class Model(taskId: RefTo[Task])

  enum Msg:
    case NoOp

  def view(model: Model, db: Db, @unused user: User, @unused authContext: AuthContext): Html[Msg] =
    given Db = db
    TaskRepository
      .dueDateChanges(model.taskId)
      .fold(SliceView.skeleton(3))(
        changes => ul(changes.toList.map(dueDateChangeRow)*),
        p(text("The due date has never changed."))
      )

  private def dueDateChangeRow(change: DueDateChange)(using Db): Html[Msg] =
    val changedBy = change.changedById.flatMap(UserProfileRepository.nameOf).getOrElse("System")
    val dueAt = change.dueAtChange.after.fold("No due date")(fmt.dateTime)
    li(text(s"${fmt.dateTime(change.at)} · $changedBy · $dueAt"))
```

## Subscriptions, timers and countdowns

A page module owns its timer or browser event, and `App.scala` only dispatches its
subscription. A countdown derives from a deadline, never from subtracting on each
tick. Read `references/subscriptions.md` before adding a timer, a countdown, a
progress bar or state that survives navigation.

## Lift extensions: eliminate `.map` boilerplate

The skeleton's `App.scala` uses `.map(PageMsg.Home(_))` directly. With
≥2 pages it pays to add a `lift` extension per page next to the
`PageMsg` enum:

<!-- compile-check-js -->
```scala
extension (h: Html[HomePage.Msg])
  def lift: Html[PageMsg] = h.map(PageMsg.Home(_))
extension (effect: PageEffect[HomePage.Msg, Schema, AuthContext])
  def lift: PageEffect[PageMsg, Schema, AuthContext] = effect.map(PageMsg.Home(_))
```

Then a `viewPublic` (or `viewAuthed`) arm reads
`case Page.Home(pm) => HomePage.view(pm, db, viewer, authContext).lift`. A
message case that carries a page parameter, such as `PageMsg.ItemDetail(ref, _)`,
maps in the arm itself: `.map(PageMsg.ItemDetail(ref, _))`, as the comment
above the skeleton's `viewAuthed` shows.

## Navigation links

Links and `PageEffect.Navigate` take typed targets, never a URL string. Read
`references/navigation.md` before adding a page, a route or a link. Its sections are
"App pages", "Public pages: title, link preview and search", "Static pages: landing
page, pricing, terms" and "Framework pages".

## Form controls: text, numbers, dates, money, files, selects

**Read `references/form-controls.md` before adding a field to a form or a filter.** Its
sections are "Controlled String inputs and explicit replacement", "File selection,
reading and known content", "Layer HTML5 input constraints on every field" (numbers,
days, months, times, intervals, colors, money, durations) and "Selects in command
forms". Page state keeps the control's own editing state or a parsed value, never a
string that `view` parses later.

## Every input MUST be associated with its label

A label that merely sits next to an input is not associated with it.
The association has to be programmatic, or the field is inaccessible:
screen readers can't announce it, and `getByLabel(...)` (Playwright's
recommended locator) never resolves — it waits the full timeout and
the test dies. This is a real, repeated bug: a `field` helper that
writes `label(\`for\` := "name")` but renders an input WITHOUT
`id := "name"` produces an ORPHAN label. The `for` points at an id
that doesn't exist, so nothing is associated — worse than no `for` at
all.

**Prefer nesting the input inside the label** — that associates by
construction, with no `for`/`id` pair to keep in sync:

<!-- compile-check-js -->
```scala
object NestedLabelField:
  def field[M](labelText: String, errorId: String, error: Option[String])(
      control: Html[M]
  ): Html[M] =
    div(_class := "space-y-1.5")(
      label(_class := "block text-label")(
        span(_class := "mb-1 block")(text(labelText)),
        control
      ),
      error
        .map(message =>
          p(id := errorId, _class := "text-body text-destructive", attribute("role", "alert"))(
            text(message)
          )
        )
        .getOrElse(Html.empty)
    )
```

This helper only renders the error. When `error` is set, the control must also
carry `aria-invalid` and `aria-describedby` set to the same `errorId`;
`FormUi.input` with `FormUi.fieldErrors` wires both.

If the label and control have separate wrappers, the label's `for` must match the
native input's stable id:

<!-- compile-check-js -->
```scala
object LinkedStringInputExample:
  import marcel.ui.Input
  import tyrian.Html
  import tyrian.Html.*

  def field(value: Input.Value): Html[Input.Observation] =
    div()(
      label(`for` := "name")(text("Name")),
      Input(value, "name", onInput = Some(identity[Input.Observation]))
    )
```

A label with `for="coupleName"` paired with an Input whose `elemId` is
`"other-field"` is orphaned, even though the code compiles.

Quick self-check after writing any form: for every `label(\`for\` :=
X)`, grep that some input in the same field has `id := X`. If the
helper takes the control as an opaque child, nest it instead so the
question can't come up.

## Reflect per-field errors on the field, not just a banner

The form handle already keys errors by field — local validation errors
land there at `submit`, and SERVER rejections land there later (the
shell routes them into the originating handle). A missing `name` should
mark the name input, not just dump "Name is required." in a global
banner.

`FormUi.input` + `FormUi.fieldErrors` do all of this for you — the value,
the error, `role="alert"`, AND the `aria-invalid`/`aria-describedby` linkage
tying the field to its message — so prefer them, as `ItemsPageView` does.

For a custom layout, keep the framework control and its linked error helper inside
your own markup. Pass editor attributes through `attrs` so they reach the native input:

<!-- compile-check-js -->
```scala
object CustomInputLayoutExample:
  def field[M, A, B](
      form: CommandFormHandle[?, ?, A],
      path: FormPath[A, B],
      onInput: Input.Observation => M
  )(using FormSchema[A]): Html[M] =
    div(_class := "space-y-1")(
      FormUi.inputPath(
        form,
        path,
        cls = "border-2",
        onInput = onInput,
        attrs = List(attribute("autocomplete", "off"))
      ),
      FormUi.fieldErrorsPath(form, path)
    )
```

`m.newItem.setInput(field, observation)` clears that field's error when its String changes.
A rule of the writer names no field: the command says which to mark with
`whenRejectedShows` (`db-aggregates` skill).
For `ActionHandle`, surface `m.remove.lastError` near the button.
Form-level rejections (conflict, permission, transport failure) land in
`m.newItem.formErrors` — give them a visible home too. EVERY actionable
handle must render its errors somewhere in the view; a handle whose
errors have no home is a silent failure.

## Minimum accessibility (non-negotiable)

`marcel.ui.*` and `FormUi` already satisfy all of this — the checklist
only bites when you hand-roll markup (raw `div`/`button`/`input`), which
is where it's routinely dropped. When you hand-roll, replicate what the
components would have given you:

1. **Errors are announced.** Any error message container (per-field or
   banner) carries `attribute("role", "alert")`. A bare
   `p.text-destructive` is invisible to a screen reader. Prefer
   `FormUi.fieldErrors`/`formErrors`.
2. **Fields point at their error.** A field with an error sets
   `aria-invalid="true"` and `aria-describedby="<id>-error"` matching the
   error container's `id` (automatic with `FormUi.input`).
3. **Async actions communicate pending.** A button that dispatches a
   command sets `aria-busy="true"` while `handle.submitting`/`pending`,
   so the in-flight state is announced. Pass that state to `busy` of
   `marcel.ui.Button`, as `FormUi.submitButton` does: the button ignores
   clicks and keeps the keyboard focus. Do not use `disabled` for it, since
   a disabled button loses the focus.
4. **Every control has an accessible name.** Inputs are label-associated
   (previous section). An icon-only button (no visible text) needs
   `attribute("aria-label", "…")` — e.g. a ✕ close or 🗑 delete.
5. **Selection state is exposed, not just painted.** A toggle/segmented
   control built from buttons sets `aria-pressed`; a chosen tab sets
   `aria-selected`/`aria-current`. Color or a border alone is not a
   state a screen reader can read. Prefer `Toggle`/`ToggleGroup`/`Tabs`,
   which set these.
6. **Keyboard works.** Anything clickable is a real `button`/`a`
   (focusable + Enter/Space), never an `onClick` on a `div`/`span`. Don't
   remove the focus ring without replacing it (see the `ui-design`
   skill). When the focused button leaves the page, alone or with its row,
   form, dialog or popover, the framework moves the focus to a near place:
   the next or previous row, a heading in what replaced the button, what had
   the focus when the form, dialog or popover appeared, what replaced the
   button, the row it was in, a control beside it, or the heading above, so
   give each section a heading. Opening another page is the exception: it
   starts with no focus.

This is a floor, not a full audit — no ARIA authoring beyond the above,
and no automated a11y test suite is required.

## ⚠️ Dispatch is NOT confirmation — success derives from the handle

`form.submit` / `handle.run` only DISPATCH the command. The server can
still reject it (validation, uniqueness conflict, permission, offline).
Never declare success at dispatch time:

<!-- compile-check-skip: the BROKEN example is not meant to compile -->
```scala
// ❌ BROKEN — parallel boolean flips the moment the command is EMITTED.
// A server rejection lands its errors on a form that is no longer
// rendered: the user sees the success screen while nothing was saved.
case class Model(form: ..., submitted: Boolean = false)
case Msg.Submit =>
  val (form, out) = m.form.submit(viewer.actor, db, authContext)
  (m.copy(form = form, submitted = true), out)
def view(m: Model) = if m.submitted then successView else formView(m)
```

The handle already carries the whole lifecycle — derive every UI state
from it; a parallel `submitted`/`saved`/`done` boolean in the model is
always wrong:

<!-- compile-check-js -->
```scala
object LeadPage:
  final case class Model(
      form: CommandFormHandle[Schema, AuthContext, SubmitLeadCommand] =
        SubmitLeadCommand.form.clearOnConfirm
  )

  enum Msg:
    case Submit

  def update(
      m: Model,
      db: Db,
      viewer: Viewer,
      authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.Submit =>
      val (form, effect) = m.form.submit(viewer.actor, db, authContext)
      (m.copy(form = form), effect)

  def view(m: Model, successView: Html[Msg], formView: Html[Msg]): Html[Msg] =
    if m.form.confirmed then successView else formView
```

- `handle.submitting` / `handle.pending` — in flight (label/lock the button).
- `handle.confirmed` — one-shot success, set by the shell when the server
  confirms, cleared by the next `submit`/`run` or field edit (`setInput`,
  `setDraft`, `setValue`, the other `set*Input`). `clearConfirmed`
  dismisses it manually (e.g. closing a "Saved ✓" hint).
- Rejections land on the handle (previous section) — the form stays on
  screen so they have somewhere to render.

Navigation after success (or any richer post-confirmation behavior)
goes in the `commandConfirmed` hook in `App.scala`, guarded by the
command via `confirmed.is` — never by reading `handle.lastReqId` (the
shell clears it before the hook runs). Pair it with the originating
handle's `confirmed` flag: the unlock just set it, and without that
ownership guard a confirmation arriving after the user navigated away
and back would fire on a fresh model that never dispatched anything:

<!-- compile-check-skip: an override, which compiles only inside the App object -->
```scala
override def commandConfirmed[M](
    page: Page[M],
    confirmed: ConfirmedCommand
): Option[(M, PageEffect[PageMsg, Schema, AuthContext])] =
  page match
    case Page.Booking(pm) if confirmed.is(CreateBookingCommand) && pm.create.confirmed =>
      Some((pm.copy(step = BookingPage.Step.Success), PageEffect.None))
    case _ => None
```

The hook can update only the current page's model. Use
`PageEffect.Navigate(AppRoutes.table.urlFor[Page.ItemDetail](ref))` when confirmation should enter
another page; the shell then runs initialization, changes the page epoch,
and updates browser history.

## ⚠️ Boolean HTML attrs (`disabled`, `checked`, `readonly`, `required`)

In Tyrian 0.14, `disabled := someBoolean` **does NOT compile**: HTML has
presence/absence, not `disabled="false"`. On a raw Tyrian element write
`disabled(isLocked)`, `required(isRequired)` or `readOnly(isLocked)`; each
renders the bare attribute when true and nothing when false. `marcel.ui`
components take `disabled = …` and `required = …` parameters.

`checked` is the exception: set the DOM property with `checked := isOn`. The
`checked(isOn)` attribute stops moving a checkbox once the user has toggled it.
`marcel.ui.Checkbox` already sets the property; `Switch` is a button that
renders its state as `aria-checked` and `data-state`.

<!-- compile-check-js -->
```scala
object RawCheckbox:
  def view[M](isOn: Boolean, onToggle: M): Html[M] =
    input(`type` := "checkbox", checked := isOn, onClick(onToggle))
```

Usually leave a submit button enabled: `form.submit` runs validation, puts field
errors on the handle, and emits nothing when invalid. For a "can't click" look,
drive the classes and keep the click path live so `validate` still runs:

<!-- compile-check-js -->
```scala
object SendButton:
  def view[M](isDraftEmpty: Boolean): Html[M] =
    Button(
      buttonType = ButtonType.Submit,
      cls = if isDraftEmpty then "opacity-50 cursor-not-allowed" else ""
    )(text("Send"))
```

## ⚠️ ZERO hand-written JavaScript anywhere in the app

This is hard, no-loopholes. The agent has been caught moving JS hacks
between locations to skirt narrower wordings — the rule is
location-independent. ALL of the following are equally forbidden:

- `js.eval(...)` with a string of JS.
- `<script>...</script>` blocks with custom logic in `web/index.html`
  or any other HTML file.
- Standalone `.js` files you wrote in `web/` (an unmodified vendored build
  under `web/assets/vendor/` is a dependency — the `js-integration` skill).
- Inline DOM-event handlers like `onclick="..."` in HTML attributes.
- `@JSExportTopLevel` Scala functions that exist only to be called
  from a `<script>` block.

The JavaScript in the app is what the skeleton ships (`boot.js`, the
framework-managed `tailwind.config.js`) plus **unmodified third-party builds
vendored under `web/assets/vendor/`**, loaded from `web/index.html` before
`app.js` and wrapped in a typed facade — the `js-integration` skill. You
write none: editing a vendored file or adding a shim beside it is
hand-written JS. Inline scripts do not execute under the app's Content
Security Policy.
Every focus, scroll, animation, observer, listener — written in Scala.

**For DOM side effects that the model can't express** (focus, scroll
position, writing the clipboard), the framework ships the port — the page
names a Scala value and nothing from `org.scalajs.dom`:

<!-- compile-check-js -->
```scala
import marcel.interop.*

object ShareCodePage:
  final case class Model(code: String, isSearchOpen: Boolean)

  enum Msg:
    case SearchOpened, CopyClicked, PasteClicked
    case Pasted(reply: ClipboardReply)

  def update(m: Model, msg: Msg): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.SearchOpened =>
      val focus = ElementPort.run(ElementCommand.Focus("search-input"))
      (m.copy(isSearchOpen = true), PageEffect.Run(focus))
    case Msg.CopyClicked =>
      (m, PageEffect.Run(ClipboardPort.run(ClipboardCommand.Write(m.code))))
    case Msg.PasteClicked =>
      (m, PageEffect.Run(ClipboardPort.request(ClipboardCommand.Read)(Msg.Pasted(_))))
    case Msg.Pasted(_) => (m, PageEffect.None)
```

`ElementPort` does `Focus`, `Blur`, `ScrollIntoView` and `SelectText` on an
element the page rendered, and waits for one Tyrian has not painted yet. `run`
is for a reply the page has nothing to do with; `request` names a message when
it does. `marcel app verify` rejects the
`Cmd.SideEffect(IO { dom… })` shape this used to prescribe. Setting input
values is NOT one of these — use controlled inputs.

**For reacting to state changes** (auto-scroll on new message, focus
when a value flips), the answer is ALWAYS the Tyrian update cycle:
store the old value in the Model, compare in `update`, and call the port when
it changes (`ElementPort.run(ElementCommand.ScrollIntoView("last-message"))`). NEVER `MutationObserver`, NEVER `setInterval` polling, NEVER
`addEventListener` on document/body for app-driven state. DOM-observer hacks
end in orphaned observers when Tyrian's vdom replaces nodes — and bypass type
checking, dead-code elimination, and source maps.

For a *user* DOM event Tyrian's built-in handlers don't cover, the listener is
a browser resource with a lifetime, so it is a `SubscriptionPort` returned from
`subscriptions` only in the states that want it. The framework ships the two
the guidance used to reach for:

<!-- compile-check-js -->
```scala
import cats.effect.IO
import marcel.interop.*

object PaletteShortcuts:
  enum Msg:
    case KeyPressed(press: KeyPress)

  def subscriptions(isPaletteOpen: Boolean): Sub[IO, Msg] =
    if isPaletteOpen then KeyPressPort.subscribe.map(Msg.KeyPressed(_)) else Sub.None
```

`KeyPressPort` emits every keydown with its modifiers, so a page matches the
combination it wants in `update`; `ViewportResizePort` emits `ViewportSize`.
Anything else — an observer, a media element, a third-party listener — is your
own port or widget (`js-integration`). NOT raw `addEventListener`, and not
`Sub.fromEvent` from the page: naming `dom.window` as its target is exactly
what the boundary check rejects.

**Imperative code with a lifetime or state** — a browser API (camera,
geolocation, observer, audio, WebRTC) or a third-party library (chart, map,
editor, decoder) — goes behind one of the two escape hatches: a custom
imperative widget in `js/widgets/` when it owns DOM, a port in `js/ports/`
when it does not. The page sees typed Scala values only, and
`marcel app verify` fails the build when it sees anything else:
the `js-integration` skill.

## Class attribute: `_class` (not `class`)

`class` is a Scala reserved word. Tyrian provides `\`class\``, `cls`,
`className`, and `_class` — pick one and be consistent. The skeleton
uses `_class`: `div(_class := "list")`.

## Annotate not-yet-used page params with `@unused`

A page's `view`/`update` carry the framework-supplied params (`m`, `db`,
`viewer`/`user`, `authContext`, `msg`) whether or not the current page
body reads them. The build runs with `-Wconf:any:error -Wunused:all`, so a param
you don't reference yet is a **compile error**, not a warning. Annotate
the ones you don't use with `@scala.annotation.unused` (the skeleton's
`HomePage.scala` shows this on `db`/`viewer`/`authContext`), and drop the
annotation once the real body reads the param:

<!-- compile-check-js -->
```scala
object GreetingPage:
  final case class Model(greeting: String)

  enum Msg:
    case NoOp

  def view(
      m: Model,
      @scala.annotation.unused db: Db,
      @scala.annotation.unused viewer: Viewer,
      @scala.annotation.unused authContext: AuthContext
  ): Html[Msg] = p(text(m.greeting))
```

The `App.scala` shell dispatchers (`viewPublic`/`viewAuthed`/…) do NOT
need this — they implement abstract members of `MarcelTyrianApp`, and
Scala 3 exempts override/implementation params from `-Wunused`.

## `Html.empty` for "render nothing"

When a branch or `Option.getOrElse` must yield an `Html[M]` but you want
nothing there, use `Html.empty` (from `marcel.ui.*`). `text("")` does NOT
work in that position — it is a `tyrian.Text` (`Elem[Nothing]`), not an
`Html[M]`, so it fails to typecheck wherever `Html[M]` is required:

<!-- compile-check-js -->
```scala
object OrderBadges:
  final case class Order(isPaid: Boolean, note: Option[String])

  def statusBadge[M](order: Order): Html[M] =
    if order.isPaid then Badge()(text("Paid")) else Html.empty

  def noteLine[M](order: Order): Html[M] =
    order.note.map(note => p(text(note))).getOrElse(Html.empty)
```

## Common compile failures

- JVM import (`java.nio`, `http4s`) in `js/` or `shared/`
- Tyrian/scalajs import without `//> using target.platform scala-js` at
  the top of the file
- `org.scalajs.dom` or `scala.scalajs.js` in a page — `FRONTEND_BOUNDARY_VIOLATION`
  from `marcel app verify`. Call the framework's port, or put the
  code in a hatch (`js-integration`)
- Missing case in `enum Page` or `enum PageMsg`
- A stateful Page case whose `model` field type differs from its `Page[M]` type
- Returning `Page.X(...)` from an update or confirmation instead of the current model
- Matching shell protocol or retry messages in app code. Page UI and
  subscriptions emit `PageMsg`; app-global UI and subscriptions emit
  `AppMsg` through `AppViewMsg.App`. Neither app-facing surface exposes
  the shell's internal messages.

## Reference

- Tyrian docs: https://tyrian.indigoengine.io/documentation/
- Use the Context7 MCP for live API checks (`/websites/tyrian_indigoengine_io`).
