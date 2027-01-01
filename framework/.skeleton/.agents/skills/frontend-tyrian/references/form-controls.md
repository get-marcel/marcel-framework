# Form controls

Part of the `frontend-tyrian` skill, whose `SKILL.md` has edit forms, `FormUi`, labels
and field errors.

## Controlled String inputs and explicit replacement

Standalone `Input` owns its editing String and replacement identity in `Input.Value`.
Initialize once with `Input.Value.empty` or `Input.Value.initial(text)`. Apply each
`Input.Observation` to the current owner with `updated`; clear or replace with that
owner's `reset(next)`. Read the String through `.value`. Initializing a fresh Value
or assigning a cached initial value is not a reset.

<!-- compile-check-js -->
```scala
object StringInputExample:
  import marcel.ui.Input
  import tyrian.Html

  final case class Model(query: Input.Value = Input.Value.empty)
  enum Msg:
    case Changed(observation: Input.Observation)

  def update(model: Model, observation: Input.Observation): Model =
    model.copy(query = model.query.updated(observation))

  def clear(model: Model): Model = model.copy(query = model.query.reset())

  def view(model: Model): Html[Msg] =
    Input(model.query, "query", onInput = Some(Msg.Changed.apply))
```

A form keeps the String only in `CommandFormHandle`. `FormUi.input`/`inputPath`,
`phone`/`phonePath`, `textarea`/`textareaPath` and `money`/`moneyPath` emit
`Input.Observation`; use
`currentForm.setInput(field, observation)`. An observation matching an existing draft preserves feedback and confirmation.
Use `chooseValue` for a pick in a radio group, a combobox or a toggle group,
`setDraft`/`setValue` for programmatic replacement and `currentForm.reset` for
reset, including a same-value replacement before the next render. The observation
has no public String accessor; read the updated Value or form when text is needed.
`Input.Observation(text)` explicitly declares a text edit from another source; it
does not request replacement. Standalone `Textarea` and `MoneyInput` use the same
`Input.Value` and `Input.Observation` contract. Their `onInput` receives text edits
only; a required standalone editor shows the browser's rejection in its own alert.

Form text controls show the configured String default only when their raw draft
is absent. Explicit empty and invalid text stay visible; clearing an optional
field does not restore its default. Rendering reads that field without parsing
siblings or changing `edits`, `defaultDrafts` or edit state. `valueOf` remains a
raw draft read, so it can be empty while an unedited default is displayed.
These helpers and `setInput` require `FormSchema[A]`; generic form wrappers pass it
with `using`.

`Command` and `Combobox` query fields use the same `Input.Value`, nominal callback,
and stable `queryId`. Keep the query owner in the page model, read `.value` when
filtering outside the component, and use its current `updated`/`reset` operations.
Selection remains a separate typed value.

Every Input needs a stable element id unique across the page. Its parameters,
including `attrs`, apply to the native input. A caller `Html.setKey` applies to the
stable wrapper and leaves internal replacement identity intact.

After a framework upgrade, if spacing, sibling/peer styles, CSS selectors or chained
root attributes on Input, FormUi.input/phone, Command or Combobox query editors
break, follow `UPGRADING-INPUT-WRAPPERS.md` beside `SKILL.md`.

After a framework upgrade, if Textarea spacing, sibling/peer styles or direct-child
selectors break, follow `UPGRADING-TEXTAREA-WRAPPERS.md` beside `SKILL.md`.

## File selection, reading and known content

A file control uses `FileContent(fileName, mediaType, bytes: Vector[Byte])`, never
an `Input` String or a browser fake path. `FileContent` is readable local data,
including an empty file; it is not a `StoredFileRef`. Its codec carries bytes as
base64 for a command. Selection does not upload or persist them. The `app-assets`
skill covers the handler's `StoredFileRef.upload`, which stores them.

Standalone code keeps one `FileInput.State`. Apply events to the current owner,
call `validate` on an action, then consult `result(isRequired)`; Reading and failed
reads remain `Left` even for optional fields. The component derives translated,
linked feedback from this state after blur, native validation or explicit validate.
There is no separate error list or reader command for the page to maintain.

<!-- compile-check-js -->
```scala
object StandaloneFileExample:
  import marcel.ui.FileInput

  final case class Model(file: FileInput.State = FileInput.State.empty)

  def update(model: Model, event: FileInput.Event): Model =
    model.copy(file = model.file.updated(event))

  def replace(model: Model, content: Option[FileContent]): Model =
    model.copy(file = model.file.reset(content))

  def view(model: Model): Html[FileInput.Event] =
    div(
      Label("attachment")(text("Attachment")),
      FileInput(model.file, "attachment", identity, isRequired = true)
    )

  def selected(model: Model): (Model, Either[FileInputError, Option[FileContent]]) =
    val checked = model.file.validate
    (model.copy(file = checked), checked.result(isRequired = true))
```

For a command field typed `FileContent` or `Option[FileContent]`, register with
`withFileInput`, render `FormUi.file`, and apply its event through the current
`updateFileInput`. `FormUi.filePath` and the registration/update methods also take
`FormPath`. The schema owns required/optional; both submit overloads reject an
unfinished or failed read, even while errors are quiet or have been cleared.
The file helper already renders its linked alert, so do not add a second
`FormUi.fieldErrors` for that field.

<!-- compile-check-js -->
```scala
object CommandFileExample:
  final case class Args(attachment: FileContent) derives MarcelCodec

  def register(form: CommandFormHandle[Any, Unit, Args]): CommandFormHandle[Any, Unit, Args] =
    form.withFileInput(_.attachment)

  def update(form: CommandFormHandle[Any, Unit, Args], event: FileInput.Event): CommandFormHandle[Any, Unit, Args] =
    form.updateFileInput(_.attachment, event)

  def view(form: CommandFormHandle[Any, Unit, Args]): Html[FileInput.Event] =
    div(
      Label("attachment")(text("Attachment")),
      FormUi.file(form, _.attachment, identity, elemId = "attachment")
    )
```

`State.initial` initializes only; replace or clear the current editor with
`state.reset(Some(content))` or `state.reset()`, including same-value resets. For
forms, `setValue`, `setDraft` and `reset` synchronize known content with the native
selection. Registration preserves the handle's existing `defaultDrafts`; it does
not promote the live draft to a reset default. Repeated registration preserves a
current read, result and feedback. Clear-on-confirm forms retain the existing
eager clearing while pending and restore all fields, including file bytes, on
rejection. `acceptHint` is a picker hint, not content validation. Keep the native
id unique for its label; caller keys belong to the outer wrapper.

Use this control for local single-file content. It does not provide streaming
uploads or a large-file transfer guarantee.

## Layer HTML5 input constraints on every field

`CommandSpec.validate` is the canonical defense (re-runs server-side,
can't be bypassed). HTML5 input attrs are the FIRST layer of the same
defense — `required`, `type="email"|"tel"|"url"`,
`min`/`max`/`step`, `maxLength`, `inputmode`, `autocomplete`. Apply
them on every input that needs them. They're not optional UX polish.
Edits still reach your model as typed. When the form submits, the browser
checks these constraints, fires `invalid` on each failing field and blocks the
submit. Inside `Html.form(onSubmit(...))`, `FormUi.input`, `phone`, `money`
and `textarea` forward that event through `onInput`. Apply it with
`currentForm.setInput` and render `FormUi.fieldErrors` beside the field.
The form shows its own schema error when available, or a translated message
for the browser's reason. The browser can still show its own message. An
`invalid` listener you pass in `attrs` replaces this forwarding.
Use `.noPreventDefault` on a caller listener to allow the browser's validation
message.

After a framework upgrade, if direct-child or sibling selectors stop matching
a checkbox, radio, standalone select, or standalone text or money editor, follow
`UPGRADING-NATIVE-FEEDBACK-WRAPPERS.md` beside `SKILL.md`.

Numbers and dates use the typed controls below, never a raw
`type="number"` or `type="date"`. Pass `required = true` to `marcel.ui.Input`,
or write `required(isRequired)` on a raw `input(...)` (`SKILL.md`, "Boolean HTML attrs").

**Page state holds parsed values or the framework's editing type for native numeric, temporal
and selection controls.** Number, date, month, and time inputs use `NumberInput.State`, `DateInput.State`,
`MonthInput.State`, and `TimeInput.State` because native invalid evidence and validation timing are
unavailable in their wire strings. Other typed controls cross into `Option[T]`
at the element boundary. `view` and later `update` branches read
that structured field. Storing the string and calling `LocalDate.parse(m.day)`, `m.limit.toInt`,
`LocalTime.parse(m.at)`, or `Status.valueOf(m.filter)` downstream makes a
cleared or incomplete control throw during render and takes the page down.

- Standalone numbers: keep `NumberInput.State` and apply each `NumberInput.Event`
  to the current owner with `state.updated(event)`. Read the draft as
  `Either[NumberInputError, Option[BigDecimal]]`; it reports only unreadable
  text. `NumberHints` sets the native min, max and step and validates nothing,
  so `update` checks any limit on the parsed value. Clear with `state.reset()`
  or replace with `state.reset(Some(value))`; assigning cached initial state
  does not reset the native editor.
- Command-form numbers: every numeric schema field is ready to render with
  `FormUi.number` plus `FormUi.fieldErrors`; apply events with
  `currentForm.setNumberInput(selector, event)`. The field's type is the only
  rule source: `Int` and `Long` reject fractions with `MUST_BE_WHOLE_NUMBER`,
  and `NonNegativeInt`, `PositiveInt` or `BoundedInt` report their own codes.
  The input renders those rules as native min and step hints. Put limits that
  depend on state, such as a maximum equal to the current balance, in the
  command's `validate`, which runs in the browser and on the server. Both
  submit paths check every numeric field, rendered or not. `registerSlider`
  turns a field into a slider instead.
  Numeric schema defaults seed the draft; `setValue` changes the draft, while
  `form.reset` restores the original seeds.
- Days: `marcel.ui.DateInput` hands `update` a `DateInput.Event`. Apply it
  with `model.day.updated(event)` to the current `DateInput.State` and pass
  current `DateBounds` when rendering. A command form uses `FormUi.date` and
  `form.setDateInput`, with `DateBounds` configured on the form so submit
  rechecks current limits. `Ignored` leaves the current state unchanged. Initialize standalone
  state once, then clear with `currentState.reset()` or restore with
  `currentState.reset(Some(initialDate))`. Reset a command form with `currentForm.reset`.
  Assigning a cached initial state or a fresh form is initialization, not a reset intent.
  Date renders a stable `span.contents` around the input; ids, names and supplied attributes
  remain on the input. A date in year zero uses a text editor so the value stays visible.
- Months: `marcel.ui.MonthInput` hands `update` a `MonthInput.Event`. Apply it
  with `model.month.updated(event)` to the current `MonthInput.State` and pass
  current `MonthBounds` when rendering. A command form uses `FormUi.month` and
  `form.setMonthInput`, with `withMonthBounds` configured on the form. Blur and
  Enter check local required, month, bounds and schema constraints; submit checks
  the complete record. Reset the current standalone state with `state.reset()`
  or `state.reset(Some(initialMonth))`, and a command form with `form.reset`.
  Form reset drops every edit, including values set through `setValue`, and
  restores the defaults; a bound edit form shows its row again.
  Native observations preserve the input and focus; explicit replacements discard
  its segments. Months in year zero or earlier use a text editor. Keep provisional
  input free of side effects.
- Time: `marcel.ui.TimeInput` hands `update` a `TimeInput.Event`. Apply it
  with `model.time.updated(event)` to the current `TimeInput.State` and pass
  current `TimeRules` when rendering. Initialize once with `State.initial(draft)`;
  use `TimeDraft.fromValue(value)` for typed initialization. Replace or clear the current
  state with `state.reset(draft)` or `state.reset()`, and show current feedback with
  `state.validate`. Programmatic raw drafts use `TimeDraft.Text(raw)`. The default step is
  `TimeStep.Any`; choose `TimeStep.Minute` or `TimeStep.every(duration)` for a
  grid. Values with nanoseconds use a text fallback so their precision remains
  visible. A command form uses `FormUi.time` and `form.setTimeInput`, with
  `TimeRules` configured on the form so submit rechecks current limits and step.
- Intervals: an interval command field renders both ends through its
  `FormUi` control and applies each event with the matching `form.set…Input`;
  a `DateTimeInterval` uses `FormUi.dateTimeInterval` and
  `form.setDateTimeIntervalInput`, and the other three follow the same naming.
  `FormUi.dateInterval` and `FormUi.monthInterval` take the end from the
  field's type: a `DateInterval.Inclusive` field asks for the last day (a
  holiday of whole days), a `DateInterval.Exclusive` one for the day the
  interval ends (a check-out), and the month pair likewise.
  The field shows one error for the whole span through `FormUi.fieldErrors`.
  Never split an interval command field into two page-model fields. A span
  outside a command form (a report filter) keeps one control state per end
  (`DateInput.State`), builds the value once with the interval's own
  constructor (`DateInterval.Inclusive.of(first, last)`) where the query is issued, and
  shows `t(error.code.message)` for its `IntervalError` instead of issuing
  the query.
- Colors: keep `ColorInput.State` for standalone selection and forward both the new state and
  focus command returned by `currentState.updated(event)`. Initialize typed `HexColor` values
  with `State.initial`; external drafts use `State.fromDraft`. Replace the current owner with
  `reset` or `resetDraft`, and consult `result` before using a selection. A command form binds
  `HexColor` or `Option[HexColor]` with `FormUi.color` and `FormUi.fieldErrors`. Forward both
  results of `currentForm.updateColorInput(selector, event)` from the page update. The control
  distinguishes no selection from black and stages a candidate until explicit confirmation.
  The form owns accepted values, defaults, reset and validation; no registration is needed.
- Money: `marcel.ui.MoneyInput` uses `Input.Value` for its localized draft. Apply
  `Input.Observation` with the current value's `updated`; replace or clear with
  `reset`. It shows invalid nonempty drafts inline,
  including incomplete amounts. `MoneyText.parse(raw, locale)` distinguishes
  empty input from a structured failure and produces typed cents on success.
  Seed typed values with `MoneyText.format`; never scale or round by hand.
- Controls without a typed `marcel.ui` wrapper parse inside the
  `onInput`/`onChange` lambda with a total function — for example
  `onInput(raw => Msg.SetStatus(Status.values.find(_.toString == raw)))` — never a throwing `parse`.

Form fields are the deliberate exception: the `CommandFormHandle` owns their
editing strings and native invalid evidence until submit, then the shared `FormSchema` parses and
validates them. Keep one copy of that state in the handle. For a
`MoneyCents[Currency]` selector use `FormUi.money` with `onInput` passing the
observation to `currentForm.setInput`. Invalid drafts stay visible,
produce translated field errors on submit, and block the command even when optional.
Initialize domain values with `form.setValue(_.price, price)` and optional
values with `form.setValue(_.salePrice, salePrice)`. The form
locale was captured when `spec.form` was created. A `PositiveDuration` or
`NonNegativeDuration` selector uses `FormUi.duration(form, _.length,
DurationUnit.Hours, onInput = ...)` with `setDurationInput`: the person types
a number in the unit the page picks, decimals allowed (`1,5` hours), and a
value stored in another unit shows converted. Name the unit in the label.
Show a stored duration with `fmt.duration(length.value)`. A `LocalTime` command field
derives `FormInputKind.Time`; render it through `FormUi.time` and send its
`TimeInput.Event` to `form.setTimeInput`. The default `TimeRules` accepts every
valid `LocalTime`, including seconds and nanoseconds; configure a step if the
form needs a grid. Do not mirror either field into a parallel page-model
string or typed value.

After a framework upgrade, if a time control passes `min`, `max`, or `step`
through `attrs`, follow `UPGRADING-TIME-ATTRS.md` beside `SKILL.md`.

After a framework upgrade, if `form.set`, `MoneyInput` or
`FormUi.money` no longer compile, or a prefilled price has the wrong units,
follow `UPGRADING-MONEY-DRAFTS.md` beside `SKILL.md`.

After a framework upgrade, if FormUi.time direct-child, sibling/peer styles or DOM traversal
stop finding the input or its alert, follow `UPGRADING-TIME-WRAPPERS.md` beside `SKILL.md`.

After a framework upgrade, if MoneyInput or FormUi.money spacing, sibling/peer
styles or direct-child selectors stop working, follow `UPGRADING-MONEY-WRAPPERS.md` beside `SKILL.md`.

After a framework upgrade, if `registerNumber`, `withNumberRules`,
`NumberRules` or `NumberRuleEvaluator` no longer compiles, follow `UPGRADING-SCHEMA-NUMBERS.md` beside `SKILL.md`.

After a framework upgrade, if a duration field reports `INVALID_DURATION`,
`PositiveDuration.minutes` no longer compiles, or `marcel app verify` expects a
`marcel.values.NonNegativeDuration` or `marcel.values.PositiveDuration` where the app has a
`Long`, follow `UPGRADING-DURATIONS.md` beside `SKILL.md`.

After a framework upgrade, if an `Instant` form field reports `INVALID_DATE_TIME`
for an epoch-milliseconds draft, or shows epoch digits instead of a date and time,
follow `UPGRADING-DATETIME-DRAFTS.md` beside `SKILL.md`.

## Selects in command forms

`FormUi.select` takes a `NonEmptyList` of choices typed as the field's value:
`SelectOption(member.userId, member.name)` for a `RefTo[User]` field, an enum
case for an enum field. An optional field takes the type inside its `Option`.
Label the blank entry with `placeholder`, never with a `""`-valued choice. The
blank entry clears an optional field; pass `canClear = false` to keep an
optional field from being cleared.

A select field's value is one of the enabled choices, or blank. A value
missing from the choices, even the schema default or an edit form's row value,
shows the placeholder as a rejected selection until the user chooses again.
Compute the choices in one function and pass its result twice: to
`FormUi.select` in the view, and to `form.submit(_.field, choices)` in the
update. That `submit` refuses a value missing from the choices with a field
error and sends no command. Plain `form.submit` checks nothing about choices,
so a form with a select always submits with its choices.

The page decides each state of the choices before it calls either one. Data
loading (a live query `Pending`) and an empty list (`NonEmptyList.fromList`
returning `None`) are the page's branches, not the select's. Every action
backed by a choice list needs a message for the empty case. Cover it with a
scenario test whose setup leaves no candidate (`tests` skill).

A select over an editable field of the row (an assignee that is not the
owner field, a task's category) belongs to an edit form over a patch. Build
its choices from the row the form binds, read from the same `db`. With no other candidate, show a message and no form. Otherwise
the choices hold the row's current value, labelled for a former member when
it is no longer a candidate, and a Save without another choice emits nothing.

<!-- compile-check-js -->
```scala
import cats.data.NonEmptyList

object EditTaskAssignee:
  final case class Model(
      taskId: RefTo[TeamTask],
      assign: CommandFormHandle[Schema, AuthContext, AssignTaskCommand]
  )

  def init(taskId: RefTo[TeamTask]): Model =
    Model(taskId, AssignTaskCommand.form.editing(_.task, taskId))

  val assignee = FormPath.within[AssignTaskCommand](_.task)(_.assigneeId)

  enum Msg:
    case AssigneeChosen(observation: Select.Observation[String])
    case Save

  def assignees(
      roster: List[RosterMember],
      task: TeamTask
  ): Option[NonEmptyList[SelectOption[RefTo[User]]]] =
    val currentLabel = roster.find(_.userId == task.assigneeId).fold("A former member")(_.name)
    val others = roster.filterNot(_.userId == task.assigneeId)
    NonEmptyList
      .fromList(others.map(member => SelectOption(member.userId, member.name)))
      .map(SelectOption(task.assigneeId, currentLabel) :: _)

  def team(task: TeamTask): Live[List[RosterMember]] =
    TeamRosterQuery.watch(TeamRosterQuery(task.teamId))

  def view(model: Model, db: Db): Html[Msg] =
    (model.assign.bind(db), model.taskId.resolve(using db)) match
      case (SliceOne.Found(form), Some(task)) =>
        team(task).fold[Html[Msg]](p(text("Loading the team…"))) { roster =>
          assignees(roster, task) match
            case None => p(text("No other team member can take this task."))
            case Some(choices) =>
              Html.form(onSubmit(Msg.Save))(
                FormUi.selectPath(
                  form,
                  assignee,
                  choices,
                  required = true,
                  onInput = Msg.AssigneeChosen(_)
                ),
                FormUi.fieldErrorsPath(form, assignee),
                FormUi.submitButton(form, idle = "Save", busy = "Saving…")
              )
        }
      case (SliceOne.Absent, _) => p(text("This task is no longer available."))
      case _ => p(text("Loading…"))

  def update(model: Model, db: Db, msg: Msg): (Model, PageEffect[Msg, Schema, AuthContext]) =
    (model.assign.bind(db), model.taskId.resolve(using db)) match
      case (SliceOne.Found(form), Some(task)) =>
        msg match
          case Msg.AssigneeChosen(observation) =>
            (model.copy(assign = form.setSelectInput(assignee, observation)), PageEffect.None)
          case Msg.Save =>
            val roster = team(task).fold(List.empty[RosterMember])(identity)
            assignees(roster, task) match
              case Some(choices) =>
                val offered = NonEmptyList.one(form.choicesFor(assignee, choices))
                val (assign, effect) = form.submit(offered)
                (model.copy(assign = assign), effect)
              case None => (model, PageEffect.None)
      case _ => (model, PageEffect.None)
```

Reassigning the row's owner or moving it to another lifecycle state is its
own command, never a patch: the owner field and the lifecycle status never go
in a shape. Its form starts that field blank and shows the current value as
text outside the select; never prefill the value it replaces. Filter the
candidates before `NonEmptyList.fromList` so the current value is never a
choice; filtering the resulting `Option` keeps it whenever another candidate
exists:

<!-- compile-check-js -->
```scala
import cats.data.NonEmptyList

object TransferTask:
  def otherOwners(
      roster: List[RosterMember],
      currentOwner: RefTo[User]
  ): Option[NonEmptyList[SelectOption[RefTo[User]]]] =
    NonEmptyList.fromList(
      roster
        .filterNot(_.userId == currentOwner)
        .map(member => SelectOption(member.userId, member.name))
    )
```

A form with more than one select passes each field's choices, built with
`form.choicesFor`:
`form.submit(NonEmptyList.of(form.choicesFor(_.assigneeId, assignees),
form.choicesFor(_.reviewerId, reviewers)))`. With an actor check, pass
`actor, db, authContext` after the choices.

After a framework upgrade, if `FormUi.select` needs a `NonEmptyList` of typed
choices, or `unavailableLabel` or `FormUi.enumOptions` no longer exists,
follow `UPGRADING-SELECT-CHOICES.md` beside `SKILL.md`.

For an enum field, `FormUi.enumChoices(form, _.status)` lists every case with
its translated label, typed as the enum; pass the same value to `submit`.
`FormUi.select` reports a `Select.Observation[String]` carrying a typed choice
or the browser's required-field rejection. In the page update, apply it to
the current handle with `form.setSelectInput(_.status, observation)`. A native
required-field rejection updates feedback and leaves the draft intact.
`SelectError.InvalidSelection` remains a field error and blocks submission
until the user chooses again. Keep
`FormUi.fieldErrors(form, _.status)` beside the control. Standalone `Select`
keeps `Select.State` with `onChange` and a plain `List` of options, since an
empty filter is valid, and renders its own translated error when that state
is `Left`.

A command-args field typed as a Scala 3 `enum` (with `derives EnumCodec`
on the enum) keeps its enum type end-to-end — the form derives a
`FieldDef.Enum` (a select over the case names), the wire carries the case
name, and the value decodes straight back to the enum. Don't downgrade an
enum to `Int`/`String` just to get a form field; model it as the enum.
