# DateInput

Public API: `DateInput`, `MonthInput`, `DateTimeInput`.

Source of truth: `framework/js/ui/DateInput.scala`. For exact signatures, read `framework/api-cheatsheet/typed-inputs.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

Native date control with translated inline errors and preserved browser editing state.

Apply each `Event` to the current `State`. Native editing stays quiet; Enter and blur show
current required, date, and bounds failures. Command forms render `FormUi.date`, apply events
with `setDateInput`, and configure `withDateBounds`, which submit rechecks. Keep input handling
free of side effects because browsers emit provisional values per keystroke. Initialize with
`State.empty`; clear the current state with `state.reset()` or restore a date with
`state.reset(Some(initialDate))`. Command forms use `form.reset`. The native input sits inside a
stable `span.contents`; supplied attributes and the accessible id belong to the input. Use
`DatePicker` when the design needs a custom calendar; native dates have no placeholder. Declare
`dueDate = copy("Due date")` in `app.Copy` and include it in `Copy.definitions` for the
accessible name below.

```scala
import marcel.core.AppTime
import marcel.forms.DateBounds
import app.Copy
import marcel.i18n.t

case class Model(dueDate: DateInput.State = DateInput.State.empty)
enum Msg:
  case DueDateChanged(event: DateInput.Event)

def update(model: Model, event: DateInput.Event): Model =
  model.copy(dueDate = model.dueDate.updated(event))

val bounds = DateBounds(max = Some(AppTime.today()))
DateInput(
  model.dueDate,
  Msg.DueDateChanged.apply,
  elemId = "due-date",
  ariaLabel = t(Copy.dueDate),
  bounds = bounds
)
```

Native month control with translated errors and preserved browser editing state.

Apply each `Event` to the current `State`. Editing stays quiet; Enter and blur check current
required, month and bounds rules. Command forms use `FormUi.month`, `setMonthInput` and
`withMonthBounds`; submit also checks the complete record. Initialize with `State.empty` and
replace the current native value with `state.reset()` or `state.reset(Some(initialMonth))`.
Command forms use `form.reset`. The input sits inside a stable `span.contents`; supplied
attributes and accessible id belong to the input. Browsers without native support use strict ISO
`yyyy-MM` text. Use two `Select`s or a `DatePicker` for a custom month choice.

```scala
import java.time.YearMonth
import marcel.core.AppTime
import marcel.forms.MonthBounds

case class Model(competence: MonthInput.State = MonthInput.State.empty)
enum Msg:
  case CompetenceChanged(event: MonthInput.Event)

def update(model: Model, event: MonthInput.Event): Model =
  model.copy(competence = model.competence.updated(event))

val currentMonth = YearMonth.from(AppTime.today())
MonthInput(
  value = model.competence,
  onChange = Msg.CompetenceChanged.apply,
  bounds = MonthBounds(max = Some(currentMonth)),
  elemId = "competence"
)
```

Native date-and-time control for an `Instant`, entered and shown as local date and time in
`AppTime.zone`, with translated inline errors and preserved browser editing state.

Apply each `Event` to the current `State`. Native editing stays quiet; Enter and blur show
current required and date-time failures. Command forms render `FormUi.dateTime` and apply events
with `setDateTimeInput`. Initialize with `State.empty`; clear with `state.reset()` or restore an
instant with `state.reset(Some(startsAt))`. The native input sits inside a stable
`span.contents`; supplied attributes and the accessible id belong to the input.

```scala
case class Model(startsAt: DateTimeInput.State = DateTimeInput.State.empty)
enum Msg:
  case StartsAtChanged(event: DateTimeInput.Event)

def update(model: Model, event: DateTimeInput.Event): Model =
  model.copy(startsAt = model.startsAt.updated(event))

DateTimeInput(model.startsAt, Msg.StartsAtChanged.apply, "starts-at", isRequired = true)
```
