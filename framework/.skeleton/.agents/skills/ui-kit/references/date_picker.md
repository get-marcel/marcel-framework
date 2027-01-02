# DatePicker

Public API: `DatePicker`.

Source of truth: `framework/js/ui/DatePicker.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Date picker — Popover anchored to a button-styled trigger, containing a `Calendar`.

Same architecture as `Combobox` / `Popover`: state external (page Model holds `open`,
`monthShown`, `selected`). The trigger button shows the formatted selected date (or
`placeholder` if `None`). Clicking opens the popover with the calendar.

```scala
import java.time.{LocalDate, YearMonth}
import marcel.core.AppTime

case class Model(
    dpOpen: Boolean = false,
    dpMonth: YearMonth = YearMonth.from(AppTime.today()),
    birthday: Option[LocalDate] = None
)

enum Msg:
  case ToggleDp, CloseDp
  case DpPrevMonth, DpNextMonth
  case DpSelect(d: LocalDate)

DatePicker(
  open = m.dpOpen,
  monthShown = m.dpMonth,
  selected = m.birthday,
  onToggle = Msg.ToggleDp,
  onClose = Msg.CloseDp,
  onPrevMonth = Msg.DpPrevMonth,
  onNextMonth = Msg.DpNextMonth,
  onSelectDay = Msg.DpSelect(_)
)
```

`formatter` and `placeholder` default to the app's current locale (`fmt.date` and the translated
"Pick a date"); pass them only to deviate:

```scala
import marcel.i18n.t

// shared/Copy.scala: val weekOf = copy("Week of {date}")
DatePicker(..., formatter = d => t(Copy.weekOf, "date" -> d))
```

The page is responsible for closing the popover after selection (emit `Msg.CloseDp` from the
`DpSelect` handler if you want auto-close).

In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
