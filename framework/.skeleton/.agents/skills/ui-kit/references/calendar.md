# Calendar

Public API: `CalendarLocale`, `Calendar`.

Source of truth: `framework/js/ui/Calendar.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Month-grid calendar. Architecture difference from shadcn (which uses `react-day-picker`): this
is a minimal single-month grid with click-to-select and prev/next month navigation. No range
selection, no week numbers, no min/max constraints beyond the `disabledFn` hook.

State is external — the page Model holds:
  - `monthShown: YearMonth` (which month grid to render)
  - `selected: Option[LocalDate]` (filled cell, if any)

and emits Msgs for prev/next month nav and day selection.

```scala
import java.time.{LocalDate, YearMonth}
import marcel.core.AppTime

case class Model(
    monthShown: YearMonth = YearMonth.from(AppTime.today()),
    selected: Option[LocalDate] = None
)

enum Msg:
  case PrevMonth, NextMonth
  case SelectDay(d: LocalDate)

// update:
case Msg.PrevMonth => (m.copy(monthShown = m.monthShown.minusMonths(1)), PageEffect.None)
case Msg.NextMonth => (m.copy(monthShown = m.monthShown.plusMonths(1)), PageEffect.None)
case Msg.SelectDay(d) => (m.copy(selected = Some(d)), PageEffect.None)

// view:
Calendar(
  monthShown = m.monthShown,
  selected = m.selected,
  onPrevMonth = Msg.PrevMonth,
  onNextMonth = Msg.NextMonth,
  onSelectDay = Msg.SelectDay(_)
)
```

Grid is 6 weeks × 7 days starting on the Monday of the week containing the 1st of `monthShown`
(ISO Monday-first). Days outside `monthShown` render greyed.

In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
