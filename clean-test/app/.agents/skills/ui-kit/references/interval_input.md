# IntervalInput

Public API: `IntervalInputEvent`, `DateTimeIntervalInput`, `DateIntervalInput`, `MonthIntervalInput`, `TimeOfDayIntervalInput`.

Source of truth: `framework/js/ui/IntervalInput.scala`. For exact signatures, read `framework/api-cheatsheet/typed-inputs.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

Start and end local date-time controls for a `DateTimeInterval`, read in `AppTime.zone`.

Every interval control is a fieldset whose legend is the required `label`, so it needs no
separate `Label`. `elemId` (default: the field name) is the fieldset id; the ends are
`<elemId>-start` and `<elemId>-end`, and pass the same `elemId` to `FormUi.fieldErrors`.

Command forms render `FormUi.dateTimeInterval`, apply events with `setDateTimeIntervalInput` and
show the field's single error with `FormUi.fieldErrors`. Both ends empty is a missing value; one
empty end, an unreadable end, or an end not after the start is a field error.

```scala
FormUi.dateTimeInterval(
  model.form,
  _.period,
  label = t(Copy.period),
  onInput = Msg.PeriodChanged.apply
)
```

Start and end day controls for a `DateInterval.Inclusive` or `DateInterval.Exclusive`.

The field's type says which day the second control takes. For `Inclusive` the person enters the
last day, so a single day repeats the date; for `Exclusive` they enter the day the interval
ends, which must come after the start. Command forms render `FormUi.dateInterval`, apply events
with `setDateIntervalInput` and show the field's single error with `FormUi.fieldErrors`.

```scala
FormUi.dateInterval(
  model.form,
  _.days,
  label = t(Copy.days),
  onInput = Msg.DaysChanged.apply
)
```

Start and end month controls for a `MonthInterval.Inclusive` or `MonthInterval.Exclusive`.

The field's type says which month the second control takes: the last month for `Inclusive`, the
month the interval ends for `Exclusive`. Command forms render `FormUi.monthInterval`, apply
events with `setMonthIntervalInput` and show the field's single error with `FormUi.fieldErrors`.

```scala
FormUi.monthInterval(
  model.form,
  _.months,
  label = t(Copy.months),
  onInput = Msg.MonthsChanged.apply
)
```

Start and end time controls for a `TimeOfDayInterval`.

An end before the start ends the next day, and the control says so under the times; equal times
are a field error. Command forms render `FormUi.timeOfDayInterval`, apply events with
`setTimeOfDayIntervalInput` and show the field's single error with `FormUi.fieldErrors`.

```scala
FormUi.timeOfDayInterval(
  model.form,
  _.hours,
  label = t(Copy.hours),
  onInput = Msg.HoursChanged.apply
)
```
