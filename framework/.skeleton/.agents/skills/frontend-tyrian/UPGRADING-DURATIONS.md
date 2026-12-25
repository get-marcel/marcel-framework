# Durations in framework 100.0.0

A duration is now an amount of time in whole milliseconds, with no unit.
`PositiveDuration` and the new `NonNegativeDuration` encode as integer
milliseconds and build with `ofMillis`, `ofMinutes`, `ofHours`, `ofDays` or
`from`. A contract `duration` field is one of the two, never a `Long`. Stored
values are not converted.

1. Replace each `.minutes` read of a `PositiveDuration` with `.value`, a
   `FiniteDuration`, or `.millis`.
2. Change each field, argument or result the contract declares `duration` from
   `Long` to the type `marcel app verify` names, `PositiveDuration` or
   `NonNegativeDuration` from `marcel.values`. Build values with the constructor for the
   unit the code already counts, such as `NonNegativeDuration.ofMinutes(15)`.
3. A duration field no longer compiles with `FormUi.input`, `FormUi.number`,
   `setInput`, `setDraft` or `registerNumber`. Remove its `registerNumber` and
   `withNumberRules` calls. Render it with
   `FormUi.duration(form, _.length, DurationUnit.Minutes, onInput = ...)`,
   picking the unit the label names, and apply the observation with
   `currentForm.setDurationInput`. Initialize it with `form.setValue`.
4. Replace hand-written duration text, such as `s"$minutes min"`, with
   `fmt.duration(length.value)`.
5. Verify that a prefilled duration shows in the page's unit and that `1,5`
   hours submits 90 minutes. Keep `.studio/app-contract.json` unchanged.
