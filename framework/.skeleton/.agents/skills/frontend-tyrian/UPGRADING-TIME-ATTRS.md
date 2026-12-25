# Time constraints in framework 61.0.0

Time controls now take their `min`, `max`, and `step` from `TimeRules`, which
also checks the submitted value. A time control that still passes any of these
through `attrs` compiles, but rendering stops with an error naming `TimeRules`.

Find time controls with `attrs` containing `min`, `max`, or `step`. Move those
values into the control's `rules = TimeRules(...)`, or into
`form.withTimeRules(_.field, TimeRules(...))` for `FormUi.time`. Convert a decimal
HTML step to an exact positive `TimeStep.every(Duration)`: `step="0.001"`
becomes `TimeStep.every(Duration.ofMillis(1))`. Keep overnight `min`/`max`
windows intact. A control that relied on the browser's implicit minute grid
should set `TimeStep.Minute`; the new default is `TimeStep.Any` so existing
`LocalTime` values with seconds or nanoseconds remain valid.

Keep the typed `LocalTime` field in `.studio/app-contract.json` unchanged.
Verify that the rendered constraint and the submitted command use the same
rule, including prefills and values edited before a rule change.
