# Date resets in framework 64.0.0

Date reset now replaces the native input even when its wire value is unchanged.
Native editing and unrelated field changes preserve the current input and focus.
Existing assignments of initial state still compile, but do not express a new reset.

For a reset of the same field or form, replace assignments of `DateInput.State.empty`,
a cached initial state, a new `DateInput.State`, or a fresh command form with reset
on the current owner. A standalone reset clears unless given an explicit
`Option[LocalDate]`.

A form reset restores its configured initial drafts; missing fields use schema
defaults. `spec.form` starts from schema defaults. Values seeded with `setValue`
are editing values, not reset initialization. To discard edits to the same record,
reset the current form and reapply all saved field values, as below. Switching to
another record requires a new owner initialized with that record's arguments;
resetting the previous owner does not load them.

`DateInput.State` equality includes native control identity. To compare editable
values, compare `state.draft`; a reset can change identity with an unchanged draft.

<!-- compile-check-js -->
```scala
object DateResetUpgradeExample:
  import java.time.LocalDate
  import marcel.codec.MarcelCodec
  import marcel.page.CommandFormHandle
  import marcel.ui.DateInput

  val initialDate: LocalDate = LocalDate.of(2026, 6, 14)
  final case class EditArgs(day: Option[LocalDate]) derives MarcelCodec

  def clear(currentState: DateInput.State): DateInput.State =
    currentState.reset()

  def restore(currentState: DateInput.State): DateInput.State =
    currentState.reset(Some(initialDate))

  def discardEdits[S, C](
      currentForm: CommandFormHandle[S, C, EditArgs],
      savedArgs: EditArgs
  ): CommandFormHandle[S, C, EditArgs] =
    currentForm.reset.setValue(_.day, savedArgs.day)
```

For programmatic Date replacement, use the current standalone state's
`reset(Some(date))` or `reset()`. In a command form use its typed `setValue`,
including `Option.empty[LocalDate]` for an explicit optional clear. A raw form
replacement uses `setDraft`. Direct copies of draft/value fields retain the old
control identity. Continue applying native Date events with `updated` or
`setDateInput`; native observations must not invoke a replacement setter.

The native input now sits inside a stable `span.contents`. Supplied `attrs`,
`cls`, `id`, `name`, bounds and accessibility attributes still belong to the input.
Replace CSS or tests that expect the date input to be a direct child with a
selector for its id or `[data-slot="date-input"]`. Keep labels and field errors
linked to the native input's id.

Check an unobserved native partial followed by reset and a second identical reset.
The visible input and submitted value must agree; editing another field must
preserve the date's partial segments and focus. Keep `.studio/app-contract.json`
and domain validation unchanged.
