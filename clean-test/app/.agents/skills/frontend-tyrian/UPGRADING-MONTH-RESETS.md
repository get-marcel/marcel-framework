# Month resets in framework 65.0.0

Month reset replaces the native input even when its wire value is unchanged.
Native observations and unrelated field changes preserve the input and focus.
Assignments of initial state still compile but do not express a new reset.

For a reset of the same field or form, replace assignments of `MonthInput.State.empty`,
a cached initial state, a new `MonthInput.State`, or a fresh command form with reset
on the current owner. A standalone reset clears unless given an explicit
`Option[YearMonth]`.

A form reset restores its configured initial drafts; missing fields use schema
defaults. `spec.form` starts from schema defaults. Values seeded with `setValue`
are editing values, not reset initialization. To discard edits to the same record,
reset the current form and reapply all saved field values, as below. For another
record, initialize a new owner with that record's values and a rendered container
keyed by that record's identity. Resetting the previous owner does not load it.

`MonthInput.State` equality includes native input identity. Compare `state.draft`
when comparing editable values; reset can change identity with an unchanged draft.

<!-- compile-check-js -->
```scala
object MonthResetUpgradeExample:
  import java.time.YearMonth
  import marcel.codec.MarcelCodec
  import marcel.page.CommandFormHandle
  import marcel.ui.MonthInput

  val initialMonth: YearMonth = YearMonth.of(2026, 6)
  final case class EditArgs(competence: Option[YearMonth]) derives MarcelCodec

  def clear(currentState: MonthInput.State): MonthInput.State =
    currentState.reset()

  def restore(currentState: MonthInput.State): MonthInput.State =
    currentState.reset(Some(initialMonth))

  def discardEdits[S, C](
      currentForm: CommandFormHandle[S, C, EditArgs],
      savedArgs: EditArgs
  ): CommandFormHandle[S, C, EditArgs] =
    currentForm.reset.setValue(_.competence, savedArgs.competence)
```

Use `updated(event)` or `setMonthInput` for native observations. For explicit
programmatic replacements use the current standalone state's `reset` or the form's
`setValue`/`setDraft`; an optional clear uses `Option.empty[YearMonth]`. Direct copies
of draft/value fields retain the old native input identity.

The input now sits inside a stable `span.contents`. Supplied attributes, classes,
id, name, bounds and accessibility attributes belong to the input. Replace selectors
that require a direct-child input with its id or `[data-slot="month-input"]`.
Keep labels and field errors linked to the native input's id.

Check native partial editing followed by reset, including a second identical reset
before the next render. DOM, model and command must agree. Editing another field
must preserve partial segments and focus. Keep `.studio/app-contract.json` unchanged.
