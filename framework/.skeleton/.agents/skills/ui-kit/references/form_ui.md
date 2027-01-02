# FormUi

Public API: `SelectChoice`, `EnumField`, `FormUi`.

Source of truth: `framework/js/ui/FormUi.scala`. For exact signatures, read `framework/api-cheatsheet/form-fields.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

Bind command-form drafts, field identity, accessible errors and submitting state.

Form text controls display a configured String default when no raw draft is stored. Explicit
empty and invalid drafts win. Rendering leaves draft, reset seeds and validation state
unchanged. Apply `input`, `phone` and `textarea` observations with the current form's
`setInput`. Programmatic `setDraft`/`setValue` and `reset` replace the editor.

Money observations also use `setInput`; typed money initialization uses `setValue`.
`fieldErrors` renders a linked assertive alert, or a description only for screen readers when
another field of the same refusal shows the message; `formErrors` announces form-level feedback.
`sliderPath` includes its own field alert and takes `setSliderInput` observations.
`submitButton` ignores clicks and sets `aria-busy` while submitting, with a spinner and the
supplied busy label. Submitting keeps the keyboard focus, and a refusal moves it to the first
field with an error. Color, file, slider and select controls are disabled while submitting, so
they lose the focus and get it back afterwards. On the other controls,
`shouldDisableWhenSubmitting = true` means read-only, not disabled; `false` keeps the control
editable while the form submits.

```scala
Html.form(onSubmit(Msg.SubmitNewItem))(
  FormUi.input(
    m.newItem,
    _.name,
    placeholder = "Name",
    isRequired = true,
    onInput = Msg.SetNewItem("name", _)
  ),
  FormUi.fieldErrors(m.newItem, _.name),
  FormUi.formErrors(m.newItem),
  FormUi.submitButton(m.newItem, idle = "Save", busy = "Saving…")
)
```

Uses the phone keypad; the field's `PhoneNumber` constraint validates text on submit and on
the native `invalid` event, as in `inputPath`.

```scala
FormUi.phone(model.book, _.customerPhone, elemId = "phone", onInput = Msg.PhoneChanged.apply)
```

Bind a localized money draft without discarding invalid or incomplete text. The form's locale
controls parsing at submit; apply observations, including the browser's `invalid` check as in
`inputPath`, with `currentForm.setInput`. A raw draft `"1990"` means 1,990 major units;
initialize typed cents with `form.setValue`.

```scala
FormUi.money(
  model.createProduct,
  _.price,
  elemId = "price",
  isRequired = true,
  onInput = observation => Msg.PriceChanged(observation)
)
```

Bind a duration typed as a number in `unit`, decimals allowed in the form's locale: `1,5`
hours in pt-BR is 90 minutes, rounded to whole milliseconds. The label names the unit. A
stored value or draft in another unit shows converted. Apply observations, including the
browser's `invalid` check as in `inputPath`, with `currentForm.setDurationInput`; initialize
typed values with `form.setValue`.

```scala
FormUi.duration(
  model.createService,
  _.length,
  DurationUnit.Minutes,
  elemId = "length",
  isRequired = true,
  onInput = Msg.LengthChanged.apply
)
```

Bind a Select to the form's raw draft or schema default. Apply its result with
`CommandFormHandle.setSelectInput` so rejected selections block parsing and submission.
`required` sets native validation. The browser's rejection of a blank choice reaches `onInput`
as a validation observation. An `invalid` listener in `attrs` replaces that forwarding. The
native `select` sits in a `display: contents` wrapper. Pass native attributes in `attrs`.

The field's value, its draft or else its schema default, is one of the enabled choices or
blank. A value missing from them or disabled there shows as a rejected selection labelled like
the blank. Pass the same choices to `CommandFormHandle.submit`. It and a required field's
browser rejection refuse such a value with `INVALID_SELECT_VALUE` until the user chooses
again. Label the blank with `placeholder`: it is disabled for a required field and clears an
optional one unless `canClear` is false. A choice whose draft text is empty, such as `""` or
`RefTo("")`, or has surrounding whitespace throws `IllegalArgumentException`.

```scala
FormUi.select(
  form,
  _.assigneeId,
  others.map(member => SelectOption(member.userId, member.name)),
  placeholder = Some("Choose a team member"),
  onInput = Msg.AssigneeChosen(_)
)
```

Every case of an enum field, or of an optional one, as typed choices with translated labels.

```scala
FormUi.select(
  form,
  _.status,
  FormUi.enumChoices(form, _.status),
  onInput = Msg.StatusChosen(_)
)
```
