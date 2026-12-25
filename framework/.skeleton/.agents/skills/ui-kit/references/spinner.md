# Spinner

Public API: `SpinnerSize`, `Spinner`.

Source of truth: `framework/js/ui/Spinner.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

CSS-only loading spinner. Sized via `SpinnerSize`; color tied to the primary token. A command
form's submit button is `FormUi.submitButton`, which already shows it; compose it with `Button`
yourself only for another async action:

```scala
Button(disabled = m.isSyncing, busy = m.isSyncing, onClick = Some(Msg.SyncClicked))(
  if m.isSyncing then Spinner(size = SpinnerSize.Sm, cls = "mr-2") else Html.empty,
  text("Sync")
)
```
