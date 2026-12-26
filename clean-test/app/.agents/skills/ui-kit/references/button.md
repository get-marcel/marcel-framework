# Button

Public API: `ButtonVariant`, `ButtonSize`, `ButtonType`, `Button`.

Source of truth: `framework/js/ui/Button.scala`. For exact signatures, read `framework/api-cheatsheet/ui.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

A native `<button>`. `disabled = true` sets the native `disabled` attribute, so clicks are
ignored. For a "visually disabled" look that still dispatches clicks (recommended), leave
`disabled = false` and style through `cls`. `busy = true` emits `aria-busy="true"`; pass the
command's pending state to reflect dispatch (see `FormUi.submitButton`). Navigation that looks
like a button uses `ButtonLink`.

```scala
Button(variant = ButtonVariant.Outline, onClick = Some(Msg.CancelClicked))(text("Cancel"))
Button(
  variant = ButtonVariant.Destructive,
  busy = m.remove.pending,
  onClick = Some(Msg.RemoveClicked)
)(text("Delete"))
```
