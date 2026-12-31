# Button

Public API: `ButtonVariant`, `ButtonSize`, `ButtonType`, `Button`.

Source of truth: `framework/js/ui/Button.scala`. For exact signatures, read `framework/api-cheatsheet/ui.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

A native `<button>`. `disabled = true` sets the native `disabled` attribute, so clicks are
ignored. For a "visually disabled" look that still dispatches clicks (recommended), leave
`disabled = false` and style through `cls`. `busy = true` is for a button whose command is on
its way: it ignores clicks and sets `aria-busy` and `aria-disabled`, but keeps the keyboard
focus, which `disabled` would lose. Pass the command's pending state to it (see
`FormUi.submitButton`); it wins over `disabled`. Navigation that looks like a button uses
`ButtonLink`.

```scala
Button(variant = ButtonVariant.Outline, onClick = Some(Msg.CancelClicked))(text("Cancel"))
Button(
  variant = ButtonVariant.Destructive,
  busy = m.remove.pending,
  onClick = Some(Msg.RemoveClicked)
)(text("Delete"))
```
