# Checkbox

Public API: `Checkbox`.

Source of truth: `framework/js/ui/Checkbox.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Native checkbox. Pass `checked` and `onClick` when the page owns the selection. The input sits
in a `display: contents` wrapper. Once the browser rejects a required checkbox, the wrapper
shows a translated error, linked to the input and placed after any enclosing label. Checking the
box clears it. An `invalid` listener in `attrs` owns the feedback instead.

```scala
label(_class := "flex items-center gap-2")(
  Checkbox(checked = m.wantsUpdates, onClick = Some(Msg.UpdatesToggled)),
  text("Email me updates")
)
```

In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
