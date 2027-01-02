# Toggle

Public API: `ToggleVariant`, `ToggleSize`, `Toggle`.

Source of truth: `framework/js/ui/Toggle.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Toggle (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture difference: shadcn
uses Radix Toggle (state-driven `data-state="on"|"off"`); we set `data-state` ourselves from the
`pressed` Boolean (no state machine needed).

```scala
Toggle(pressed = m.bold, onClick = Some(Msg.ToggleBold))(text("B"))
```

In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
