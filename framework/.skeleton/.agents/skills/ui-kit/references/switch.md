# Switch

Public API: `SwitchSize`, `Switch`.

Source of truth: `framework/js/ui/Switch.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Switch (v4 — new-york-v4 registry, fetched 2026-05-13). Same `<button role="switch">`
approach (no Radix needed for the static markup; we set `data-state` ourselves based on
`checked`).

State is external: pass `checked = model.someFlag` and emit `Msg.Toggle` via `onClick`. Adds a
`size: SwitchSize` param (Default / Sm) matching upstream's data-size variants.

```scala
div(_class := "flex items-center gap-2")(
  Switch(checked = m.isPublic, elemId = "is-public", onClick = Some(Msg.PublicToggled)),
  Label(htmlFor = "is-public")(text("Public"))
)
```

In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
