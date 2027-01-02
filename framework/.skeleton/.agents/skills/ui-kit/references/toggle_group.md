# ToggleGroup

Public API: `ToggleGroup`, `ToggleGroupItem`.

Source of truth: `framework/js/ui/ToggleGroup.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn ToggleGroup (v4 — new-york-v4 registry, fetched 2026-05-13). Wraps multiple toggle
buttons. shadcn uses React Context to propagate variant/size/spacing to children — we don't have
Context in Tyrian, so each `ToggleGroupItem` carries its own variant/size (and naturally falls
through to whatever the parent visually communicates).

The shadcn `spacing` prop (with `data-[spacing=0]:first:rounded-l-md ...` for connected
pill-groups) is deferred — not common in domain tools. If needed, pass `cls = "..."` on items
directly.

```scala
ToggleGroup()(
  ToggleGroupItem(pressed = m.bold, onClick = Some(Msg.ToggleBold))(text("B")),
  ToggleGroupItem(pressed = m.italic, onClick = Some(Msg.ToggleItalic))(text("I")),
  ToggleGroupItem(pressed = m.underline, onClick = Some(Msg.ToggleUnderline))(text("U"))
)
```

In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
