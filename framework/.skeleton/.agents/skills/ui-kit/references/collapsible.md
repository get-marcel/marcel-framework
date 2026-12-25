# Collapsible

Public API: `Collapsible`, `CollapsibleTrigger`, `CollapsibleContent`.

Source of truth: `framework/js/ui/Collapsible.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Single collapsible section. Like a one-item Accordion. Backed by native `<details>` /
`<summary>` so the browser owns open/closed state — no Tyrian state needed.

```scala
Collapsible(defaultOpen = false)(
  CollapsibleTrigger()(text("More options")),
  CollapsibleContent()(
    div(_class := "space-y-2 pt-2")(
      Label()(text("Notes")),
      Textarea(Input.Value.empty, "details")
    )
  )
)
```

For controlled open state (e.g. animated transitions, programmatic toggle from a button
elsewhere on the page), use plain `if m.open then div(...)` conditional render.
