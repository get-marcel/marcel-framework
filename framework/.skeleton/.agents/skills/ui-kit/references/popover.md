# Popover

Public API: `Popover`, `PopoverContent`.

Source of truth: `framework/js/ui/Popover.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Render conditionally on `m.filterOpen`. Wrap the trigger and popover in a `relative` div so the
popover anchors to the trigger.

```scala
div(_class := "relative inline-block")(
  Button(onClick = Some(Msg.ToggleFilter))(text("Filter")),
  if m.filterOpen then
    Popover(onClose = Msg.CloseFilter)(
      PopoverContent()(
        div(_class := "flex flex-col gap-3")(
          Label()(text("Search")),
          Input(m.query, "query", placeholder = "...", onInput = Some(Msg.QueryChanged(_)))
        )
      )
    )
  else Html.empty
)
```
