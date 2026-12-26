# StatusDot

Public API: `StatusDotColor`, `StatusDot`.

Source of truth: `framework/js/ui/StatusDot.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Small colored dot for status indicators (online/offline/pending/syncing/...). Inline by default
— pair with a label inside a flex container:

```scala
div(_class := "flex items-center gap-2")(
  StatusDot(color = StatusDotColor.Success),
  span()(text("Online"))
)
```

`pulse = true` adds `animate-pulse` for live/syncing states.
