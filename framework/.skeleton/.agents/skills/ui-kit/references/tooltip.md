# Tooltip

Public API: `Tooltip`.

Source of truth: `framework/js/ui/Tooltip.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Tooltip (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture difference: shadcn
uses Radix Tooltip (Portal + state-driven open). We use CSS-only `group-hover` /
`group-focus-within` so there's no state to track per page. Tooltip content classes mirror the
upstream closed-state look (bg-foreground, text-background, etc.).

```scala
Tooltip(content = "Save the form")(
  Button(size = ButtonSize.IconSm, attrs = List(attribute("aria-label", "Save")))(text("💾"))
)
```

Caveats: no touch-device behavior (no hover); no delay; content is always in DOM. For
controlled-open / rich content use `HoverCard` (CSS-only too) or `Popover` (state-driven).
