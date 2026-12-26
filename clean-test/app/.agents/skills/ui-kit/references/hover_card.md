# HoverCard

Public API: `HoverCard`, `HoverCardTrigger`, `HoverCardContent`.

Source of truth: `framework/js/ui/HoverCard.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn HoverCard (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture difference:
shadcn uses Radix HoverCard (state + delays). We use CSS-only `group-hover` /
`group-focus-within` for richer content than Tooltip. Closed-state classes mirror upstream
(`w-64`, `bg-popover`, etc.).

```scala
HoverCard()(
  HoverCardTrigger()(
    Link(AppRoutes.table.urlFor[Page.UserProfile](u.id), "underline")(text(u.name))
  ),
  HoverCardContent(side = Side.Bottom)(
    div(_class := "flex items-center gap-3")(
      Avatar()(AvatarFallback()(text(u.initials))),
      div()(
        div(_class := "text-label")(text(u.name)),
        div(_class := "text-body text-muted-foreground")(text(u.email))
      )
    )
  )
)
```

Caveats: content always in DOM (just hidden); no touch behavior; no open delay. For
controlled-open or delay, use `Popover` with explicit state.
