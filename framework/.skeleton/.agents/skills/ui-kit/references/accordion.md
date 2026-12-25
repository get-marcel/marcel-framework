# Accordion

Public API: `Accordion`, `AccordionItem`, `AccordionTrigger`, `AccordionContent`.

Source of truth: `framework/js/ui/Accordion.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Accordion (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture difference:
shadcn uses Radix Accordion with state-driven `data-state`; we use native `<details>` /
`<summary>` so the browser owns open/closed per item.

```scala
Accordion()(
  AccordionItem(defaultOpen = true)(
    AccordionTrigger()(text("How does Marcel work?")),
    AccordionContent()(text("Event-sourced, log-as-truth, …"))
  ),
  AccordionItem()(
    AccordionTrigger()(text("Where do apps live?")),
    AccordionContent()(text("~/.marcel/marcel-apps/<uuid>/"))
  )
)
```
