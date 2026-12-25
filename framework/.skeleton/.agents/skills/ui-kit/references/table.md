# Table

Public API: `Table`, `TableHeader`, `TableBody`, `TableFooter`, `TableRow`, `TableHead`, `TableCell`, `TableCaption`.

Source of truth: `framework/js/ui/Table.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Table (v4 — new-york-v4 registry, fetched 2026-05-13). The outer `Table()` wraps
`<table>` in a `<div data-slot="table-container">` so horizontal overflow scrolls without
breaking the page layout.

```scala
import marcel.i18n.fmt

Table()(
  TableCaption()(text("Recent orders")),
  TableHeader()(
    TableRow()(
      TableHead()(text("Order")),
      TableHead()(text("Customer")),
      TableHead(cls = "text-right")(text("Total"))
    )
  ),
  TableBody()(
    TableRow()(
      TableCell(cls = "text-label")(text("#1042")),
      TableCell()(text("Alice")),
      TableCell(cls = "text-right")(text(fmt.money(8900, "BRL")))
    )
  )
)
```
