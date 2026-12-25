# ButtonLink

Public API: `ButtonLink`.

Source of truth: `framework/js/ui/ButtonLink.scala`. For exact signatures, read `framework/api-cheatsheet/ui.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

An anchor to `to` that looks like a `Button` with the same `variant` and `size`.

```scala
ButtonLink(AppRoutes.table.urlFor[Page.Orders], ButtonVariant.Outline, ButtonSize.Sm)(
  text("All orders")
)
```
