# Card

Public API: `Card`, `CardHeader`, `CardTitle`, `CardDescription`, `CardAction`, `CardContent`, `CardFooter`.

Source of truth: `framework/js/ui/Card.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Card (v4 — new-york-v4 registry, fetched 2026-05-13). All sub-components render as
`<div>` (shadcn dropped the semantic h3/p tags for Title/Description). New: `CardAction`.

```scala
Card()(
  CardHeader()(
    CardTitle()(text("Project")),
    CardDescription()(text("A short blurb.")),
    CardAction()(Button(variant = ButtonVariant.Outline)(text("Edit")))
  ),
  CardContent()( /* body */ ),
  CardFooter()(Button()(text("Save")))
)
```
