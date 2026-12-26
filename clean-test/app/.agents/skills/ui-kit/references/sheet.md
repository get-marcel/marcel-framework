# Sheet

Public API: `Sheet`, `SheetHeader`, `SheetFooter`, `SheetTitle`, `SheetDescription`, `SheetContent`.

Source of truth: `framework/js/ui/Sheet.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Sheet (v4 — new-york-v4 registry, fetched 2026-05-13). State-as-prop architecture (no
Radix Trigger/Portal — render conditionally on `m.sheetOpen`).

The `side` param uses the shared `marcel.ui.Side` enum — same one Tooltip/HoverCard read.

```scala
if m.editOpen then
  Sheet(side = Side.Right, onClose = Msg.CloseEdit)(
    SheetHeader()(
      SheetTitle()(text("Edit profile")),
      SheetDescription()(text("Update name and avatar."))
    ),
    div(_class := "px-4 py-4 space-y-4")( /* fields */ ),
    SheetFooter()(
      Button(onClick = Some(Msg.SaveEdit))(text("Save"))
    )
  )
else Html.empty
```
