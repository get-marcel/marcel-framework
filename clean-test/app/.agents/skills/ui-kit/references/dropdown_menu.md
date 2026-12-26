# DropdownMenu

Public API: `DropdownMenu`, `DropdownMenuItem`, `DropdownMenuSeparator`, `DropdownMenuLabel`, `DropdownMenuShortcut`.

Source of truth: `framework/js/ui/DropdownMenu.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn DropdownMenu (v4 — new-york-v4 registry, fetched 2026-05-13). State-as-prop architecture
(no Radix Trigger — render conditionally on `m.menuOpen`).

Items use `data-variant=default|destructive` for the variant-aware styling, mirroring the shadcn
source. Without Radix, `focus:` / `data-[disabled]:` selectors don't fire from a state machine;
they still work for native focus + `aria-disabled`.

```scala
div(_class := "relative inline-block")(
  Button(variant = ButtonVariant.Outline, onClick = Some(Msg.ToggleMenu))(text("Actions")),
  if m.menuOpen then
    DropdownMenu(onClose = Msg.CloseMenu)(
      DropdownMenuLabel()(text("Project")),
      DropdownMenuItem(onClick = Some(Msg.Rename))(text("Rename")),
      DropdownMenuItem(onClick = Some(Msg.Duplicate))(text("Duplicate")),
      DropdownMenuSeparator(),
      DropdownMenuItem(
        variant = MenuItemVariant.Destructive,
        onClick = Some(Msg.Delete)
      )(text("Delete"))
    )
  else Html.empty
)
```
