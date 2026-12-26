# ContextMenu

Public API: `ContextMenu`, `ContextMenuTrigger`.

Source of truth: `framework/js/ui/ContextMenu.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn ContextMenu (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture difference:
shadcn uses Radix ContextMenu with a state machine + Portal. We use Tyrian's typed
`Event[dom.MouseEvent, M]` with `preventDefault = true` on the trigger, and the page tracks
`(open, x, y)` in its Model to position the menu at the cursor.

Items reuse `DropdownMenuItem` / `DropdownMenuSeparator` / `DropdownMenuLabel` for styling —
there's no separate `ContextMenuItem` to remember. Both share the same content classes upstream.

```scala
case class Model(menu: Option[(Double, Double)] = None, ...)

enum Msg:
  case OpenMenu(x: Double, y: Double)
  case CloseMenu
  case EditRow
  case DeleteRow

ContextMenuTrigger(onOpen = (x, y) => Msg.OpenMenu(x, y))(
  tr(_class := "hover:bg-muted/50")(td()(text(row.name)))
),
m.menu match
  case Some((x, y)) =>
    ContextMenu(x = x, y = y, onClose = Msg.CloseMenu)(
      DropdownMenuItem(onClick = Some(Msg.EditRow))(text("Edit")),
      DropdownMenuSeparator(),
      DropdownMenuItem(
        variant = MenuItemVariant.Destructive,
        onClick = Some(Msg.DeleteRow)
      )(text("Delete"))
    )
  case None => Html.empty
```
