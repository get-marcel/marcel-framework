package marcel.ui

import org.scalajs.dom
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** shadcn ContextMenu (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture difference:
  * shadcn uses Radix ContextMenu with a state machine + Portal. We use Tyrian's typed
  * `Event[dom.MouseEvent, M]` with `preventDefault = true` on the trigger, and the page tracks
  * `(open, x, y)` in its Model to position the menu at the cursor.
  *
  * Items reuse `DropdownMenuItem` / `DropdownMenuSeparator` / `DropdownMenuLabel` for styling —
  * there's no separate `ContextMenuItem` to remember. Both share the same content classes upstream.
  *
  * ```scala
  * case class Model(menu: Option[(Double, Double)] = None, ...)
  *
  * enum Msg:
  *   case OpenMenu(x: Double, y: Double)
  *   case CloseMenu
  *   case EditRow
  *   case DeleteRow
  *
  * ContextMenuTrigger(onOpen = (x, y) => Msg.OpenMenu(x, y))(
  *   tr(_class := "hover:bg-muted/50")(td()(text(row.name)))
  * ),
  * m.menu match
  *   case Some((x, y)) =>
  *     ContextMenu(x = x, y = y, onClose = Msg.CloseMenu)(
  *       DropdownMenuItem(onClick = Some(Msg.EditRow))(text("Edit")),
  *       DropdownMenuSeparator(),
  *       DropdownMenuItem(
  *         variant = MenuItemVariant.Destructive,
  *         onClick = Some(Msg.DeleteRow)
  *       )(text("Delete"))
  *     )
  *   case None => Html.empty
  * ```
  */
object ContextMenu:
  def apply[M](
      x: Double,
      y: Double,
      onClose: M,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes =
      s"fixed z-50 min-w-[8rem] max-h-[80vh] overflow-x-hidden overflow-y-auto rounded-md " +
        s"border bg-popover text-popover-foreground shadow-md p-1 animate-fade-zoom-in $cls"
    div(_class := "", attribute("data-slot", "context-menu"))(
      // Invisible backdrop catches outside clicks.
      div(_class := "fixed inset-0 z-40", Html.onClick(onClose))(),
      div(
        (List[Attr[M]](
          _class := ClassNames(classes),
          attribute("data-slot", "context-menu-content"),
          attribute("role", "menu"),
          attribute("style", s"top: ${y}px; left: ${x}px;")
        ) ++ attrs)*
      )(content*)
    )

object ContextMenuTrigger:
  def apply[M](
      onOpen: (Double, Double) => M,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val contextMenuAttr: Attr[M] = Event[dom.MouseEvent, M](
      name = "contextmenu",
      msg = (e: dom.MouseEvent) => onOpen(e.clientX, e.clientY),
      preventDefault = true,
      stopPropagation = false,
      stopImmediatePropagation = false
    )
    val classes = cls.trim
    val built: List[Attr[M]] =
      (if classes.nonEmpty then List[Attr[M]](_class := ClassNames(classes)) else Nil) ++
        List(attribute("data-slot", "context-menu-trigger"), contextMenuAttr) ++ attrs
    div(built*)(content*)
