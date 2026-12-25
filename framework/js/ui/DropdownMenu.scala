package marcel.ui

import marcel.ui.Internal.boolAttr
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** shadcn DropdownMenu (v4 — new-york-v4 registry, fetched 2026-05-13). State-as-prop architecture
  * (no Radix Trigger — render conditionally on `m.menuOpen`).
  *
  * Items use `data-variant=default|destructive` for the variant-aware styling, mirroring the shadcn
  * source. Without Radix, `focus:` / `data-[disabled]:` selectors don't fire from a state machine;
  * they still work for native focus + `aria-disabled`.
  *
  * ```scala
  * div(_class := "relative inline-block")(
  *   Button(variant = ButtonVariant.Outline, onClick = Some(Msg.ToggleMenu))(text("Actions")),
  *   if m.menuOpen then
  *     DropdownMenu(onClose = Msg.CloseMenu)(
  *       DropdownMenuLabel()(text("Project")),
  *       DropdownMenuItem(onClick = Some(Msg.Rename))(text("Rename")),
  *       DropdownMenuItem(onClick = Some(Msg.Duplicate))(text("Duplicate")),
  *       DropdownMenuSeparator(),
  *       DropdownMenuItem(
  *         variant = MenuItemVariant.Destructive,
  *         onClick = Some(Msg.Delete)
  *       )(text("Delete"))
  *     )
  *   else Html.empty
  * )
  * ```
  */
object DropdownMenu:
  def apply[M](
      onClose: M,
      align: Align = Align.End,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes =
      s"absolute ${align.positionClasses} top-full z-50 mt-2 min-w-[8rem] " +
        s"max-h-[80vh] overflow-x-hidden overflow-y-auto " +
        s"rounded-md border bg-popover text-popover-foreground shadow-md p-1 " +
        s"animate-fade-zoom-in $cls"
    div(_class := "", attribute("data-slot", "dropdown-menu"))(
      // invisible backdrop
      div(_class := "fixed inset-0 z-40", Html.onClick(onClose))(),
      // menu content
      div(
        (List[Attr[M]](
          _class := ClassNames(classes),
          attribute("data-slot", "dropdown-menu-content"),
          attribute("data-align", align.wire),
          attribute("role", "menu")
        ) ++ attrs)*
      )(content*)
    )

object DropdownMenuItem:
  private val base =
    "relative flex cursor-default items-center gap-2 rounded-sm px-2 py-1.5 text-body " +
      "outline-hidden select-none focus:bg-accent focus:text-accent-foreground hover:bg-accent " +
      "hover:text-accent-foreground data-[disabled]:pointer-events-none " +
      "data-[disabled]:opacity-50 data-[inset]:pl-8 " +
      "data-[variant=destructive]:text-destructive " +
      "data-[variant=destructive]:focus:bg-destructive/10 " +
      "data-[variant=destructive]:focus:text-destructive " +
      "data-[variant=destructive]:hover:bg-destructive/10 " +
      "data-[variant=destructive]:hover:text-destructive " +
      "dark:data-[variant=destructive]:focus:bg-destructive/20 " +
      "[&_svg]:pointer-events-none [&_svg]:shrink-0 " +
      "[&_svg:not([class*='size-'])]:size-4 " +
      "[&_svg:not([class*='text-'])]:text-muted-foreground"

  def apply[M](
      variant: MenuItemVariant = MenuItemVariant.Default,
      disabled: Boolean = false,
      inset: Boolean = false,
      cls: String = "",
      onClick: Option[M] = None,
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        attribute("data-slot", "dropdown-menu-item"),
        attribute("data-variant", variant.wire),
        attribute("role", "menuitem")
      ) ++
        boolAttr(inset, "data-inset", "true") ++
        boolAttr(disabled, "aria-disabled", "true") ++
        onClick.toList.map(m => Html.onClick(m)) ++
        attrs
    div(built*)(content*)

object DropdownMenuSeparator:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil): Html[M] =
    val classes = s"-mx-1 my-1 h-px bg-border $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "dropdown-menu-separator"),
        attribute("role", "separator")
      ) ++ attrs)*
    )()

object DropdownMenuLabel:
  def apply[M](
      inset: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"px-2 py-1.5 text-label data-[inset]:pl-8 $cls"
    val built: List[Attr[M]] =
      List(_class := ClassNames(classes), attribute("data-slot", "dropdown-menu-label")) ++
        boolAttr(inset, "data-inset", "true") ++
        attrs
    div(built*)(content*)

object DropdownMenuShortcut:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"ml-auto text-caption text-muted-foreground $cls"
    span(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "dropdown-menu-shortcut")
      ) ++ attrs)*
    )(content*)
