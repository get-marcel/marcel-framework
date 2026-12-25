package marcel.ui

import cats.effect.IO
import marcel.ui.Internal.boolAttr
import org.scalajs.dom
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** shadcn Menubar (v4 — new-york-v4 registry, fetched 2026-05-13).
  *
  * Architecture difference from upstream: shadcn wraps Radix `MenubarPrimitive` which manages
  * which-menu-is-open + roving-focus + arrow-key nav. We render markup only; the page Model owns
  * `openMenu: Option[String]` and dispatches `Msg.OpenMenu(key)` / `Msg.CloseMenu`.
  *
  * Each `MenubarMenu` is a `(triggerLabel, key, items)` triple — `key` identifies the menu in
  * dispatch (mirrors how `Tabs` uses a tab-key enum). Pass a Scala 3 enum if you want compile-time
  * safety.
  *
  * Deferred (until a real desktop-style app needs them): keyboard arrow nav between menus,
  * radio/checkbox menu items, sub-menus (use ContextMenu's flat list pattern for now).
  *
  * ```scala
  * case class Model(openMenu: Option[String] = None)
  *
  * enum Msg:
  *   case OpenMenu(key: String)
  *   case CloseMenu
  *   case NewFile, OpenFile, SaveFile
  *   case Undo, Redo
  *
  * Menubar()(
  *   MenubarMenu(
  *     key = "file",
  *     label = "File",
  *     isOpen = m.openMenu.contains("file"),
  *     onToggle = Msg.OpenMenu("file"),
  *     onClose = Msg.CloseMenu
  *   )(
  *     MenubarItem(onClick = Some(Msg.NewFile))(text("New")),
  *     MenubarItem(onClick = Some(Msg.OpenFile))(text("Open")),
  *     MenubarSeparator(),
  *     MenubarItem(onClick = Some(Msg.SaveFile))(text("Save"), MenubarShortcut()(text("⌘S")))
  *   ),
  *   MenubarMenu(
  *     key = "edit",
  *     label = "Edit",
  *     isOpen = m.openMenu.contains("edit"),
  *     onToggle = Msg.OpenMenu("edit"),
  *     onClose = Msg.CloseMenu
  *   )(
  *     MenubarItem(onClick = Some(Msg.Undo))(text("Undo")),
  *     MenubarItem(onClick = Some(Msg.Redo))(text("Redo"))
  *   )
  * )
  * ```
  */
object Menubar:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      menus: Elem[M]*
  ): Html[M] =
    val classes =
      s"flex h-9 items-center gap-1 rounded-md border bg-background p-1 shadow-xs $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "menubar"),
        attribute("role", "menubar")
      ) ++ attrs)*
    )(menus*)

object MenubarMenu:
  private val triggerBase =
    "flex items-center rounded-sm px-2 py-1 text-label outline-hidden select-none " +
      "focus:bg-accent focus:text-accent-foreground " +
      "data-[state=open]:bg-accent data-[state=open]:text-accent-foreground"

  private val contentBase =
    "absolute left-0 top-full z-50 mt-2 min-w-[12rem] max-h-[80vh] overflow-y-auto " +
      "rounded-md border bg-popover p-1 text-popover-foreground shadow-md animate-fade-zoom-in"

  def apply[M](
      key: String,
      label: String,
      isOpen: Boolean,
      onToggle: M,
      onClose: M,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(items: Elem[M]*): Html[M] =
    val state = if isOpen then "open" else "closed"
    div(_class := "relative", attribute("data-slot", "menubar-menu"))(
      button(
        _class := triggerBase,
        `type` := "button",
        attribute("data-slot", "menubar-trigger"),
        attribute("data-state", state),
        attribute("data-menu-key", key),
        attribute("role", "menuitem"),
        attribute("aria-haspopup", "menu"),
        attribute("aria-expanded", isOpen.toString),
        Html.onClick(onToggle)
      )(text(label)),
      if isOpen then
        div(_class := "", attribute("data-slot", "menubar-portal"))(
          // invisible backdrop captures outside clicks
          div(_class := "fixed inset-0 z-40", Html.onClick(onClose))(),
          div(
            (List[Attr[M]](
              _class := ClassNames(s"$contentBase $cls"),
              attribute("data-slot", "menubar-content"),
              attribute("data-state", state),
              attribute("role", "menu")
            ) ++ attrs)*
          )(items*)
        )
      else text("")
    )

object MenubarItem:
  private val base =
    "relative flex cursor-default items-center gap-2 rounded-sm px-2 py-1.5 text-body " +
      "outline-hidden select-none focus:bg-accent focus:text-accent-foreground " +
      "hover:bg-accent hover:text-accent-foreground " +
      "data-[disabled]:pointer-events-none data-[disabled]:opacity-50 data-[inset]:pl-8 " +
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
        attribute("data-slot", "menubar-item"),
        attribute("data-variant", variant.wire),
        attribute("role", "menuitem")
      ) ++
        boolAttr(inset, "data-inset", "true") ++
        boolAttr(disabled, "aria-disabled", "true") ++
        onClick.toList.map(m => Html.onClick(m)) ++
        attrs
    div(built*)(content*)

object MenubarSeparator:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil): Html[M] =
    val classes = s"-mx-1 my-1 h-px bg-border $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "menubar-separator"),
        attribute("role", "separator")
      ) ++ attrs)*
    )()

object MenubarLabel:
  def apply[M](
      inset: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"px-2 py-1.5 text-label data-[inset]:pl-8 $cls"
    val built: List[Attr[M]] =
      List(_class := ClassNames(classes), attribute("data-slot", "menubar-label")) ++
        boolAttr(inset, "data-inset", "true") ++
        attrs
    div(built*)(content*)

object MenubarShortcut:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"ml-auto text-caption text-muted-foreground $cls"
    span(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "menubar-shortcut")
      ) ++ attrs)*
    )(content*)

/** Subscription wiring the ← / → arrow keys to cycle between menus when one is already open. Pass
  * the ordered list of menu keys (left-to-right in the bar) and the currently-open one; the sub
  * dispatches `onOpen(prevKey)` / `onOpen(nextKey)` on Left/Right. Returns `Sub.None` when no menu
  * is open so the keydown listener doesn't fire while the user is typing elsewhere.
  *
  * ```scala
  * def subscriptions(m: Model): Sub[IO, Msg] =
  *   MenubarNav.arrowSub(
  *     keys = List("file", "edit", "view"),
  *     openKey = m.openMenu,
  *     onOpen = Msg.OpenMenu(_)
  *   )
  * ```
  */
object MenubarNav:
  def arrowSub[M](
      keys: List[String],
      openKey: Option[String],
      onOpen: String => M
  ): Sub[IO, M] =
    openKey match
      case None => Sub.None
      case Some(current) =>
        Sub.fromEvent[IO, dom.KeyboardEvent, M]("keydown", dom.window) { e =>
          val idx = keys.indexOf(current)
          if idx < 0 then None
          else
            e.key match
              case "ArrowLeft" =>
                e.preventDefault()
                Some(onOpen(keys((idx - 1 + keys.length) % keys.length)))
              case "ArrowRight" =>
                e.preventDefault()
                Some(onOpen(keys((idx + 1) % keys.length)))
              case _ => None
        }
