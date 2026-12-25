package marcel.ui

import marcel.routes.{InternalUrl, PageCase}
import marcel.page.{Link, NavLink}
import marcel.i18n.{t, FrameworkCopy}
import marcel.ui.Internal.boolAttr
import tyrian.*
import tyrian.Html
import tyrian.Html.*

enum SidebarState:
  case Expanded, Collapsed, IconRail
  def wire: String = this match
    case SidebarState.Expanded => "expanded"
    case SidebarState.Collapsed => "collapsed"
    case SidebarState.IconRail => "icon-rail"

enum SidebarSide:
  case Left, Right
  def wire: String = this match
    case SidebarSide.Left => "left"
    case SidebarSide.Right => "right"

enum SidebarMenuButtonSize:
  case Default, Sm, Lg
  def wire: String = this match
    case SidebarMenuButtonSize.Default => "default"
    case SidebarMenuButtonSize.Sm => "sm"
    case SidebarMenuButtonSize.Lg => "lg"

/** shadcn Sidebar (v4 — new-york-v4 registry, fetched 2026-05-13).
  *
  * Architecture differences from upstream:
  *   - shadcn uses a `SidebarProvider` React context that owns open/collapsed state + a cookie that
  *     remembers it across page loads + a `useIsMobile` hook that swaps in a `Sheet` overlay. We
  *     render layout only; the page Model owns `sidebarState: SidebarState`, persistence is the
  *     page's call, and mobile overlay is left for the consumer to add via the existing `Sheet`
  *     component if needed.
  *   - Upstream supports three `collapsible` modes (`offcanvas` / `icon` / `none`); v1 supports
  *     only `offcanvas` — collapsed = `w-0` slide-out. Icon-rail mode is deferred (needs
  *     `[&>span]:hidden` when collapsed + `w-12` rail, which we can add when an app needs it).
  *   - No `SidebarRail` drag-to-resize, no `SidebarMenuSkeleton`, no `SidebarMenuAction` /
  *     `SidebarMenuBadge` floating buttons. Add them when an app pushes the need.
  *
  * The standard 2-column layout looks like:
  *
  * ```scala
  * case class Model(sidebarOpen: Boolean = true, ...)
  *
  * enum Msg:
  *   case ToggleSidebar
  *   case GoHome, GoSettings
  *
  * val state =
  *   if m.sidebarOpen then SidebarState.Expanded else SidebarState.Collapsed
  *
  * SidebarProvider()(
  *   Sidebar(state = state)(
  *     SidebarHeader()(div(_class := "px-2 text-section")(text("Marcel"))),
  *     SidebarContent()(
  *       SidebarGroup()(
  *         SidebarGroupLabel()(text("Workspace")),
  *         SidebarGroupContent()(
  *           SidebarMenu()(
  *             SidebarMenuItem()(
  *               SidebarMenuButton(
  *                 isActive = true,
  *                 onClick = Some(Msg.GoHome)
  *               )(text("Home"))
  *             ),
  *             SidebarMenuItem()(
  *               SidebarMenuButton(onClick = Some(Msg.GoSettings))(
  *                 text("Settings")
  *               ),
  *               SidebarMenuSub()(
  *                 SidebarMenuSubItem()(
  *                   SidebarMenuSubLink(AppRoutes.table.urlFor[Page.Profile], currentUrl)(
  *                     text("Profile")
  *                   )
  *                 )
  *               )
  *             )
  *           )
  *         )
  *       )
  *     ),
  *     SidebarFooter()(div(_class := "px-2 text-caption")(text("v0.1")))
  *   ),
  *   SidebarInset()(
  *     div(_class := "flex h-12 items-center gap-2 border-b px-2")(
  *       SidebarTrigger(onClick = Msg.ToggleSidebar)
  *     ),
  *     div(_class := "p-4")(text("Main content"))
  *   )
  * )
  * ```
  *
  * `SidebarMenuSubLink` is active (`data-active`, `aria-current`) exactly as `NavLink` is.
  * `SidebarMenuSubButton(onClick = msg, isActive = ...)` is the same item for a message that stays
  * on the page, such as a filter.
  */
object SidebarProvider:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"flex min-h-svh w-full $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-wrapper")
      ) ++ attrs)*
    )(content*)

object Sidebar:
  def apply[M](
      state: SidebarState = SidebarState.Expanded,
      side: SidebarSide = SidebarSide.Left,
      width: String = "w-64",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val borderCls = side match
      case SidebarSide.Left => "border-r"
      case SidebarSide.Right => "border-l"
    val (effectiveWidth, overflow) = state match
      case SidebarState.Expanded => (width, "")
      case SidebarState.Collapsed => ("w-0", "overflow-hidden")
      case SidebarState.IconRail => ("w-14", "overflow-hidden")
    val collapsible = state match
      case SidebarState.IconRail => "icon"
      case _ => "offcanvas"
    val classes =
      s"group/sidebar flex h-svh flex-col bg-sidebar text-sidebar-foreground $borderCls " +
        s"transition-[width] duration-200 ease-linear $effectiveWidth $overflow $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar"),
        attribute("data-state", state.wire),
        attribute("data-side", side.wire),
        attribute("data-collapsible", collapsible)
      ) ++ attrs)*
    )(content*)

object SidebarHeader:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"flex flex-col gap-2 p-2 $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-header")
      ) ++ attrs)*
    )(content*)

object SidebarContent:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"flex min-h-0 flex-1 flex-col gap-2 overflow-auto $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-content")
      ) ++ attrs)*
    )(content*)

object SidebarFooter:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"flex flex-col gap-2 p-2 $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-footer")
      ) ++ attrs)*
    )(content*)

object SidebarSeparator:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil): Html[M] =
    val classes = s"mx-2 h-px bg-sidebar-border $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-separator"),
        attribute("role", "separator")
      ) ++ attrs)*
    )()

/** A logical section inside `SidebarContent`. Wraps a `SidebarGroupLabel` + `SidebarGroupContent`
  * (e.g. "Workspace" group with its own menu, "Account" group with another).
  */
object SidebarGroup:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"relative flex w-full min-w-0 flex-col p-2 $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-group")
      ) ++ attrs)*
    )(content*)

object SidebarGroupLabel:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes =
      s"flex h-8 shrink-0 items-center rounded-md px-2 text-caption " +
        s"text-sidebar-foreground/70 outline-hidden " +
        s"group-data-[collapsible=icon]/sidebar:hidden $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-group-label")
      ) ++ attrs)*
    )(content*)

object SidebarGroupContent:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"w-full text-body $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-group-content")
      ) ++ attrs)*
    )(content*)

object SidebarMenu:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      items: Elem[M]*
  ): Html[M] =
    val classes = s"flex w-full min-w-0 flex-col gap-1 $cls"
    ul(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-menu")
      ) ++ attrs)*
    )(items*)

object SidebarMenuItem:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"relative $cls"
    li(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-menu-item")
      ) ++ attrs)*
    )(content*)

object SidebarMenuButton:
  private def sizeClass(s: SidebarMenuButtonSize): String = s match
    case SidebarMenuButtonSize.Default => "h-8 text-label"
    case SidebarMenuButtonSize.Sm => "h-7 text-caption"
    case SidebarMenuButtonSize.Lg => "h-12 text-label"

  private val base =
    "flex w-full items-center gap-2 overflow-hidden rounded-md p-2 text-left " +
      "outline-hidden transition-[width,height,padding] " +
      "hover:bg-sidebar-accent hover:text-sidebar-accent-foreground " +
      "focus-visible:ring-2 focus-visible:ring-sidebar-ring " +
      "active:bg-sidebar-accent active:text-sidebar-accent-foreground " +
      "disabled:pointer-events-none disabled:opacity-50 " +
      "aria-disabled:pointer-events-none aria-disabled:opacity-50 " +
      "data-[active=true]:bg-sidebar-accent " +
      "data-[active=true]:text-sidebar-accent-foreground " +
      "[&>span:last-child]:truncate [&>svg]:size-4 [&>svg]:shrink-0 " +
      // Icon-rail mode: parent Sidebar has data-collapsible=icon, so hide label spans and
      // shrink button to icon-only square. Children should be ordered: icon first, label span last.
      "group-data-[collapsible=icon]/sidebar:size-9 " +
      "group-data-[collapsible=icon]/sidebar:justify-center " +
      "group-data-[collapsible=icon]/sidebar:p-2 " +
      "group-data-[collapsible=icon]/sidebar:[&>span]:hidden"

  def apply[M](
      isActive: Boolean = false,
      size: SidebarMenuButtonSize = SidebarMenuButtonSize.Default,
      disabled: Boolean = false,
      cls: String = "",
      onClick: Option[M] = None,
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"$base ${sizeClass(size)} $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        `type` := "button",
        attribute("data-slot", "sidebar-menu-button"),
        attribute("data-size", size.wire),
        attribute("data-active", isActive.toString)
      ) ++
        boolAttr(disabled, "disabled") ++
        onClick.toList.map(m => Html.onClick(m)) ++
        attrs
    button(built*)(content*)

object SidebarMenuSub:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      items: Elem[M]*
  ): Html[M] =
    val classes =
      s"mx-3.5 flex min-w-0 translate-x-px flex-col gap-1 border-l border-sidebar-border " +
        s"px-2.5 py-0.5 group-data-[collapsible=icon]/sidebar:hidden $cls"
    ul(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-menu-sub")
      ) ++ attrs)*
    )(items*)

object SidebarMenuSubItem:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"relative $cls"
    li(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-menu-sub-item")
      ) ++ attrs)*
    )(content*)

object SidebarMenuSubButton:
  def apply[M](
      onClick: M,
      isActive: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val built: List[Attr[M]] =
      List(
        _class := SidebarMenuSubItemStyle.classes(s"w-full text-left $cls"),
        `type` := "button",
        Html.onClick(onClick)
      ) ++ SidebarMenuSubItemStyle.stateAttributes(isActive) ++ attrs
    button(built*)(content*)

object SidebarMenuSubLink:
  def apply[M](
      to: InternalUrl,
      currentUrl: Option[InternalUrl],
      alsoActiveOn: List[PageCase] = Nil,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val isActive = NavLink.isCurrent(to, currentUrl, alsoActiveOn)
    val ariaCurrent = Option.when(isActive)(attribute("aria-current", "page")).toList
    Link(
      to,
      SidebarMenuSubItemStyle.classes(cls),
      SidebarMenuSubItemStyle.stateAttributes(isActive) ++ ariaCurrent ++ attrs
    )(content*)

private object SidebarMenuSubItemStyle:
  private val base =
    "flex h-7 min-w-0 -translate-x-px items-center gap-2 overflow-hidden rounded-md px-2 " +
      "text-sidebar-foreground outline-hidden " +
      "hover:bg-sidebar-accent hover:text-sidebar-accent-foreground " +
      "focus-visible:ring-2 focus-visible:ring-sidebar-ring " +
      "active:bg-sidebar-accent active:text-sidebar-accent-foreground " +
      "disabled:pointer-events-none disabled:opacity-50 " +
      "data-[active=true]:bg-sidebar-accent data-[active=true]:text-sidebar-accent-foreground " +
      "[&>span:last-child]:truncate [&>svg]:size-4 [&>svg]:shrink-0"

  def classes(cls: String): String = ClassNames(s"$base text-body $cls")

  def stateAttributes[M](isActive: Boolean): List[Attr[M]] =
    List(
      attribute("data-slot", "sidebar-menu-sub-button"),
      attribute("data-active", isActive.toString)
    )

/** Toggle button that flips `Sidebar`'s expanded ↔ collapsed state. Pass the page `Msg` that flips
  * `sidebarOpen`. Styled as a ghost icon-button.
  */
object SidebarTrigger:
  def apply[M](
      onClick: M,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    Button(
      variant = ButtonVariant.Ghost,
      size = ButtonSize.IconSm,
      onClick = Some(onClick),
      cls = cls,
      attrs = List(
        attribute("data-slot", "sidebar-trigger"),
        attribute("aria-label", t(FrameworkCopy.toggleSidebar))
      ) ++ attrs
    )(text("☰"))

/** Main content column that sits next to a `Sidebar`. Use as the second child of `SidebarProvider`.
  * Flex-grows to fill remaining width.
  */
object SidebarInset:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"relative flex w-full flex-1 flex-col bg-background $cls"
    tag("main")(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sidebar-inset")
      ) ++ attrs)*
    )(content*)
