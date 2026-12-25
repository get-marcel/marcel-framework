package marcel.ui

import marcel.ui.Internal.boolAttr
import tyrian.*
import tyrian.Html
import tyrian.Html.*

enum TabsListVariant:
  case Default, Line
  def wire: String = this match
    case TabsListVariant.Default => "default"
    case TabsListVariant.Line => "line"

/** shadcn Tabs (v4 — new-york-v4 registry, fetched 2026-05-13). State (currently active tab) is
  * external. The tab key type is generic — define an `enum TabKey` and pass cases to make typos
  * compile errors.
  *
  * ```scala
  * enum TabKey:
  *   case Account, Password
  *
  * case class Model(tab: TabKey = TabKey.Account)
  *
  * Tabs()(
  *   TabsList()(
  *     TabsTrigger(
  *       value = TabKey.Account,
  *       active = m.tab,
  *       onClick = Some(Msg.SelectTab(TabKey.Account))
  *     )(text("Account")),
  *     TabsTrigger(
  *       value = TabKey.Password,
  *       active = m.tab,
  *       onClick = Some(Msg.SelectTab(TabKey.Password))
  *     )(text("Password"))
  *   ),
  *   m.tab match
  *     case TabKey.Account => TabsContent()(text("Account body."))
  *     case TabKey.Password => TabsContent()(text("Password body."))
  * )
  * ```
  */
object Tabs:
  private val base = "group/tabs flex gap-2 data-[orientation=horizontal]:flex-col"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "tabs"),
        attribute("data-orientation", "horizontal")
      ) ++ attrs)*
    )(content*)

object TabsList:
  private val base =
    "group/tabs-list inline-flex w-fit items-center justify-center rounded-lg p-[3px] " +
      "text-muted-foreground group-data-[orientation=horizontal]/tabs:h-9 " +
      "group-data-[orientation=vertical]/tabs:h-fit " +
      "group-data-[orientation=vertical]/tabs:flex-col " +
      "data-[variant=line]:rounded-none"

  private def variantClass(v: TabsListVariant): String = v match
    case TabsListVariant.Default => "bg-muted"
    case TabsListVariant.Line => "gap-1 bg-transparent"

  def apply[M](
      variant: TabsListVariant = TabsListVariant.Default,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"$base ${variantClass(variant)} $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "tabs-list"),
        attribute("data-variant", variant.wire),
        attribute("role", "tablist")
      ) ++ attrs)*
    )(content*)

object TabsTrigger:
  // No Radix here: apply sets the data-state these classes select on.
  private val base =
    "relative inline-flex h-[calc(100%-1px)] flex-1 items-center justify-center gap-1.5 " +
      "rounded-md border border-transparent px-2 py-1 text-label whitespace-nowrap " +
      "text-foreground/60 transition-all hover:text-foreground " +
      "focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 " +
      "focus-visible:outline-1 focus-visible:outline-ring " +
      "disabled:pointer-events-none disabled:opacity-50 " +
      "group-data-[variant=default]/tabs-list:data-[state=active]:shadow-sm " +
      "group-data-[variant=line]/tabs-list:data-[state=active]:shadow-none " +
      "dark:text-muted-foreground dark:hover:text-foreground " +
      "[&_svg]:pointer-events-none [&_svg]:shrink-0 " +
      "[&_svg:not([class*='size-'])]:size-4 " +
      "data-[state=active]:bg-background data-[state=active]:text-foreground " +
      "dark:data-[state=active]:border-input dark:data-[state=active]:bg-input/30 " +
      "dark:data-[state=active]:text-foreground"

  /** `T` is the tab key type — typically an `enum TabKey` defined by the page. The trigger paints
    * itself selected when `value == active`. Using an enum (instead of strings) makes tab-key typos
    * compile errors.
    */
  def apply[M, T](
      value: T,
      active: T,
      disabled: Boolean = false,
      cls: String = "",
      onClick: Option[M] = None,
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val isActive = value == active
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        `type` := "button",
        attribute("data-slot", "tabs-trigger"),
        attribute("data-state", if isActive then "active" else "inactive"),
        attribute("role", "tab"),
        attribute("aria-selected", if isActive then "true" else "false")
      ) ++
        boolAttr(disabled, "disabled") ++
        onClick.toList.map(m => Html.onClick(m)) ++
        attrs
    button(built*)(content*)

object TabsContent:
  private val base = "flex-1 outline-none"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "tabs-content"),
        attribute("role", "tabpanel")
      ) ++ attrs)*
    )(content*)
