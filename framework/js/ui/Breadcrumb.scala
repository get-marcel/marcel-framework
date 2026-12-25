package marcel.ui

import marcel.page.{Link, LinkTarget}
import marcel.i18n.{t, FrameworkCopy}
import marcel.ui.Internal.nonEmptyAttr
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** shadcn Breadcrumb (v4 — new-york-v4 registry, fetched 2026-05-13). Defaults the separator to `›`
  * since we don't ship Lucide icons — shadcn uses `<ChevronRight />` from lucide. New:
  * `BreadcrumbEllipsis` for collapsed mid-paths.
  *
  * ```scala
  * Breadcrumb()(
  *   BreadcrumbList()(
  *     BreadcrumbItem()(BreadcrumbLink(AppRoutes.table.urlFor[Page.Home])(text("Home"))),
  *     BreadcrumbSeparator()(),
  *     BreadcrumbItem()(BreadcrumbEllipsis()),
  *     BreadcrumbSeparator()(),
  *     BreadcrumbItem()(
  *       BreadcrumbLink(AppRoutes.table.urlFor[Page.Projects])(text("Projects"))
  *     ),
  *     BreadcrumbSeparator()(),
  *     BreadcrumbItem()(BreadcrumbPage()(text("Project Alpha")))
  *   )
  * )
  * ```
  *
  * `BreadcrumbButton(onClick = msg)` is a crumb that stays on the page, such as an earlier step of
  * a wizard kept in the page model.
  */
object Breadcrumb:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val builtAttrs: List[Attr[M]] =
      List(
        attribute("data-slot", "breadcrumb"),
        attribute("aria-label", t(FrameworkCopy.breadcrumb))
      ) ++
        nonEmptyAttr(ClassNames(cls))(_class := _) ++
        attrs
    nav(builtAttrs*)(content*)

object BreadcrumbList:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes =
      s"flex flex-wrap items-center gap-1.5 text-body break-words text-muted-foreground sm:gap-2.5 $cls"
    ol(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "breadcrumb-list")
      ) ++ attrs)*
    )(content*)

object BreadcrumbItem:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"inline-flex items-center gap-1.5 $cls"
    li(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "breadcrumb-item")
      ) ++ attrs)*
    )(content*)

object BreadcrumbLink:
  def apply[M, Target](to: Target, cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  )(using LinkTarget[Target]): Html[M] =
    Link(to, BreadcrumbControl.classes(cls), attribute("data-slot", "breadcrumb-link") :: attrs)(
      content*
    )

object BreadcrumbButton:
  def apply[M](onClick: M, cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val built: List[Attr[M]] =
      List(
        _class := BreadcrumbControl.classes(cls),
        `type` := "button",
        attribute("data-slot", "breadcrumb-button"),
        Html.onClick(onClick)
      ) ++ attrs
    button(built*)(content*)

private object BreadcrumbControl:
  def classes(cls: String): String = ClassNames(s"transition-colors hover:text-foreground $cls")

object BreadcrumbPage:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"text-foreground $cls"
    span(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "breadcrumb-page"),
        attribute("role", "link"),
        attribute("aria-disabled", "true"),
        attribute("aria-current", "page")
      ) ++ attrs)*
    )(content*)

object BreadcrumbSeparator:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"[&>svg]:size-3.5 $cls"
    val defaultContent: Seq[Elem[M]] = if content.isEmpty then Seq(text("›")) else content
    li(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "breadcrumb-separator"),
        attribute("role", "presentation"),
        attribute("aria-hidden", "true")
      ) ++ attrs)*
    )(defaultContent*)

/** Collapsible mid-path indicator — render in place of an item when the path is too long. Uses `…`
  * (Unicode ellipsis) since we don't ship the MoreHorizontal icon.
  */
object BreadcrumbEllipsis:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil): Html[M] =
    val classes = s"flex size-9 items-center justify-center $cls"
    span(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "breadcrumb-ellipsis"),
        attribute("role", "presentation"),
        attribute("aria-hidden", "true")
      ) ++ attrs)*
    )(text("…"), span(_class := "sr-only")(text(t(FrameworkCopy.more))))
