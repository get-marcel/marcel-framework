package marcel.ui

import marcel.routes.InternalUrl
import marcel.page.{Link, NavLink}
import marcel.i18n.{t, FrameworkCopy}
import marcel.ui.Internal.nonEmptyAttr
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** shadcn Pagination (v4 — new-york-v4 registry, fetched 2026-05-13). Verbatim ports of class
  * strings. Uses Button's variant classes via the same `ButtonVariant` enum (Outline for active,
  * Ghost for inactive) instead of reimplementing the styling — matching upstream's reuse of
  * `buttonVariants()`.
  *
  * ```scala
  * Pagination()(
  *   PaginationContent()(
  *     PaginationItem()(PaginationPrevious(onClick = Msg.PrevPage)),
  *     PaginationItem()(
  *       PaginationButton(onClick = Msg.GoToPage(1), isActive = model.page == 1)(text("1"))
  *     ),
  *     PaginationItem()(
  *       PaginationButton(onClick = Msg.GoToPage(2), isActive = model.page == 2)(text("2"))
  *     ),
  *     PaginationItem()(PaginationEllipsis()),
  *     PaginationItem()(PaginationNext(onClick = Msg.NextPage))
  *   )
  * )
  * ```
  *
  * When the page number is a route param, link each control to its page instead, with the shown
  * page's own link as `currentUrl`:
  * `PaginationLink(AppRoutes.table.urlFor[Page.Orders](2), currentUrl)` is active exactly when
  * `currentUrl` is that link. `PaginationPreviousLink(...)` and `PaginationNextLink(...)` take the
  * neighbouring page's link.
  */
object Pagination:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"mx-auto flex w-full justify-center $cls"
    nav(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "pagination"),
        attribute("role", "navigation"),
        attribute("aria-label", t(FrameworkCopy.pagination))
      ) ++ attrs)*
    )(content*)

object PaginationContent:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"flex flex-row items-center gap-1 $cls"
    ul(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "pagination-content")
      ) ++ attrs)*
    )(content*)

object PaginationItem:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = ClassNames(cls)
    val attrList: List[Attr[M]] =
      nonEmptyAttr(classes)(_class := _) ++
        List(attribute("data-slot", "pagination-item")) ++ attrs
    li(attrList*)(content*)

/** Outline when active, Ghost otherwise; `PaginationLink` is the same control as a link. */
object PaginationButton:
  def apply[M](
      onClick: M,
      isActive: Boolean = false,
      size: ButtonSize = ButtonSize.Icon,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val built: List[Attr[M]] =
      List(
        _class := PaginationControl.classes(isActive, size, cls),
        `type` := "button"
      ) ++
        PaginationControl.stateAttributes(isActive) ++
        List(Html.onClick(onClick)) ++
        attrs
    button(built*)(content*)

object PaginationLink:
  def apply[M](
      to: InternalUrl,
      currentUrl: Option[InternalUrl],
      size: ButtonSize = ButtonSize.Icon,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    PaginationControl.link(to, NavLink.isCurrent(to, currentUrl, Nil), size, cls, attrs)(content*)

object PaginationPrevious:
  def apply[M](onClick: M, cls: String = "", attrs: List[Attr[M]] = Nil): Html[M] =
    PaginationDirection.Previous.button(onClick, cls, attrs)

object PaginationPreviousLink:
  def apply[M](to: InternalUrl, cls: String = "", attrs: List[Attr[M]] = Nil): Html[M] =
    PaginationDirection.Previous.link(to, cls, attrs)

object PaginationNext:
  def apply[M](onClick: M, cls: String = "", attrs: List[Attr[M]] = Nil): Html[M] =
    PaginationDirection.Next.button(onClick, cls, attrs)

object PaginationNextLink:
  def apply[M](to: InternalUrl, cls: String = "", attrs: List[Attr[M]] = Nil): Html[M] =
    PaginationDirection.Next.link(to, cls, attrs)

private object PaginationControl:
  def classes(isActive: Boolean, size: ButtonSize, cls: String): String =
    val variant = if isActive then ButtonVariant.Outline else ButtonVariant.Ghost
    Button.classes(variant, size, cls)

  def stateAttributes[M](isActive: Boolean): List[Attr[M]] =
    attribute("data-slot", "pagination-link") ::
      (if isActive then List(attribute("aria-current", "page"), attribute("data-active", "true"))
       else Nil)

  def link[M](
      to: InternalUrl,
      isActive: Boolean,
      size: ButtonSize,
      cls: String,
      attrs: List[Attr[M]]
  )(content: Elem[M]*): Html[M] =
    Link(to, classes(isActive, size, cls), stateAttributes(isActive) ++ attrs)(content*)

private enum PaginationDirection:
  case Previous, Next

  def button[M](onClick: M, cls: String, attrs: List[Attr[M]]): Html[M] =
    PaginationButton(
      onClick,
      size = ButtonSize.Default,
      cls = classes(cls),
      attrs = labelled(attrs)
    )(content*)

  def link[M](to: InternalUrl, cls: String, attrs: List[Attr[M]]): Html[M] =
    PaginationControl.link(to, isActive = false, ButtonSize.Default, classes(cls), labelled(attrs))(
      content*
    )

  private def classes(cls: String): String = this match
    case Previous => s"sm:pl-2.5 $cls"
    case Next => s"sm:pr-2.5 $cls"

  private def labelled[M](attrs: List[Attr[M]]): List[Attr[M]] =
    val label = this match
      case Previous => t(FrameworkCopy.goToPreviousPage)
      case Next => t(FrameworkCopy.goToNextPage)
    attrs :+ attribute("aria-label", label)

  private def content[M]: List[Elem[M]] = this match
    case Previous =>
      List(text("‹"), span(_class := "hidden sm:block")(text(t(FrameworkCopy.previous))))
    case Next => List(span(_class := "hidden sm:block")(text(t(FrameworkCopy.next))), text("›"))

object PaginationEllipsis:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil): Html[M] =
    val classes = s"flex size-9 items-center justify-center $cls"
    span(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "pagination-ellipsis"),
        attribute("aria-hidden", "true")
      ) ++ attrs)*
    )(text("…"), span(_class := "sr-only")(text(t(FrameworkCopy.morePages))))
