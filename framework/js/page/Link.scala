package marcel.page

import scala.annotation.implicitNotFound
import marcel.entity.*
import marcel.routes.*
import marcel.values.*
import marcel.runtime.*
import tyrian.*
import tyrian.Html.*

@implicitNotFound(
  "Link takes AppRoutes.table.urlFor[Page.X], StaticUrl(AppPaths.x), UrlString(\"https://...\"), an Email, a PhoneNumber, a NativePage, a StoredFileRef or a DownloadFile, not ${Target}."
)
sealed trait LinkTarget[Target]:
  private[marcel] def attributesOf[M](target: Target): List[Attr[M]]

@implicitNotFound(
  "PageEffect.Navigate takes AppRoutes.table.urlFor[Page.X], StaticUrl(AppPaths.x), UrlString(\"https://...\"), a NativePage or a StoredFileRef, not ${Target}."
)
sealed trait NavigationTarget[Target] extends LinkTarget[Target]:
  private[marcel] def destinationOf(target: Target): Destination

  private[marcel] final def attributesOf[M](target: Target): List[Attr[M]] =
    destinationOf(target) match
      case Destination.InApp(url) => List(href := url.href)
      case Destination.Document(DocumentLocation.AppServed(path)) =>
        List(LinkTarget.followedByBrowser(path.relativeUrl))
      case Destination.Document(DocumentLocation.External(url)) =>
        List(LinkTarget.followedByBrowser(url.value))

private[marcel] enum Destination:
  case InApp(url: InternalUrl)
  case Document(location: DocumentLocation)

private[marcel] enum DocumentLocation:
  case AppServed(path: AppServedPath)
  case External(url: UrlString)

object LinkTarget:
  given NavigationTarget[InternalUrl] with
    private[marcel] def destinationOf(target: InternalUrl): Destination =
      if Routes.isServerPath(target.destination.path) then
        Destination.Document(DocumentLocation.AppServed(AppServedPath.of(target)))
      else Destination.InApp(target)

  given NavigationTarget[StaticUrl] with
    private[marcel] def destinationOf(target: StaticUrl): Destination =
      Destination.Document(DocumentLocation.AppServed(AppServedPath.of(target)))

  given NavigationTarget[UrlString] with
    private[marcel] def destinationOf(target: UrlString): Destination =
      Destination.Document(DocumentLocation.External(target))

  given NavigationTarget[NativePage] with
    private[marcel] def destinationOf(target: NativePage): Destination =
      Destination.Document(DocumentLocation.AppServed(AppServedPath.of(target)))

  given NavigationTarget[StoredFileRef] with
    private[marcel] def destinationOf(target: StoredFileRef): Destination =
      Destination.Document(DocumentLocation.AppServed(AppServedPath.ofFile(target)))

  given LinkTarget[Email] with
    private[marcel] def attributesOf[M](target: Email): List[Attr[M]] =
      List(followedByBrowser(s"mailto:${target.value.replace("%", "%25")}"))

  given LinkTarget[PhoneNumber] with
    private[marcel] def attributesOf[M](target: PhoneNumber): List[Attr[M]] =
      List(followedByBrowser(s"tel:${target.value}"))

  given LinkTarget[DownloadFile] with
    private[marcel] def attributesOf[M](target: DownloadFile): List[Attr[M]] =
      List(followedByBrowser(target.dataUrl), attribute("download", target.fileName.value))

  // A property, not an attribute, so Tyrian leaves the click to the browser.
  private[marcel] def followedByBrowser(url: String): Attr[Nothing] = property("href", url)

/** An anchor to `to`; an `href` in `attrs` is ignored. */
object Link:
  def apply[M, Target](to: Target, cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  )(using linkTarget: LinkTarget[Target]): Html[M] =
    val classAttribute = Option.when(cls.nonEmpty)(_class := cls).toList
    a((linkTarget.attributesOf[M](to) ++ classAttribute ++ attrs.filterNot(isHref))*)(content*)

  private def isHref[M](attr: Attr[M]): Boolean = attr match
    case Attribute("href", _) => true
    case PropertyString("href", _) => true
    case _ => false

/** A `Link` marked `aria-current="page"` and `activeCls` while `currentUrl` is `to` or its Page
  * case is in `alsoActiveOn`.
  */
object NavLink:
  def apply[M](
      to: InternalUrl,
      currentUrl: Option[InternalUrl],
      cls: String = "",
      activeCls: String = "",
      alsoActiveOn: List[PageCase] = Nil,
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    if isCurrent(to, currentUrl, alsoActiveOn) then
      Link(to, s"$cls $activeCls".trim, attribute("aria-current", "page") :: attrs)(content*)
    else Link(to, cls, attrs)(content*)

  private[marcel] def isCurrent(
      to: InternalUrl,
      currentUrl: Option[InternalUrl],
      alsoActiveOn: List[PageCase]
  ): Boolean =
    currentUrl.exists(shown => shown == to || alsoActiveOn.contains(shown.destination.pageCase))
