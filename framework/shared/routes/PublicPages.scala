package marcel.routes

import marcel.core.{AppCodeFailure, EntityDef, EntityInstance, EntityName, Ref, RefTo}
import marcel.entity.StoredFileRef
import marcel.i18n.{Message, Messages}
import marcel.policy.RowKey
import marcel.read.decodeFound
import marcel.values.UrlString

/** Text of a [[PageInfo]]: app data as a `String`, or a sentence of the app's `Copy` as a
  * `Message`.
  */
type PageText = String | Message

/** The image a link preview shows. */
enum PageImage:
  /** A file under `web/assets/`, by its path there: `Asset("share.png")`. */
  case Asset(path: String)
  case Stored(file: StoredFileRef)
  case External(url: UrlString)

/** What search engines, link previews and the browser tab show for one page.
  *
  * Runs of whitespace become one space, and a description is cut at 300 characters. A blank title
  * or description falls back to the one in `web/index.html`.
  */
final case class PageInfo(
    title: PageText,
    description: PageText,
    image: Option[PageImage] = None
):
  private[marcel] def titleIn(messages: Messages): Option[String] =
    Some(PageInfo.render(title, messages)).filter(_.nonEmpty)

  private[marcel] def descriptionIn(messages: Messages): Option[String] =
    Some(PageInfo.shortened(PageInfo.render(description, messages))).filter(_.nonEmpty)

object PageInfo:
  private val DescriptionLimit = 300

  private def render(text: PageText, messages: Messages): String =
    val rendered: String = text match
      case message: Message => messages.render(message)
      case data: String => data
    rendered.split("\\s+").filter(_.nonEmpty).mkString(" ")

  private def shortened(text: String): String =
    if text.length <= DescriptionLimit then text
    else
      val cut = text.take(DescriptionLimit - 1)
      val lastSpace = cut.lastIndexOf(' ')
      val kept =
        if lastSpace > 0 then cut.take(lastSpace)
        else if cut.last.isHighSurrogate then cut.dropRight(1)
        else cut
      kept + "…"

/** What a page's data function receives for a URL param of type `O`: the row a `RefTo` names, or
  * the value itself.
  */
sealed trait PageSubject[O, T]:
  private[marcel] def resolve(param: O, readRow: RowKey => Option[EntityInstance]): Option[T]

  /** `None` when the sitemap cannot list the values the param takes. */
  private[marcel] def listing: Option[RowListing[O]]

/** An entity whose every row has a page, and the URL param that names one. */
private[marcel] final case class RowListing[O](entity: EntityName, paramFor: Ref => O)

private[routes] trait PlainPageSubject:
  given plainValue[A]: PageSubject[A, A] with
    private[marcel] def resolve(param: A, readRow: RowKey => Option[EntityInstance]): Option[A] =
      Some(param)
    private[marcel] def listing: Option[RowListing[A]] = None

object PageSubject extends PlainPageSubject:
  given namedRow[E](using entityDef: EntityDef[E]): PageSubject[RefTo[E], E] with
    private[marcel] def resolve(
        param: RefTo[E],
        readRow: RowKey => Option[EntityInstance]
    ): Option[E] =
      val ref = param.toRef
      readRow(RowKey(entityDef.name, ref)).flatMap(decodeFound(entityDef, ref, _))
    private[marcel] def listing: Option[RowListing[RefTo[E]]] =
      Some(RowListing(entityDef.name, ref => RefTo[E](ref.value)))

sealed trait PublicPageEntry:
  private[routes] def pattern: UrlPattern

/** A page anyone may open, with what the server and the browser tab say about it.
  *
  * {{{
  * DescribedPage(AppPaths.about)(PageInfo(Message(Copy.about), Message(Copy.aboutSummary)))
  * DescribedPage(AppPaths.product)(product => PageInfo(product.name, product.summary))
  * }}}
  *
  * The data function must be pure and sees only the rows its URL names. The server gives it only
  * rows an anonymous visitor may read, and asks search engines to skip a URL without one. The
  * sitemap lists fixed pages and pages with a single `RefTo` or `entity` param, one URL per
  * readable row; other pages work but are not listed.
  */
final class DescribedPage private (
    private[routes] val pattern: UrlPattern,
    subjects: List[PageSubject[Any, Any]],
    info: List[Any] => PageInfo
) extends PublicPageEntry:
  private[routes] def visit(params: List[Any]): PublicPageVisit =
    PublicPageVisit(
      path = pattern.render(params),
      infoFrom = readRow =>
        subjects
          .zip(params)
          .foldLeft(Option(Vector.empty[Any])) { case (resolved, (subject, param)) =>
            resolved.flatMap(values => subject.resolve(param, readRow).map(values :+ _))
          }
          .map(values => info(values.toList))
    )

  private[routes] def listedPaths(refsOf: EntityName => List[Ref]): List[String] =
    subjects.map(_.listing) match
      case Nil => List(pattern.render(Nil))
      case List(Some(listing)) =>
        refsOf(listing.entity).map(ref => pattern.render(List(listing.paramFor(ref))))
      case _ => Nil

object DescribedPage:
  def apply(path: String)(info: => PageInfo): DescribedPage =
    new DescribedPage(UrlPattern(UrlSeg.lits(path)), Nil, _ => info)

  def apply[I, O, T](address: Pattern1[I, O])(using
      subject: PageSubject[O, T]
  )(
      info: T => PageInfo
  ): DescribedPage =
    new DescribedPage(
      UrlPattern(address.segs),
      List(erased(subject)),
      values => info(values(0).asInstanceOf[T])
    )

  def apply[I1, O1, T1, I2, O2, T2](address: Pattern2[I1, O1, I2, O2])(using
      first: PageSubject[O1, T1],
      second: PageSubject[O2, T2]
  )(info: (T1, T2) => PageInfo): DescribedPage =
    new DescribedPage(
      UrlPattern(address.segs),
      List(erased(first), erased(second)),
      values => info(values(0).asInstanceOf[T1], values(1).asInstanceOf[T2])
    )

  def apply[I1, O1, T1, I2, O2, T2, I3, O3, T3](
      address: Pattern3[I1, O1, I2, O2, I3, O3]
  )(using
      first: PageSubject[O1, T1],
      second: PageSubject[O2, T2],
      third: PageSubject[O3, T3]
  )(info: (T1, T2, T3) => PageInfo): DescribedPage =
    new DescribedPage(
      UrlPattern(address.segs),
      List(erased(first), erased(second), erased(third)),
      values =>
        info(
          values(0).asInstanceOf[T1],
          values(1).asInstanceOf[T2],
          values(2).asInstanceOf[T3]
        )
    )

  private def erased(subject: PageSubject[?, ?]): PageSubject[Any, Any] =
    subject.asInstanceOf[PageSubject[Any, Any]]

/** A page that keeps the app's own title although a later described address also fits its URL.
  *
  * {{{
  * UndescribedPage(AppPaths.newRecipe), // "/recipes/new"
  * DescribedPage(AppPaths.recipe)(recipe => PageInfo(recipe.name, recipe.summary))
  * }}}
  */
final class UndescribedPage private (private[routes] val pattern: UrlPattern)
    extends PublicPageEntry

object UndescribedPage:
  def apply(
      address: String | Pattern1[?, ?] | Pattern2[?, ?, ?, ?] | Pattern3[?, ?, ?, ?, ?, ?]
  ): UndescribedPage =
    val segments = address match
      case path: String => UrlSeg.lits(path)
      case pattern: Pattern1[?, ?] => pattern.segs
      case pattern: Pattern2[?, ?, ?, ?] => pattern.segs
      case pattern: Pattern3[?, ?, ?, ?, ?, ?] => pattern.segs
    new UndescribedPage(UrlPattern(segments))

/** A page the build writes once, the same for every visitor: a landing page, a pricing page, terms.
  * It opens as plain HTML without the app's JavaScript, so a cache in front of the app can answer
  * it. Its view is a `StaticView` with the same address in `js/AppStaticViews.scala`.
  *
  * {{{
  * StaticPage(AppPaths.landing)(PageInfo(Message(Copy.landing), Message(Copy.landingSummary)))
  * }}}
  *
  * The address takes no params and has no route. When it is `/`, people who sign in go to the
  * address of the app's `initialPage`.
  */
final class StaticPage private (private[routes] val described: DescribedPage)
    extends PublicPageEntry:
  private[routes] val pattern: UrlPattern = described.pattern
  private[routes] def path: String = pattern.render(Nil)

object StaticPage:
  def apply(path: String)(info: => PageInfo): StaticPage =
    new StaticPage(DescribedPage(path)(info))

  /** `path` as [[PublicPages.staticPaths]] and a browser write it. */
  private[marcel] def addressOf(path: String): String =
    UrlPattern(UrlSeg.lits(path)).render(Nil)

/** The address of a [[StaticPage]], for `Link` and `PageEffect.Navigate`:
  * `Link(to = StaticUrl(AppPaths.landing))`.
  */
final class StaticUrl private (private[marcel] val href: String)

object StaticUrl:
  def apply(path: String): StaticUrl =
    new StaticUrl(Routes.relativeHref(StaticPage.addressOf(path)))

/** `infoFrom` answers `None` when a row the URL names is missing. */
private[marcel] final case class PublicPageVisit(
    path: String,
    infoFrom: (RowKey => Option[EntityInstance]) => Option[PageInfo]
)

/** The app's public pages. A URL belongs to the first entry whose address fits it, as in the route
  * table: list a literal address before one with a param in the same place.
  */
final class PublicPages private (entries: List[PublicPageEntry]):
  private def described: List[DescribedPage] = entries.collect {
    case page: DescribedPage => page
    case page: StaticPage => page.described
  }

  private[marcel] def isEmpty: Boolean = described.isEmpty

  /** Whether the app itself draws some described page. */
  private[marcel] def hasAppPages: Boolean = entries.exists {
    case _: DescribedPage => true
    case _: StaticPage | _: UndescribedPage => false
  }

  private[marcel] def staticPaths: List[String] =
    entries.collect { case page: StaticPage => page.path }

  /** The one of [[staticPaths]] that `url` opens, however its escapes are written. Takes a URL as
    * [[visit]] does.
    */
  private[marcel] def staticPathAt(url: String): Option[String] =
    AppCodeFailure.contained(
      entryAt(Routes.pathOf(url)).collect { case (page: StaticPage, _) => page.path }
    )

  private[marcel] def isStatic(url: String): Boolean = staticPathAt(url).isDefined

  /** Takes a URL relative to the app's base; ignores its query and fragment. */
  private[marcel] def visit(url: String): Option[PublicPageVisit] =
    AppCodeFailure.contained(entryAt(Routes.pathOf(url)).collect {
      case (page: DescribedPage, params) => page.visit(params)
      case (page: StaticPage, params) => page.described.visit(params)
    })

  private[marcel] def listedPaths(refsOf: EntityName => List[Ref]): List[String] =
    AppCodeFailure.contained(
      described.flatMap(page =>
        page
          .listedPaths(refsOf)
          .filter(entryAt(_).exists((owner, _) => owner.pattern eq page.pattern))
      )
    )

  private def entryAt(path: String): Option[(PublicPageEntry, List[Any])] =
    val segments = Routes.splitPath(path)
    entries.iterator
      .flatMap(entry => entry.pattern.parse(segments).map(entry -> _))
      .nextOption()

object PublicPages:
  val none: PublicPages = new PublicPages(Nil)

  /** Refuses an address under a path the app server owns, and one without params that an earlier
    * address takes: no URL reaches either.
    */
  def apply(entries: PublicPageEntry*): PublicPages =
    val pages = new PublicPages(entries.toList)
    entries.foreach { entry =>
      refuseReserved(entry)
      refuseTaken(entry, pages)
    }
    pages

  private def refuseReserved(entry: PublicPageEntry): Unit =
    entry.pattern.segments.headOption
      .collect { case UrlSeg.Lit(literal) => literal }
      .flatMap(ReservedNamespace.named)
      .foreach(namespace =>
        throw new IllegalArgumentException(
          s"PublicPages: an address cannot start with /${namespace.segment}, which the app " +
            "server owns."
        )
      )

  private def refuseTaken(entry: PublicPageEntry, pages: PublicPages): Unit =
    if entry.pattern.holes.isEmpty then
      val path = entry.pattern.render(Nil)
      if pages.entryAt(path).exists((owner, _) => owner ne entry) then
        throw new IllegalArgumentException(
          s"PublicPages: an earlier address takes $path. List $path before it."
        )
