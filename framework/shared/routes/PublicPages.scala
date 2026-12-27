package marcel.routes

import marcel.core.{EntityDef, EntityName, RawDb, Ref, RefTo}
import marcel.entity.StoredFileRef
import marcel.i18n.{Message, Messages}
import marcel.policy.RowKey
import marcel.read.find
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
  * falls back to the one in `web/index.html`.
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
  private[marcel] def rowKey(param: O): Option[RowKey]
  private[marcel] def resolve(param: O, rows: RawDb): Option[T]

  /** The entity whose every row has a page; `None` when the values cannot be listed. */
  private[marcel] def listedEntity: Option[EntityName]
  private[marcel] def paramFor(ref: Ref): O

private[routes] trait PlainPageSubject:
  given plainValue[A]: PageSubject[A, A] with
    private[marcel] def rowKey(param: A): Option[RowKey] = None
    private[marcel] def resolve(param: A, rows: RawDb): Option[A] = Some(param)
    private[marcel] def listedEntity: Option[EntityName] = None
    private[marcel] def paramFor(ref: Ref): A =
      throw new IllegalStateException("a plain URL param names no row")

object PageSubject extends PlainPageSubject:
  given namedRow[E](using entityDef: EntityDef[E]): PageSubject[RefTo[E], E] with
    private[marcel] def rowKey(param: RefTo[E]): Option[RowKey] =
      Some(RowKey(entityDef.name, param.toRef))
    private[marcel] def resolve(param: RefTo[E], rows: RawDb): Option[E] =
      rows.find(entityDef, param.toRef)
    private[marcel] def listedEntity: Option[EntityName] = Some(entityDef.name)
    private[marcel] def paramFor(ref: Ref): RefTo[E] = RefTo[E](ref.value)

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
    pattern: UrlPattern,
    subjects: List[PageSubject[Any, Any]],
    info: List[Any] => PageInfo
):
  private[routes] def segments: List[UrlSeg] = pattern.segments

  private[marcel] def visit(urlSegments: List[String]): Option[PublicPageVisit] =
    pattern
      .parse(urlSegments)
      .map(params =>
        PublicPageVisit(
          path = pattern.render(params),
          rowKeys = subjects.zip(params).flatMap(_.rowKey(_)).toSet,
          infoFrom = rows =>
            subjects
              .zip(params)
              .foldLeft(Option(Vector.empty[Any])) { case (resolved, (subject, param)) =>
                resolved.flatMap(values => subject.resolve(param, rows).map(values :+ _))
              }
              .map(values => info(values.toList))
        )
      )

  private[marcel] def listedPaths(refsOf: EntityName => List[Ref]): List[String] =
    subjects match
      case Nil => List(pattern.render(Nil))
      case List(subject) =>
        subject.listedEntity.toList
          .flatMap(refsOf)
          .map(ref => pattern.render(List(subject.paramFor(ref))))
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

/** One URL that a [[DescribedPage]] owns. `infoFrom` needs only the rows `rowKeys` names, and is
  * `None` when one is missing.
  */
private[marcel] final case class PublicPageVisit(
    path: String,
    rowKeys: Set[RowKey],
    infoFrom: RawDb => Option[PageInfo]
)

/** The app's public pages. A URL belongs to the first page whose address matches it, as in the
  * route table, so keep the same order.
  */
final class PublicPages private (private[marcel] val pages: List[DescribedPage]):
  private[marcel] def isEmpty: Boolean = pages.isEmpty

  /** The page at a path relative to the app's base; the query and fragment are ignored. */
  private[marcel] def visit(url: String): Option[PublicPageVisit] =
    val segments = Routes.splitPath(Routes.pathOf(url))
    pages.iterator.flatMap(_.visit(segments)).nextOption()

object PublicPages:
  val none: PublicPages = new PublicPages(Nil)

  /** Refuses an address under a path the app server owns: no page can open there. */
  def apply(pages: DescribedPage*): PublicPages =
    pages.foreach(page =>
      page.segments.headOption
        .collect { case UrlSeg.Lit(literal) => literal }
        .flatMap(ReservedNamespace.named)
        .foreach(namespace =>
          throw new IllegalArgumentException(
            s"PublicPages: an address cannot start with /${namespace.segment}, which the app " +
              "server owns."
          )
        )
    )
    new PublicPages(pages.toList)
