package marcel.server

import marcel.codec.PercentEncoding
import marcel.core.{EntityInstance, EntityName, Ref}
import marcel.i18n.Messages
import marcel.native.StoredFileRoute
import marcel.entity.StoredFileRef
import marcel.policy.{RowKey, ViewerRows}
import marcel.routes.{PageImage, PublicPages, PublicPageVisit}
import marcel.runtime.publication.PageHead

import java.io.StringWriter
import javax.xml.stream.{XMLOutputFactory, XMLStreamWriter}

private[marcel] final class PublicSite private (pages: PublicPages, publicUrl: AppPublicUrl):

  def pageAt(path: String): Option[Page] = pages.visit(path).map(Page(_))

  final class Page private[PublicSite] (visit: PublicPageVisit):
    def path: String = visit.path

    /** Marks the page `noindex` when its row is missing or not readable. */
    def writeInto(
        index: String,
        readRow: RowKey => Option[EntityInstance],
        messages: Messages
    ): String =
      visit
        .infoFrom(readRow)
        .fold(PageHead.unlisted(index))(info =>
          PageHead(
            title = info.titleIn(messages),
            description = info.descriptionIn(messages),
            url = absolute(visit.path),
            imageUrl = info.image.map(imageUrl)
          ).writeInto(index)
        )

  def robots: String =
    s"""User-agent: *
       |Allow: /
       |
       |Sitemap: ${absolute(PublicSite.SitemapPath)}
       |""".stripMargin

  /** The sitemap, or the index of its parts when the URLs do not fit in one. */
  def sitemap(rows: ViewerRows[?]): String =
    val parts = sitemapParts(rows)
    if parts.sizeIs <= 1 then PublicSite.urlSet(parts.flatten)
    else
      PublicSite.sitemapIndex(
        parts.indices.toList.map(index => absolute(PublicSite.partPath(index + 1)))
      )

  /** Part `number` (from 1) of a sitemap that [[sitemap]] split. */
  def sitemapPart(number: Int, rows: ViewerRows[?]): Option[String] =
    val parts = sitemapParts(rows)
    Option.when(parts.sizeIs > 1)(parts).flatMap(_.lift(number - 1)).map(PublicSite.urlSet)

  private def sitemapParts(rows: ViewerRows[?]): List[List[String]] =
    def refsOf(entity: EntityName): List[Ref] =
      rows.matching(entity, _ => true).keys.toList.sortBy(_.value)
    pages
      .listedPaths(refsOf)
      .map(absolute)
      .grouped(PublicSite.UrlsPerSitemap)
      .toList

  private def imageUrl(image: PageImage): String = image match
    case PageImage.Asset(path) =>
      absolute(s"/assets/${PercentEncoding.encodePath(path.stripPrefix("/"))}")
    case PageImage.Stored(file) =>
      absolute(StoredFileRoute.contentUrl(s"/${StoredFileRoute.Mount}", StoredFileRef.keyOf(file)))
    case PageImage.External(url) => url.value

  private def absolute(path: String): String = s"${publicUrl.root}${path.stripPrefix("/")}"

private[marcel] object PublicSite:
  def of(pages: PublicPages, publicUrl: AppPublicUrl): Option[PublicSite] =
    Option.unless(pages.isEmpty)(PublicSite(pages, publicUrl))

  val SitemapPath = "/sitemap.xml"

  // The sitemap protocol's limit for one file.
  private val UrlsPerSitemap = 50000

  private val SitemapNamespace = "http://www.sitemaps.org/schemas/sitemap/0.9"

  private def partPath(number: Int): String = s"/sitemap-$number.xml"

  /** The number in a part's file name, such as `sitemap-2.xml`. */
  object PartNumber:
    def unapply(fileName: String): Option[Int] =
      fileName match
        case s"sitemap-$number.xml" =>
          number.toIntOption.filter(value => partPath(value) == s"/$fileName")
        case _ => None

  private def urlSet(urls: List[String]): String = locations("urlset", "url", urls)

  private def sitemapIndex(urls: List[String]): String = locations("sitemapindex", "sitemap", urls)

  private def locations(root: String, entry: String, urls: List[String]): String =
    val output = StringWriter()
    val xml: XMLStreamWriter = XMLOutputFactory.newInstance().createXMLStreamWriter(output)
    xml.writeStartDocument("UTF-8", "1.0")
    xml.writeStartElement(root)
    xml.writeDefaultNamespace(SitemapNamespace)
    urls.foreach { url =>
      xml.writeStartElement(entry)
      xml.writeStartElement("loc")
      xml.writeCharacters(url)
      xml.writeEndElement()
      xml.writeEndElement()
    }
    xml.writeEndElement()
    xml.writeEndDocument()
    xml.close()
    output.toString
