package marcel.server

import marcel.core.{EntityName, RawDb, Ref}
import marcel.i18n.Messages
import marcel.native.StoredFileRoute
import marcel.entity.StoredFileRef
import marcel.policy.{RowKey, ViewerRows}
import marcel.routes.{PageImage, PublicPages, PublicPageVisit}
import marcel.runtime.publication.PageHead

import java.io.StringWriter
import javax.xml.stream.{XMLOutputFactory, XMLStreamWriter}

/** What the server tells search engines and link previews about the declared public pages. */
private[marcel] final class PublicSite(pages: PublicPages, publicUrl: AppPublicUrl):

  def isEmpty: Boolean = pages.isEmpty

  def visit(path: String): Option[PublicPageVisit] = pages.visit(path)

  /** `None` when a row the URL names is missing or not readable by this visitor. */
  def head(visit: PublicPageVisit, rows: ViewerRows[?], messages: Messages): Option[PageHead] =
    visit
      .infoFrom(readableRows(visit.rowKeys, rows))
      .map(info =>
        PageHead(
          title = info.titleIn(messages),
          description = info.descriptionIn(messages),
          url = absolute(visit.path),
          imageUrl = info.image.map(imageUrl)
        )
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
    pages.pages
      .flatMap(_.listedPaths(refsOf))
      .distinct
      .map(absolute)
      .grouped(PublicSite.UrlsPerSitemap)
      .toList

  private def readableRows(keys: Set[RowKey], rows: ViewerRows[?]): RawDb =
    keys.toList
      .flatMap(key => rows.row(key).map(key -> _))
      .groupMap((key, _) => key.entity)((key, row) => key.ref -> row)
      .map((entity, found) => entity -> found.toMap)

  private def imageUrl(image: PageImage): String = image match
    case PageImage.Asset(path) => absolute(s"/assets/${path.stripPrefix("/")}")
    case PageImage.Stored(file) =>
      absolute(StoredFileRoute.contentUrl(s"/${StoredFileRoute.Mount}", StoredFileRef.keyOf(file)))
    case PageImage.External(url) => url.value

  private def absolute(path: String): String = s"${publicUrl.root}${path.stripPrefix("/")}"

private[marcel] object PublicSite:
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
