package marcel.runtime.publication

import marcel.routes.AppTitle
import org.jsoup.nodes.Document

/** The `<head>` data of one public page; URLs are absolute. */
private[marcel] final case class PageHead(
    title: Option[String],
    description: Option[String],
    url: String,
    imageUrl: Option[String]
):
  /** `index` describing this page. What this page leaves out, `index` keeps saying for the whole
    * app.
    */
  def in(index: String): String =
    val document = PublishedIndex.parse(index)
    val appTitle = document.title()
    val shownTitle = title.getOrElse(appTitle)
    val shownDescription = description.orElse(
      Option(document.selectFirst("meta[name=description]")).map(_.attr("content"))
    )
    PageHead.remove(document, "link[rel=canonical], meta[name=twitter:title]")
    PageHead.remove(document, "meta[name=twitter:description]")
    if imageUrl.isDefined then
      PageHead.remove(document, "meta[property^=og:image], meta[name^=twitter:image]")
    document.title(shownTitle)
    List(
      ("name", AppTitle.MetaName, Some(appTitle)),
      ("name", "description", shownDescription),
      ("name", "twitter:card", imageUrl.map(_ => "summary_large_image")),
      ("property", "og:type", Some("website")),
      ("property", "og:title", Some(shownTitle)),
      ("property", "og:description", shownDescription),
      ("property", "og:url", Some(url)),
      ("property", "og:image", imageUrl)
    ).foreach((key, name, content) => content.foreach(PageHead.set(document, key, name, _)))
    val _ = document.head().appendElement("link").attr("rel", "canonical").attr("href", url)
    document.outerHtml()

private[marcel] object PageHead:

  /** `index` asking search engines not to list the page. */
  def unlisted(index: String): String =
    val document = PublishedIndex.parse(index)
    set(document, "name", "robots", "noindex")
    document.outerHtml()

  private def set(document: Document, key: String, name: String, content: String): Unit =
    remove(document, s"meta[$key=$name]")
    val _ = document.head().appendElement("meta").attr(key, name).attr("content", content)

  private def remove(document: Document, selector: String): Unit =
    val _ = document.select(selector).remove()
