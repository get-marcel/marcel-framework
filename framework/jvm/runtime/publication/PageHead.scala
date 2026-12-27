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
  /** `index` keeps its own value for whatever this page leaves out. */
  def writeInto(index: String): String =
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
      AppTitle.MetaName -> Some(appTitle),
      "description" -> shownDescription,
      "twitter:card" -> imageUrl.map(_ => "summary_large_image"),
      "og:type" -> Some("website"),
      "og:title" -> Some(shownTitle),
      "og:description" -> shownDescription,
      "og:url" -> Some(url),
      "og:image" -> imageUrl
    ).foreach((key, content) => content.foreach(PageHead.set(document, key, _)))
    val _ = document.head().appendElement("link").attr("rel", "canonical").attr("href", url)
    document.outerHtml()

private[marcel] object PageHead:

  /** `index` asking search engines not to list the page. */
  def unlisted(index: String): String =
    val document = PublishedIndex.parse(index)
    set(document, "robots", "noindex")
    document.outerHtml()

  private def set(document: Document, key: String, content: String): Unit =
    val attribute = attributeNaming(key)
    remove(document, s"meta[$attribute=$key]")
    val _ = document.head().appendElement("meta").attr(attribute, key).attr("content", content)

  // Open Graph readers skip a key that sits under `name`.
  private def attributeNaming(key: String): String =
    if key.startsWith("og:") then "property" else "name"

  private def remove(document: Document, selector: String): Unit =
    val _ = document.select(selector).remove()
