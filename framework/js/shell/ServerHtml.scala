package marcel.shell

import marcel.platform.PageHost
import snabbdom.ServerPage
import tyrian.*

import scala.collection.immutable.ListMap

/** Writes a view as HTML that the browser's first render takes over instead of drawing again. */
private[marcel] object ServerHtml:
  private val EmptyText = s"<!--${ServerPage.EmptyTextMark}-->"
  private val TextSeparator = s"<!--${ServerPage.TextSeparatorMark}-->"

  private val VoidTags = Set(
    "area",
    "base",
    "br",
    "col",
    "embed",
    "hr",
    "img",
    "input",
    "link",
    "meta",
    "source",
    "track",
    "wbr"
  )

  // The parser drops a line break that opens one of these.
  private val DropsFirstLineBreak = Set("listing", "pre", "textarea")

  private val AttributeOfProperty = Map("className" -> "class", "htmlFor" -> "for")

  /** The page whose view is `view`, as the element that replaces the index's empty root. */
  def page(view: Tag[?]): String =
    val marks = List(Attribute("id", "root"), Attribute(ServerPage.RootAttribute, ""))
    val out = StringBuilder()
    write(view.copy(attributes = marks ++ view.attributes), out)
    out.toString

  /** `view` for a page that no script takes over. */
  def fragment(view: Html[?]): String =
    val out = StringBuilder()
    write(view, out)
    out.toString

  private def write(html: Html[?], out: StringBuilder): Unit = html match
    case RawTag(name, attributes, innerHtml, _) =>
      writeOpening(name, attributesOf(attributes), out)
      val _ =
        out.append(PageHost.enclosedHtml(name, innerHtml)).append("</").append(name).append('>')
    case Tag(name, attributes, children, _) =>
      val written = attributesOf(attributes)
      name match
        case "textarea" =>
          writeOpening(name, written - "value", out)
          def content = children.collect { case Text(value) => value }.mkString
          writeText(written.getOrElse("value", content), out)
        case "script" | "style" =>
          writeOpening(name, written, out)
          writeUnescaped(name, children, out)
        case _ =>
          writeOpening(name, written, out)
          writeChildren(children, out)
      if !VoidTags(name) then
        val _ = out.append("</").append(name).append('>')

  private def writeChildren(children: List[Elem[?]], out: StringBuilder): Unit =
    val _ = children.foldLeft(false) {
      case (isAfterText, Text(value)) if value.nonEmpty =>
        if isAfterText then
          val _ = out.append(TextSeparator)
        writeText(value, out)
        true
      case (_, Empty | Text(_)) =>
        val _ = out.append(EmptyText)
        false
      case (_, nested: Html[?]) =>
        write(nested, out)
        false
    }

  private def writeUnescaped(name: String, children: List[Elem[?]], out: StringBuilder): Unit =
    children.foreach {
      case Text(value) if !value.toLowerCase.contains(s"</$name") =>
        val _ = out.append(value)
      case _ => throw IllegalArgumentException(s"<$name> content that HTML cannot spell")
    }

  private def writeOpening(
      name: String,
      attributes: Map[String, String],
      out: StringBuilder
  ): Unit =
    val _ = out.append('<').append(name)
    attributes.foreach { (key, value) =>
      val _ = out.append(' ').append(key).append("=\"")
      writeText(value, out)
      out.append('"')
    }
    val _ = out.append('>')
    if DropsFirstLineBreak(name) then
      val _ = out.append('\n')

  // Later attributes win, as they do in the browser's virtual DOM.
  private def attributesOf(attributes: List[Attr[?]]): ListMap[String, String] =
    attributes.foldLeft(ListMap.empty[String, String]) {
      case (known, Attribute(key, value)) if key.nonEmpty => known.updated(key, value)
      case (known, NamedAttribute(key)) => known.updated(key, "")
      case (known, PropertyString(key, value)) =>
        known.updated(AttributeOfProperty.getOrElse(key, key), value)
      case (known, PropertyBoolean(key, true)) => known.updated(key, "")
      case (known, PropertyBoolean(key, false)) => known - key
      case (known, _) => known
    }

  private def writeText(text: String, out: StringBuilder): Unit =
    text.foreach {
      case '&' => out.append("&amp;")
      case '<' => out.append("&lt;")
      case '>' => out.append("&gt;")
      case '"' => out.append("&quot;")
      case other => out.append(other)
    }
