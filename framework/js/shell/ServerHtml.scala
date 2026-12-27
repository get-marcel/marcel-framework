package marcel.shell

import tyrian.*

import scala.collection.immutable.ListMap

/** Writes a view as HTML that the browser's first render takes over instead of drawing again. */
private[marcel] object ServerHtml:
  /** Marks the root of a page the server wrote, until the browser takes it over. */
  val AdoptAttribute = "data-marcel-server-page"

  /** On a view's root, tells the virtual DOM to leave the server's page as it is. */
  val HoldAttribute = "data-marcel-hold"

  // HTML cannot spell an empty text, nor where one text ends and the next starts.
  private val EmptyText = "<!---->"
  private val TextSeparator = "<!--,-->"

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

  private val AttributeOfProperty = Map("className" -> "class", "htmlFor" -> "for")

  /** The page whose view is `view`, as the element that replaces the index's empty root. */
  def page(view: Tag[?]): String =
    val marks = List(Attribute("id", "root"), Attribute(AdoptAttribute, ""))
    val out = StringBuilder()
    write(view.copy(attributes = marks ++ view.attributes), out)
    out.toString

  private def write(html: Html[?], out: StringBuilder): Unit = html match
    case RawTag(name, attributes, innerHtml, _) =>
      writeOpening(name, attributesOf(attributes), out)
      val _ = out.append(innerHtml).append("</").append(name).append('>')
    case Tag(name, attributes, children, _) =>
      val written = attributesOf(attributes)
      name match
        case "textarea" =>
          writeOpening(name, written - "value", out)
          // The parser drops one leading line break.
          val _ = out.append('\n')
          written.get("value").foreach(writeText(_, out))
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
