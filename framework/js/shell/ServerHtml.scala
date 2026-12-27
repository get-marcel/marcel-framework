package marcel.shell

import tyrian.*

/** Prototype: writes a view as HTML that the browser can adopt without redrawing it. */
private[marcel] object ServerHtml:
  val AdoptAttribute = "data-marcel-ssr"
  val HoldAttribute = "data-marcel-hold"

  // HTML cannot spell an empty text, nor where one text ends and the next starts.
  private val EmptyTextMarker = "<!---->"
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

  def root(view: Html[?]): String = view match
    case tag: Tag[?] =>
      val out = StringBuilder()
      element(tag.copy(attributes = marks ++ tag.attributes), out)
      out.toString
    case tag: RawTag[?] => throw IllegalArgumentException(s"raw root <${tag.name}>")

  private def marks: List[Attr[Nothing]] =
    List(Attribute("id", "root"), Attribute(AdoptAttribute, ""))

  private def element(html: Html[?], out: StringBuilder): Unit = html match
    case RawTag(name, attributes, innerHtml, _) =>
      open(name, attributes, out)
      out.append(innerHtml).append("</").append(name).append('>'): Unit
    case Tag(name, attributes, children, _) =>
      open(name, attributes, out)
      if !VoidTags(name) then
        val _ = children.foldLeft(false) { (isAfterText, child) =>
          child match
            case Text(value) if value.nonEmpty =>
              if isAfterText then out.append(TextSeparator): Unit
              escape(value, out)
              true
            case Empty | Text(_) =>
              out.append(EmptyTextMarker): Unit
              false
            case nested: Html[?] =>
              element(nested, out)
              false
        }
        out.append("</").append(name).append('>'): Unit

  private def open(name: String, attributes: List[Attr[?]], out: StringBuilder): Unit =
    out.append('<').append(name): Unit
    // Later attributes win, as they do in the browser's virtual DOM.
    val written = attributes.foldLeft(scala.collection.immutable.ListMap.empty[String, String]) {
      case (known, Attribute(key, value)) if key.nonEmpty => known.updated(key, value)
      case (known, NamedAttribute(key)) => known.updated(key, "")
      case (known, PropertyString(key, value)) if key.nonEmpty =>
        known.updated(AttributeOfProperty.getOrElse(key, key), value)
      case (known, PropertyBoolean(key, true)) => known.updated(key, "")
      case (known, _) => known
    }
    written.foreach { (key, value) =>
      out.append(' ').append(key).append("=\""): Unit
      escape(value, out)
      out.append('"'): Unit
    }
    out.append('>'): Unit

  private def escape(text: String, out: StringBuilder): Unit =
    text.foreach {
      case '&' => out.append("&amp;")
      case '<' => out.append("&lt;")
      case '>' => out.append("&gt;")
      case '"' => out.append("&quot;")
      case other => out.append(other)
    }
