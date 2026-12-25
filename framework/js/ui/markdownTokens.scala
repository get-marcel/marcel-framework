package marcel.ui

import io.circe.Decoder
import io.circe.derivation.{Configuration, ConfiguredDecoder, ConfiguredEnumDecoder}
import marcel.values.{Email, UrlString}
import org.scalajs.dom

import scala.scalajs.js
import scala.util.Try

private[ui] enum MarkdownBlock:
  case Heading(level: HeadingLevel, content: List[MarkdownInline])
  case Paragraph(content: List[MarkdownInline])
  case Text(content: List[MarkdownInline])
  case Code(code: String)
  case Blockquote(blocks: List[MarkdownBlock])
  case ItemList(marker: ListMarker, items: List[MarkdownListItem])
  case Table(header: List[MarkdownTableCell], rows: List[List[MarkdownTableCell]])
  case ThematicBreak
  case RawHtml(raw: String)
  case MathBlock(latex: String)
  case Checkbox(state: TaskState)
  case Space
  case LinkDefinition
  case Unreadable(raw: String)

private[ui] object MarkdownBlock:
  import MarkedTokenNames.given

  given Decoder[MarkdownBlock] =
    ConfiguredDecoder.derived[MarkdownBlock].or(Decoder[String].at("raw").map(Unreadable(_)))

private[ui] enum MarkdownInline:
  case Text(text: PlainText)
  case Escape(text: String)
  case Strong(content: List[MarkdownInline])
  case Emphasis(content: List[MarkdownInline])
  case Strikethrough(content: List[MarkdownInline])
  case CodeSpan(code: String)
  case LineBreak
  case Checkbox(state: TaskState)
  case Link(destination: LinkDestination, title: Option[PlainText], content: List[MarkdownInline])
  case Image(destination: LinkDestination, altText: PlainText)
  case RawHtml(raw: String)
  case MathSpan(latex: String, isDisplay: Boolean)
  case Unreadable(raw: String)

private[ui] object MarkdownInline:
  import MarkedTokenNames.given

  given Decoder[MarkdownInline] =
    ConfiguredDecoder.derived[MarkdownInline].or(Decoder[String].at("raw").map(Unreadable(_)))

private[ui] final case class MarkdownListItem(isTask: Boolean, blocks: List[MarkdownBlock])

private[ui] object MarkdownListItem:
  import MarkedTokenNames.given

  given Decoder[MarkdownListItem] = ConfiguredDecoder.derived

private[ui] enum TaskState:
  case Open, Done

private[ui] object TaskState:
  given Decoder[TaskState] = Decoder[Boolean].map(isChecked => if isChecked then Done else Open)

/** Text whose HTML character references are resolved to characters. */
private[ui] final case class PlainText(value: String)

private[ui] object PlainText:
  given Decoder[PlainText] = Decoder[String].map(markup => PlainText(resolveReferences(markup)))

  // CommonMark's entity grammar; HTML also decodes `&cent` without `;`.
  private val BareAmpersand =
    "&(?!(?:[A-Za-z][A-Za-z0-9]{0,31}|#[0-9]{1,7}|#[xX][0-9A-Fa-f]{1,6});)"

  private def resolveReferences(markup: String): String =
    if !markup.contains('&') then markup
    else
      val referencesOnly = markup.replace("<", "&lt;").replaceAll(BareAmpersand, "&amp;")
      // `<body>` keeps leading spaces.
      new dom.DOMParser()
        .parseFromString(s"<body>$referencesOnly", dom.MIMEType.`text/html`)
        .documentElement
        .textContent

private[ui] final case class MarkdownTableCell(
    content: List[MarkdownInline],
    alignment: Option[CellAlignment]
)

private[ui] object MarkdownTableCell:
  import MarkedTokenNames.given

  given Decoder[MarkdownTableCell] = ConfiguredDecoder.derived

private[ui] enum CellAlignment:
  case Left, Center, Right

private[ui] object CellAlignment:
  import MarkedTokenNames.given

  given Decoder[CellAlignment] = ConfiguredEnumDecoder.derived

private[ui] enum HeadingLevel:
  case H1, H2, H3, H4, H5, H6

private[ui] object HeadingLevel:
  given Decoder[HeadingLevel] =
    Decoder[Int].emapTry(depth => Try(HeadingLevel.fromOrdinal(depth - 1)))

private[ui] enum ListMarker:
  case Bullet
  case Numbered(first: Int)

private[ui] object ListMarker:
  given Decoder[ListMarker] = Decoder[Int].map(Numbered(_)).or(Decoder.const(Bullet))

private[ui] enum LinkDestination:
  case Web(url: UrlString)
  case Mail(address: Email)
  case Unsupported

private[ui] object LinkDestination:
  def of(href: String): LinkDestination =
    UrlString.parse(href) match
      case Right(url) => Web(url)
      case Left(_) => mailAddress(href).fold(Unsupported)(Mail(_))

  private def mailAddress(href: String): Option[Email] =
    Try(new dom.URL(href)).toOption
      .filter(_.protocol == "mailto:")
      .flatMap(url => Try(js.URIUtils.decodeURIComponent(url.pathname)).toOption)
      .flatMap(Email.parse(_).toOption)

  given Decoder[LinkDestination] = Decoder[PlainText].map(href => of(href.value))

private object MarkedTokenNames:
  given Configuration = Configuration.default
    .withDiscriminator("type")
    .withTransformConstructorNames {
      case "ItemList" => "list"
      case "ThematicBreak" => "hr"
      case "RawHtml" => "html"
      case "LinkDefinition" => "def"
      case "Emphasis" => "em"
      case "Strikethrough" => "del"
      case "LineBreak" => "br"
      case name => name.toLowerCase
    }
    .withTransformMemberNames {
      case "level" => "depth"
      case "content" | "blocks" => "tokens"
      case "code" | "altText" => "text"
      case "destination" => "href"
      case "alignment" => "align"
      case "marker" => "start"
      case "state" => "checked"
      case "isTask" => "task"
      case name => name
    }
