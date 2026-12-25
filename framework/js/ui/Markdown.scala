package marcel.ui

import marcel.page.Link
import tyrian.*
import tyrian.Html.*

import scala.scalajs.js

/** Markdown with TeX math, such as an LLM reply, rendered as typed HTML.
  *
  * It lexes with the app's vendored `marked` and typesets math with its vendored KaTeX; the `llms`
  * skill lists both files. Without `marked` the source shows as plain text with its line breaks;
  * without KaTeX each formula shows as its LaTeX source.
  *
  * Math is `$…$` or `\(…\)` inline and `$$…$$` or `\[…\]` for display. A `$` before a space, or one
  * closing before a digit, stays text, so `R$ 10` and `$5 e $10` read as prices.
  *
  * Every text is escaped and raw HTML shows as text. Links open only http(s) and mailto
  * destinations, http(s) in a new tab; images show as a link labelled with their alt text.
  *
  * ```scala
  * div(_class := "rounded-lg bg-muted px-4 py-3 text-body")(
  *   Markdown(message.content)
  * )
  * ```
  */
object Markdown:
  private val ContainerClasses = "space-y-3 break-words"
  private val CodeBlockClasses = "overflow-x-auto rounded-md bg-muted p-3 font-mono text-body"
  private val CodeSpanClasses = "rounded bg-muted px-[0.3rem] py-[0.2rem] font-mono"
  private val LinkClasses = "font-medium text-primary underline underline-offset-4"
  private val NewTab: List[Attr[Nothing]] = List(target := "_blank", rel := "noopener noreferrer")

  def apply[M](source: String, cls: String = ""): Html[M] =
    MarkedLexer.parse(source) match
      case MarkdownParse.Parsed(content) =>
        div(
          _class := ClassNames(s"$ContainerClasses $cls"),
          attribute("data-slot", "markdown")
        )(
          blocks[M](content, MathRendering.available)*
        )
      case MarkdownParse.LibraryMissing =>
        div(
          _class := ClassNames(s"whitespace-pre-wrap break-words $cls"),
          attribute("data-slot", "markdown")
        )(text(source))

  private def blocks[M](content: List[MarkdownBlock], math: MathRendering): List[Html[M]] =
    content.flatMap(block(_, math))

  private def block[M](markdownBlock: MarkdownBlock, math: MathRendering): Option[Html[M]] =
    markdownBlock match
      case MarkdownBlock.Heading(level, content) => Some(heading(level, inlines(content, math)))
      case MarkdownBlock.Paragraph(content) => Some(p(inlines[M](content, math)*))
      case MarkdownBlock.Text(content) => Some(span(inlines[M](content, math)*))
      case MarkdownBlock.Code(source) => Some(codeBlock(source))
      case MarkdownBlock.Blockquote(children) =>
        Some(
          blockquote(_class := "space-y-2 border-l-2 border-border pl-4 text-muted-foreground")(
            blocks[M](children, math)*
          )
        )
      case MarkdownBlock.ItemList(marker, items) => Some(itemList(marker, items, math))
      case MarkdownBlock.Table(header, rows) => Some(table(header, rows, math))
      case MarkdownBlock.ThematicBreak => Some(hr(_class := "border-border"))
      case MarkdownBlock.MathBlock(latex) =>
        math match
          case MathRendering.Katex => Some(typeset(latex, isDisplay = true))
          case MathRendering.LatexSource => Some(codeBlock(latex))
      case MarkdownBlock.RawHtml(raw) => Some(preservedText(raw))
      case MarkdownBlock.Unreadable(raw) => Some(preservedText(raw))
      case MarkdownBlock.Checkbox(state) => Some(taskCheckbox(state))
      case MarkdownBlock.Space | MarkdownBlock.LinkDefinition => None

  private def heading[M](level: HeadingLevel, content: List[Elem[M]]): Html[M] = level match
    case HeadingLevel.H1 => h1(_class := "text-section")(content*)
    case HeadingLevel.H2 => h2(_class := "text-section")(content*)
    case HeadingLevel.H3 => h3(_class := "text-label")(content*)
    case HeadingLevel.H4 => h4(_class := "text-label")(content*)
    case HeadingLevel.H5 => h5(_class := "text-label")(content*)
    case HeadingLevel.H6 => h6(_class := "text-label text-muted-foreground")(content*)

  private def itemList[M](
      marker: ListMarker,
      items: List[MarkdownListItem],
      math: MathRendering
  ): Html[M] =
    val listItems = items.map(listItem[M](_, math))
    marker match
      case ListMarker.Bullet => ul(_class := "list-disc space-y-1 pl-6")(listItems*)
      case ListMarker.Numbered(first) =>
        val startAttribute = Option.when(first != 1)(attribute("start", first.toString))
        ol((_class := "list-decimal space-y-1 pl-6") :: startAttribute.toList)(listItems*)

  private def listItem[M](item: MarkdownListItem, math: MathRendering): Html[M] =
    val marker = if item.isTask then "list-none " else ""
    li(_class := s"${marker}space-y-2")(blocks[M](item.blocks, math)*)

  private def taskCheckbox[M](state: TaskState): Html[M] =
    Checkbox.render[M](
      name = "",
      elemId = "",
      checked = state == TaskState.Done,
      disabled = true,
      required = false,
      cls = "mr-2 inline-block align-middle",
      onClick = None,
      attrs = Nil
    )

  private def table[M](
      header: List[MarkdownTableCell],
      rows: List[List[MarkdownTableCell]],
      math: MathRendering
  ): Html[M] =
    def cells(row: List[MarkdownTableCell], isHeader: Boolean): List[Html[M]] =
      row.map { cell =>
        val content = inlines[M](cell.content, math)
        val alignment = cell.alignment match
          case Some(CellAlignment.Center) => "text-center"
          case Some(CellAlignment.Right) => "text-right"
          case Some(CellAlignment.Left) | None => "text-left"
        if isHeader then th(_class := s"h-10 px-2 align-middle text-label $alignment")(content*)
        else td(_class := s"p-2 align-middle $alignment")(content*)
      }
    Table()(
      TableHeader()(TableRow()(cells(header, isHeader = true)*)),
      TableBody()(rows.map(row => TableRow()(cells(row, isHeader = false)*))*)
    )

  private def inlines[M](content: List[MarkdownInline], math: MathRendering): List[Elem[M]] =
    content.map(inlineElement(_, math))

  private def inlineElement[M](markdownInline: MarkdownInline, math: MathRendering): Elem[M] =
    markdownInline match
      case MarkdownInline.Text(PlainText(value)) => text(value)
      case MarkdownInline.Escape(value) => text(value)
      case MarkdownInline.Strong(content) =>
        strong(_class := "font-semibold")(inlines[M](content, math)*)
      case MarkdownInline.Emphasis(content) => em(inlines[M](content, math)*)
      case MarkdownInline.Strikethrough(content) => del(inlines[M](content, math)*)
      case MarkdownInline.CodeSpan(source) => codeSpan(source)
      case MarkdownInline.LineBreak => br()
      case MarkdownInline.Checkbox(state) => taskCheckbox(state)
      case MarkdownInline.Link(destination, title, content) =>
        val titleAttribute = title.map(titleText => attribute("title", titleText.value)).toList
        val label = inlines[M](content, math)
        destination match
          case LinkDestination.Web(url) => Link(url, LinkClasses, NewTab ++ titleAttribute)(label*)
          case LinkDestination.Mail(address) => Link(address, LinkClasses, titleAttribute)(label*)
          case LinkDestination.Unsupported => span(label*)
      case MarkdownInline.Image(LinkDestination.Web(url), altText) =>
        Link(url, LinkClasses, NewTab)(
          text(if altText.value.isBlank then url.value else altText.value)
        )
      case MarkdownInline.Image(_, altText) => text(altText.value)
      case MarkdownInline.RawHtml(raw) => text(raw)
      case MarkdownInline.MathSpan(latex, isDisplay) =>
        math match
          case MathRendering.Katex => typeset(latex, isDisplay)
          case MathRendering.LatexSource => codeSpan(latex)
      case MarkdownInline.Unreadable(raw) => text(raw)

  private def typeset[M](latex: String, isDisplay: Boolean): Html[M] =
    val placement = if isDisplay then "block overflow-x-auto" else ""
    MarkdownMath[M](MathFormula(latex, isDisplay), placement)(event => event)

  private def codeBlock[M](source: String): Html[M] =
    pre(_class := CodeBlockClasses)(code(text(source)))

  private def codeSpan[M](source: String): Html[M] =
    code(_class := CodeSpanClasses)(text(source))

  private def preservedText[M](raw: String): Html[M] =
    p(_class := "whitespace-pre-wrap")(text(raw.stripTrailing))

private enum MathRendering:
  case Katex
  case LatexSource

private object MathRendering:
  def available: MathRendering =
    if js.typeOf(js.Dynamic.global.katex) == "undefined" then LatexSource else Katex
