package marcel.ui

import marcel.test.FakeCustomElements
import marcel.ui.MarkedFixtures.MarkedFixture
import munit.FunSuite
import tyrian.*

import scala.annotation.tailrec
import scala.collection.mutable
import scala.scalajs.js

/** Stands in for the vendored `marked`. It replays real `marked@18.1.3` output but takes every math
  * token from the extension it receives, and fails when that extension would split text or blocks
  * differently from the recorded output.
  */
final class FakeMarked(options: js.Dynamic) extends js.Object:
  def lexer(source: String): js.Array[js.Dynamic] =
    MarkdownSpec.lexedSources += source
    val recorded = js.JSON.parse(MarkdownSpec.tokensFor(source)).asInstanceOf[js.Array[js.Dynamic]]
    MarkedReplay(options.extensions.asInstanceOf[js.Array[js.Dynamic]]).topLevel(source, recorded)

private final class MarkedReplay(extensions: js.Array[js.Dynamic]):
  private val blockMath = extensionAt("block")
  private val inlineMath = extensionAt("inline")

  def topLevel(source: String, tokens: js.Array[js.Dynamic]): js.Array[js.Dynamic] =
    val offsets = tokens.toList.scanLeft(0)((offset, token) => offset + rawOf(token).length)
    js.Array(tokens.toList.zip(offsets).map((token, offset) => block(token, source.drop(offset)))*)

  private def block(token: js.Dynamic, rest: String): js.Dynamic =
    val claimed = claim(blockMath, rest)
    if typeOf(token).contains("mathblock") then
      // marked folds a lone newline after a block into that block's raw.
      claimed
        .filter(math => Set(rawOf(math), rawOf(math) + "\n").contains(rawOf(token)))
        .getOrElse(mismatch(token))
    else if claimed.isDefined || isCutEarlier(token, rest) then mismatch(token)
    else nested(token)

  private def isCutEarlier(token: js.Dynamic, rest: String): Boolean =
    typeOf(token).contains("paragraph") &&
      startOf(blockMath, rest.drop(1)).exists(_ + 1 < rawOf(token).length)

  private def nested(value: js.Dynamic): js.Dynamic =
    if js.Array.isArray(value) then
      val elements = value.asInstanceOf[js.Array[js.Dynamic]].toList.map(nested)
      js.Array(inlineRuns(elements)*).asInstanceOf[js.Dynamic]
    else if isObject(value) then
      js.Object
        .keys(value.asInstanceOf[js.Object])
        .foreach(key => value.updateDynamic(key)(nested(value.selectDynamic(key))))
      value
    else value

  private def inlineRuns(tokens: List[js.Dynamic]): List[js.Dynamic] =
    tokens.span(isRunPart) match
      case (Nil, Nil) => Nil
      case (Nil, other :: rest) => other :: inlineRuns(rest)
      case (run, rest) => replayRun(run) ++ inlineRuns(rest)

  private def isRunPart(token: js.Dynamic): Boolean =
    isObject(token) && (typeOf(token).contains("mathspan") ||
      typeOf(token).contains("text") && js.isUndefined(token.tokens))

  private def replayRun(recorded: List[js.Dynamic]): List[js.Dynamic] =
    val derived = relex(recorded.map(rawOf).mkString, Nil)
    if shape(derived) != shape(recorded) then
      sys.error(s"the extension splits ${shape(recorded)} as ${shape(derived)}")
    recorded
      .zip(derived)
      .map((recordedToken, derivedToken) =>
        if isText(recordedToken) then recordedToken else derivedToken
      )

  @tailrec
  private def relex(source: String, found: List[js.Dynamic]): List[js.Dynamic] =
    if source.isEmpty then found.reverse
    else
      claim(inlineMath, source) match
        case Some(math) => relex(source.drop(rawOf(math).length), math :: found)
        case None =>
          val cut = startOf(inlineMath, source.drop(1)).fold(source.length)(_ + 1)
          val merged = found match
            case previous :: earlier if isText(previous) =>
              textToken(rawOf(previous) + source.take(cut)) :: earlier
            case _ => textToken(source.take(cut)) :: found
          relex(source.drop(cut), merged)

  private def shape(tokens: List[js.Dynamic]): List[(Boolean, String)] =
    tokens.map(token => (isText(token), rawOf(token)))

  private def mismatch(token: js.Dynamic): Nothing =
    sys.error(s"the extension disagrees with marked at ${js.JSON.stringify(token)}")

  private def extensionAt(level: String): js.Dynamic =
    extensions
      .find(_.level.asInstanceOf[String] == level)
      .getOrElse(sys.error(s"no $level extension"))

  private def claim(extension: js.Dynamic, source: String): Option[js.Dynamic] =
    extension.tokenizer(source).asInstanceOf[js.UndefOr[js.Dynamic]].toOption

  private def startOf(extension: js.Dynamic, source: String): Option[Int] =
    extension.start(source).asInstanceOf[js.UndefOr[Int]].toOption

  private def textToken(raw: String): js.Dynamic = js.Dynamic.literal(`type` = "text", raw = raw)

  private def isText(token: js.Dynamic): Boolean = typeOf(token).contains("text")

  private def typeOf(token: js.Dynamic): Option[String] =
    token.`type`.asInstanceOf[js.UndefOr[String]].toOption

  private def rawOf(token: js.Dynamic): String = token.raw.asInstanceOf[String]

  private def isObject(value: js.Dynamic): Boolean =
    js.typeOf(value) == "object" && (value: Any) != null

object MarkdownSpec:
  private val unknownTypes = MarkedFixture(
    "unknown token types",
    """[{"type":"footnotes","raw":"[^1]: a note"},{"type":"paragraph","raw":"x^2","text":"x^2","tokens":[{"type":"text","raw":"x","text":"x"},{"type":"sup","raw":"^2"}]}]"""
  )

  private val tokensBySource: Map[String, String] =
    (unknownTypes :: MarkedFixtures.all).map(fixture => fixture.source -> fixture.tokens).toMap

  val lexedSources: mutable.ListBuffer[String] = mutable.ListBuffer.empty

  def unknownTypesSource: String = unknownTypes.source

  def tokensFor(source: String): String =
    tokensBySource.getOrElse(
      source,
      if source.forall(char => char.isLetterOrDigit || char == ' ') then plainParagraph(source)
      else sys.error(s"no fixture: $source")
    )

  // marked lexes a line of words and spaces as one paragraph of one text.
  private def plainParagraph(source: String): String =
    val text = js.Dynamic.literal(`type` = "text", raw = source, text = source)
    js.JSON.stringify(
      js.Array(
        js.Dynamic
          .literal(`type` = "paragraph", raw = source, text = source, tokens = js.Array(text))
      )
    )

class MarkdownSpec extends FunSuite:

  private val browserGlobals: js.Dynamic = js.Dynamic.global.globalThis

  private val fakeBrowser = List("document", "DOMParser")

  override def beforeAll(): Unit =
    FakeCustomElements.install()
    val _ = js.eval(
      """
      globalThis.document = { createElement: tagName => ({ tagName }) };
      globalThis.DOMParser = class {
        parseFromString(markup, type) {
          if (type !== "text/html" || !markup.startsWith("<body>") || markup.includes("<", 1))
            throw new Error("not text with references: " + markup);
          const named = { amp: "&", lt: "<", le: "\u2264", cent: "\u00a2" };
          const textContent = markup.slice(6).replace(/&(#\d+|\w+);|&(cent)/g, (reference, name, legacy) =>
            name === undefined ? named[legacy]
              : name.startsWith("#") ? String.fromCodePoint(Number(name.slice(1))) : named[name]);
          return { documentElement: { textContent } };
        }
      };
      """
    )

  override def afterAll(): Unit =
    FakeCustomElements.uninstall()
    fakeBrowser.foreach(js.special.delete(browserGlobals, _))

  override def beforeEach(context: BeforeEach): Unit =
    browserGlobals.updateDynamic("marked")(
      js.Dynamic.literal(Marked = js.constructorOf[FakeMarked])
    )

  override def afterEach(context: AfterEach): Unit =
    List("marked", "katex").foreach(js.special.delete(browserGlobals, _))

  private def rendered(source: String): String = Markdown[Unit](source).render

  private def tagNames(elem: Elem[?]): List[String] = elem match
    case tag: Tag[?] => tag.name :: tag.children.flatMap(tagNames)
    case _ => Nil

  private def texts(elem: Elem[?]): List[String] = elem match
    case tag: Tag[?] => tag.children.flatMap(texts)
    case Text(value) => List(value)
    case _ => Nil

  private def mathWidgets(elem: Elem[?]): List[Tag[?]] = elem match
    case tag: Tag[?] if tag.name == "marcel-markdown-math" => List(tag)
    case tag: Tag[?] => tag.children.flatMap(mathWidgets)
    case _ => Nil

  private def hrefs(html: String): List[String] =
    "href=\"([^\"]*)\"".r.findAllMatchIn(html).map(_.group(1)).toList

  private val codeSpan =
    "<code class=\"rounded bg-muted px-[0.3rem] py-[0.2rem] font-mono\">"
  private val codeBlock =
    "<pre class=\"overflow-x-auto rounded-md bg-muted p-3 font-mono text-body\"><code>"

  test("a tutor reply renders headings, a numbered list, a table and a quote"):
    val html = rendered(MarkedFixtures.tutorReply.source)
    assert(
      html.contains(
        "<h1 class=\"text-section\">Exercício: soma de frações</h1>"
      ),
      html
    )
    assert(
      html.contains("<h2 class=\"text-section\">Passo a passo</h2>"),
      html
    )
    assert(
      html.contains(
        "<li class=\"space-y-2\"><span>Encontre o <strong class=\"font-semibold\">denominador comum</strong>: " +
          s"${codeSpan}8</code>.</span></li>"
      ),
      html
    )
    assert(
      html.contains("<th class=\"h-10 px-2 align-middle text-label text-right\">Decimal</th>"),
      html
    )
    assert(html.contains("<td class=\"p-2 align-middle text-right\">0,625</td>"), html)
    assert(
      html.contains(
        "<p>Dica: uma pizza de R$ 10 dividida em 8 fatias custa R$ 1,25 por fatia.</p>"
      ),
      html
    )

  test("without KaTeX each formula shows its LaTeX source, display math as a block"):
    val html = rendered(MarkedFixtures.tutorReply.source)
    assert(
      html.contains(s"<p>Vamos calcular $codeSpan\\frac{1}{4} + \\frac{3}{8}</code>.</p>"),
      html
    )
    assert(
      html.contains(s"$codeBlock\\frac{2}{8} + \\frac{3}{8} = \\frac{5}{8}</code></pre>"),
      html
    )

  test("with KaTeX loaded each mounted formula is typeset as MathML in its display mode"):
    val typesetCalls = mutable.ListBuffer.empty[String]
    val render: js.Function3[String, js.Dynamic, js.Object, Unit] = (latex, target, options) =>
      typesetCalls += js.JSON.stringify(
        js.Dynamic.literal(latex = latex, target = target.tagName, options = options)
      ): Unit
    browserGlobals.updateDynamic("katex")(js.Dynamic.literal(render = render))
    val formulas = mathWidgets(Markdown[Unit](MarkedFixtures.mathEdges.source))
    formulas.foreach(widget => FakeCustomElements.insert(FakeCustomElements.create(widget)))
    def typeset(latex: String, isDisplay: Boolean) =
      s"""{"latex":"$latex","target":"span","options":""" +
        s"""{"output":"mathml","displayMode":$isDisplay,"throwOnError":false}}"""
    assertEquals(
      typesetCalls.toList,
      List(
        typeset("x^2", isDisplay = false),
        typeset("y", isDisplay = false),
        typeset("z", isDisplay = true),
        typeset("a + b", isDisplay = true),
        typeset("a", isDisplay = true)
      )
    )
    assertEquals(
      formulas.map(_.attributes.collectFirst { case Attribute("class", value) => value }),
      List(
        None,
        None,
        Some("block overflow-x-auto"),
        Some("block overflow-x-auto"),
        Some("block overflow-x-auto")
      )
    )

  test("dollar amounts stay text while $…$, \\(…\\), $$…$$ and \\[…\\] become math"):
    val html = rendered(MarkedFixtures.mathEdges.source)
    assert(
      html.contains(
        s"<p>Custa R$$ 10, ou $$5 e $$10, mas ${codeSpan}x^2</code> e ${codeSpan}y</code> e " +
          s"${codeSpan}z</code> são fórmulas; $$$$ aberto.</p>"
      ),
      html
    )
    assert(html.contains(s"${codeBlock}a + b</code></pre>"), html)
    assert(html.contains(s"<p>${codeSpan}a</code> texto depois</p>"), html)

  test("math delimiters follow the pandoc rules inline and own their lines as blocks"):
    assertEquals(
      rendered(MarkedFixtures.mathDelimiters.source),
      "<div class=\"space-y-3 break-words\" data-slot=\"markdown\">" +
        s"<p>Texto: $$x $$, $$x$$5, (), $$5, ou ${codeSpan}y</code>, ${codeSpan}a\\$$b</code> e " +
        s"${codeSpan}k</code> no meio.</p>" +
        s"${codeBlock}a</code></pre>" +
        "<p>$$\np</p><p>q\n$$</p>" +
        s"${codeBlock}$$$$c$$$$</code></pre>" +
        s"<p>Antes</p>${codeBlock}d</code></pre>" +
        "<p>Mais\n$$ aberto\nfim</p></div>"
    )

  test("inline formatting maps to strong, em, del, code and line breaks"):
    val html = rendered(MarkedFixtures.inlineFormatting.source)
    assert(
      html.contains(
        "<p><strong class=\"font-semibold\">bold</strong> <em>em</em> <del>gone</del> " +
          s"${codeSpan}a<b></code> line<br></br>break * <b>raw</b> &</p>"
      ),
      html
    )

  test("raw HTML and code stay text, never elements"):
    val inline = Markdown[Unit](MarkedFixtures.inlineFormatting.source)
    assert(!tagNames(inline).contains("b"), tagNames(inline))
    assert(texts(inline).containsSlice(List("<b>", "raw", "</b>")), texts(inline))
    val blocks = Markdown[Unit](MarkedFixtures.blocks.source)
    assertEquals(tagNames(blocks).count(_ == "div"), 1)
    assert(texts(blocks).contains("<div onclick=\"x()\">hi</div>"), texts(blocks))
    assert(texts(blocks).contains("val x = \"<b>\""), texts(blocks))

  test("blocks render quotes, rules and small headings and drop link definitions"):
    val html = rendered(MarkedFixtures.blocks.source)
    assert(
      html.contains("<p class=\"whitespace-pre-wrap\"><div onclick=\"x()\">hi</div></p>"),
      html
    )
    assert(
      html.contains(
        "<blockquote class=\"space-y-2 border-l-2 border-border pl-4 text-muted-foreground\">" +
          "<p>quoted <em>text</em></p></blockquote><hr class=\"border-border\"></hr>"
      ),
      html
    )
    assert(
      html.endsWith("<h6 class=\"text-label text-muted-foreground\">small</h6></div>"),
      html
    )

  test("lists keep task state, start numbers, nesting and loose paragraphs"):
    val html = rendered(MarkedFixtures.lists.source)
    val checkboxes = "<input [^>]*>".r.findAllIn(html).toList
    assertEquals(checkboxes.size, 2)
    assert(checkboxes.forall(_.contains("disabled=\"\"")), checkboxes)
    assertEquals(checkboxes.map(_.contains("checked=\"true\"")), List(false, true))
    assert(html.contains("<li class=\"list-none space-y-2\"><input"), html)
    assert(html.contains("<ol class=\"list-decimal space-y-1 pl-6\" start=\"3\">"), html)
    assert(
      html.contains(
        "<span>four</span><ul class=\"list-disc space-y-1 pl-6\"><li class=\"space-y-2\"><span>nested</span></li></ul>"
      ),
      html
    )
    assert(
      html.contains("<li class=\"space-y-2\"><p>loose one</p><p>second paragraph</p></li>"),
      html
    )

  test("a loose task list shows each checkbox once, inside its paragraph"):
    val html = rendered(MarkedFixtures.looseTaskList.source)
    val checkbox = "<input [^>]*></input>".r
    assertEquals(
      checkbox.replaceAllIn(html, "[input]"),
      "<div class=\"space-y-3 break-words\" data-slot=\"markdown\">" +
        "<ul class=\"list-disc space-y-1 pl-6\">" +
        "<li class=\"list-none space-y-2\"><p>[input]open</p></li>" +
        "<li class=\"list-none space-y-2\"><p>[input]done</p></li></ul></div>"
    )
    assertEquals(
      checkbox.findAllIn(html).map(_.contains("checked=\"true\"")).toList,
      List(false, true)
    )

  test("links open only web and mail destinations, web ones in a new tab"):
    val html = rendered(MarkedFixtures.links.source)
    assertEquals(
      hrefs(html),
      List(
        "https://example.com",
        "mailto:ana@example.com",
        "https://example.com/c.png",
        "https://auto.example.org"
      )
    )
    assert(
      html.contains(
        "<a href=\"https://example.com\" class=\"font-medium text-primary underline underline-offset-4\" " +
          "target=\"_blank\" rel=\"noopener noreferrer\" title=\"Example\">site</a>"
      ),
      html
    )
    assert(html.contains("<span>bad</span> <span>rel</span>"), html)
    assert(html.contains("rel=\"noopener noreferrer\">chart</a>"), html)

  test("character references show as their characters outside code"):
    val markdown = Markdown[Unit](MarkedFixtures.characterReferences.source)
    assertEquals(
      texts(markdown),
      List("Tom & Jerry \u2264 5 ", "link", " ", "a & b", " ", "c &amp;", " x < y <z", "&amp;")
    )
    val html = markdown.render
    assertEquals(hrefs(html), List("https://example.com/?a=1&b=2", "https://example.com/i.png"))
    assert(html.contains("title=\"t & u\""), html)

  test("a bare ampersand stays text even where HTML would decode a legacy reference"):
    val markdown = Markdown[Unit](MarkedFixtures.bareAmpersands.source)
    assertEquals(texts(markdown), List("map", " custa 5 &cent agora"))
    assertEquals(hrefs(markdown.render), List("https://example.com/?q=a&center=1"))

  test("table cells follow their column alignment"):
    val html = rendered(MarkedFixtures.tableAlignment.source)
    val alignments =
      "<t[hd] class=\"[^\"]*(text-[a-z]+)\">".r.findAllMatchIn(html).map(_.group(1)).toList
    assertEquals(
      alignments,
      List.fill(2)(List("text-left", "text-center", "text-right", "text-left")).flatten
    )

  test("a token type the model does not know shows its raw text"):
    assertEquals(
      rendered(MarkdownSpec.unknownTypesSource),
      "<div class=\"space-y-3 break-words\" data-slot=\"markdown\">" +
        "<p class=\"whitespace-pre-wrap\">[^1]: a note</p><p>x^2</p></div>"
    )

  test("without marked the source shows as plain text with its line breaks"):
    js.special.delete(browserGlobals, "marked")
    assertEquals(
      Markdown[Unit]("# Not lexed\n\n**kept**", cls = "text-body").render,
      "<div class=\"whitespace-pre-wrap break-words text-body\" data-slot=\"markdown\"># Not lexed\n\n**kept**</div>"
    )

  test("cls is added to the container"):
    assert(
      Markdown[Unit](MarkedFixtures.tableAlignment.source, cls = "text-body").render.startsWith(
        "<div class=\"space-y-3 break-words text-body\" data-slot=\"markdown\">"
      )
    )

  test("a repeated source is lexed once until newer sources evict it"):
    def lexCount(source: String) = MarkdownSpec.lexedSources.count(_ == source)
    (0 until 256).foreach(index => rendered(s"cache $index"))
    List("cache 0", "cache extra", "cache 0", "cache 1").foreach(rendered)
    assertEquals((lexCount("cache 0"), lexCount("cache 1")), (1, 2))
