package marcel.shell

import munit.FunSuite
import org.jsoup.Jsoup
import org.jsoup.nodes.{Comment, Element, TextNode}
import tyrian.*
import tyrian.Html.*

import scala.jdk.CollectionConverters.*

class ServerHtmlSpec extends FunSuite:
  private def written(children: Elem[Nothing]*): Element =
    Jsoup.parseBodyFragment(ServerHtml.page(tagOf(children*))).selectFirst("div#root")

  private def tagOf(children: Elem[Nothing]*): Tag[Nothing] = Tag("div", Nil, children.toList)

  test("the page's root carries the marks the browser looks for"):
    val html = ServerHtml.page(Tag("div", List(_class := "app"), Nil))
    assertEquals(html, """<div id="root" data-marcel-server-page="" class="app"></div>""")

  test("app data stays text, in content and in attributes"):
    val data = """<script>alert("x")</script> & 'y' &amp;"""
    val root = written(p(title := data)(text(data)))
    val paragraph = root.selectFirst("p")
    assertEquals(root.select("script").size, 0)
    assertEquals((paragraph.wholeText, paragraph.attr("title")), (data, data))

  test("every child the view has is a node the browser can match"):
    val root = written(text("a"), text("b"), Empty, text(""), span("c"))
    val nodes = root.childNodes.asScala.toList.map {
      case text: TextNode => s"text ${text.getWholeText}"
      case comment: Comment => s"comment ${comment.getData}"
      case element: Element => element.tagName
      case other => other.nodeName
    }
    assertEquals(nodes, List("text a", "comment ,", "text b", "comment ", "comment ", "span"))

  test("raw HTML left open or closed too often stays inside its element"):
    List(
      "<b>one<!-- two" -> "<b>one<!-- two--></b>",
      "one</div></div>two" -> "onetwo",
      "<textarea>one" -> "<textarea>one</textarea>",
      "<script>one()</script>two" -> "two",
      "<plaintext>one" -> "",
      "<em>a &amp; b</em>" -> "<em>a &amp; b</em>"
    ).foreach { (raw, kept) =>
      val root = written(div().innerHtml(raw), span("after"))
      assertEquals(root.select("> div").html, kept)
      assertEquals(root.select("> span").text, "after")
    }

  test("raw rows keep their cells in a table body"):
    val root = written(table(tbody().innerHtml("<tr><td>1")))
    assertEquals(root.select("tbody > tr > td").text, "1")

  test("a textarea holds its value after the line break that browsers drop"):
    val html = ServerHtml.page(tagOf(textarea(value := "\n<b>first</b>")()))
    assert(html.contains("<textarea>\n\n&lt;b&gt;first&lt;/b&gt;</textarea>"), html)

  test("a textarea without a value holds its text"):
    val html = ServerHtml.page(tagOf(textarea()(text("a < b"), Empty, text(" & c"))))
    assert(html.contains("<textarea>\na &lt; b &amp; c</textarea>"), html)

  test("preformatted text keeps the line break it opens with"):
    val root = written(pre()(text("\none\n")), pre().innerHtml("\ntwo"), pre()(text("three")))
    val kept = root.select("pre").asScala.toList.map(_.wholeText)
    assertEquals(kept, List("\none\n", "\ntwo", "three"))

  test("void elements have no closing tag, and a false property leaves no attribute"):
    val html = ServerHtml.page(
      tagOf(input(_type := "checkbox", checked(true), disabled(false)), br)
    )
    assert(html.contains("""<input type="checkbox" checked="">"""), html)
    assert(html.endsWith("<br></div>"), html)

  test("the last of two equal attributes wins"):
    assertEquals(written(p(title := "a", title := "b")()).selectFirst("p").attr("title"), "b")

  test("a style that would close its own element is refused"):
    val _ = intercept[IllegalArgumentException](written(Tag("style", Nil, List(text("</STYLE>")))))
    val kept = written(Tag("style", Nil, List(text("a > b {}"))))
    assertEquals(kept.selectFirst("style").data, "a > b {}")
