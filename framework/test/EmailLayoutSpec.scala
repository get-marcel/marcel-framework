package marcel.test

import marcel.effects.EmailLayout
import marcel.i18n.Locale
import munit.FunSuite
import scalatags.Text.all.*

/** `EmailLayout` is the only HTML shell the framework ships for transactional email. These assert
  * the contract app code depends on: the caller's content survives verbatim and in order, the title
  * is present, everything is escaped, and the result is a complete document a mail client can
  * render (doctype, inline styles, a 600px presentation table).
  */
class EmailLayoutSpec extends FunSuite:

  private def render(title: String)(content: scalatags.Text.Frag*): String =
    EmailLayout(Locale.PtBr, title)(content*).render

  test("wraps the caller's content inside a complete HTML document"):
    val html = render("Welcome")(p("Glad you are here."))
    assert(html.startsWith("<!doctype html>"), s"expected a doctype, got: ${html.take(40)}")
    assert(html.contains("<html lang=\"pt-BR\">"), html)
    assert(html.contains("<head>"), html)
    assert(html.contains("<body"), html)
    assert(html.contains("<p>Glad you are here.</p>"), html)
    assert(html.endsWith("</html>"), s"expected a closed document, got tail: ${html.takeRight(40)}")

  test("the document language is the locale the body was written in"):
    assert(EmailLayout(Locale.En, "Welcome")(p("hi")).render.contains("<html lang=\"en\">"))
    assert(EmailLayout(Locale.PtBr, "Bem-vindo")(p("oi")).render.contains("<html lang=\"pt-BR\">"))

  test("keeps several content fragments, in the order they were passed"):
    val html = render("Order")(p("first"), p("second"), p("third"))
    val positions = List("first", "second", "third").map(html.indexOf)
    assert(positions.forall(_ >= 0), s"a fragment went missing: $html")
    assertEquals(positions.sorted, positions)

  test("puts the title in the document title and in the visible heading"):
    val html = render("Reset your password")(p("body"))
    assert(html.contains("<title>Reset your password</title>"), html)
    assert(html.contains(">Reset your password</h1>"), html)

  test("escapes the title instead of letting it inject markup"):
    val html = render("<script>alert(1)</script> & \"quotes\"")(p("body"))
    assert(!html.contains("<script>"), s"script tag survived escaping: $html")
    assert(html.contains("&lt;script&gt;alert(1)&lt;/script&gt;"), html)
    assert(html.contains("&amp;"), html)

  test("escapes caller content, including attribute values"):
    val html = render("Hi")(a(href := "https://x.com/?a=1&b=2")("link <b>"))
    assert(html.contains("https://x.com/?a=1&amp;b=2"), html)
    assert(html.contains(">link &lt;b&gt;</a>"), html)

  test("emails render as a boring 600px table with inline styles, not a stylesheet"):
    val html = render("Hi")(p("body"))
    assert(html.contains("role=\"presentation\""), html)
    assert(html.contains("width=\"600\""), html)
    assert(html.contains("width:600px;max-width:100%"), html)
    // A <style> block is stripped by enough clients that relying on one is a bug; every rule the
    // layout needs is inline.
    assert(!html.contains("<style"), s"unexpected stylesheet: $html")

  test("declares both color schemes and paints its own background and foreground"):
    val html = render("Hi")(p("body"))
    assert(html.contains("name=\"color-scheme\""), html)
    assert(html.contains("name=\"supported-color-schemes\""), html)
    // Dark-mode clients re-tint backgrounds; without an explicit pair the text can end up the same
    // color as what it sits on.
    assert(html.contains("background-color:#ffffff"), html)
    assert(html.contains("color:#1f2328"), html)
