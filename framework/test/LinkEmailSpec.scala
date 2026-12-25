package marcel.test

import marcel.server.AppPublicUrl
import marcel.effects.LinkEmail
import marcel.i18n.Locale
import munit.FunSuite

import java.net.URI

class LinkEmailSpec extends FunSuite:

  private val email = LinkEmail.render(
    Locale.En,
    subject = "Subject line",
    intro = "Intro line",
    action = "Do the thing",
    expiry = "Valid for a while",
    link = "https://app.example.com/page#token=abc"
  )

  test("the plain text carries the intro, the labelled link and the expiry in order"):
    assertEquals(
      email.text,
      "Intro line\n\nDo the thing: https://app.example.com/page#token=abc\n\nValid for a while"
    )

  test("the html links the action text to the link"):
    val html = email.html.render
    assert(html.contains("""<a href="https://app.example.com/page#token=abc">Do the thing</a>"""))
    assert(html.contains("Valid for a while"), html)
    assertEquals(email.subject, "Subject line")

  test("the token url keeps the token in the fragment of the given page"):
    val publicUrl = AppPublicUrl.parse("https://app.example.com").getOrElse(fail("url"))
    val built = URI.create(LinkEmail.tokenUrl(publicUrl, "auth/some-page", "t0k"))
    assertEquals(built.getPath, "/auth/some-page")
    assertEquals(built.getRawQuery, null)
    assertEquals(built.getRawFragment, "token=t0k")
