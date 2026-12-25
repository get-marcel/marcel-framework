package marcel.test

import marcel.server.AppPublicUrl
import marcel.effects.{InvitationEmail, InvitationUrl}
import marcel.i18n.{I18nCatalogs, Locales}
import munit.FunSuite

import java.net.URI

class InvitationEmailSpec extends FunSuite:

  private val english = I18nCatalogs.empty(Locales.frameworkDefault).default
  private val link = "https://app.example.com/auth/accept-invitation#token=inv.m.1.5.AAAA"

  test("the link keeps the token in the fragment of the accept page"):
    val publicUrl = AppPublicUrl.parse("https://app.example.com").getOrElse(fail("url"))
    val built = URI.create(InvitationUrl.of(publicUrl, "inv.m.1.5.AAAA"))
    assertEquals(built.getPath, "/auth/accept-invitation")
    assertEquals(built.getRawQuery, null)
    assertEquals(built.getRawFragment, "token=inv.m.1.5.AAAA")

  test("the email carries the link and the lifetime in days"):
    val email = InvitationEmail.render(english, link, 7)
    assertEquals(email.subject, "You have been invited")
    assert(email.text.contains(link), email.text)
    assert(email.text.contains("valid for 7 days"), email.text)
    assert(email.html.render.contains(s"""href="$link""""), email.html.render)
    assert(email.html.render.contains("valid for 7 days"), email.html.render)

  test("the email states the lifetime it was given"):
    val email = InvitationEmail.render(english, link, 2)
    assert(email.text.contains("valid for 2 days"), email.text)
