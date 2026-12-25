package marcel.effects

import marcel.server.AppPublicUrl
import marcel.i18n.Locale
import scalatags.Text.Frag
import scalatags.Text.all.{a, href, p}
import scalatags.Text.all.given

final case class LinkEmail(subject: String, html: Frag, text: String)

object LinkEmail:

  def render(
      locale: Locale,
      subject: String,
      intro: String,
      action: String,
      expiry: String,
      link: String
  ): LinkEmail =
    LinkEmail(
      subject = subject,
      html = EmailLayout(locale, subject)(p(intro), p(a(href := link)(action)), p(expiry)),
      text = s"$intro\n\n$action: $link\n\n$expiry"
    )

  /** The token rides in the fragment, so it never reaches a server log. */
  def tokenUrl(publicUrl: AppPublicUrl, pagePath: String, token: String): String =
    s"${publicUrl.resolve(pagePath)}#token=$token"
