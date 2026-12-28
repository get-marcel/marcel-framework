package marcel.views

import io.circe.Json
import marcel.i18n.Messages
import marcel.policy.SettledRows
import marcel.read.LiveQueryKey
import marcel.server.PublicPageViews
import marcel.shell.MarcelTyrianApp

/** The views of the app beside it on the class path. The server's `ViewsLoader` creates it. */
private[marcel] final class AppViews extends PublicPageViews:
  private val app: MarcelTyrianApp[?, ?, ?, ?, ?, ?] =
    Class
      .forName("app.App$", true, getClass.getClassLoader)
      .getField("MODULE$")
      .get(null)
      .asInstanceOf[MarcelTyrianApp[?, ?, ?, ?, ?, ?]]

  def html(
      path: String,
      rows: SettledRows[?],
      resultOf: LiveQueryKey => Option[Json],
      messages: Messages
  ): Option[String] =
    app.publicPageHtml(path, rows, resultOf, messages)
