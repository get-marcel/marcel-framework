package marcel.views

import marcel.i18n.Messages
import marcel.policy.SettledRows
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

  def html(path: String, rows: SettledRows[?], messages: Messages): Option[String] =
    app.publicPageHtml(path, rows, messages)
