package marcel.views

import marcel.core.RawDb
import marcel.i18n.Messages
import marcel.server.PublicPageViews
import marcel.shell.MarcelTyrianApp
import marcel.sync.AuthorizedViewer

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
      rows: RawDb,
      visitor: AuthorizedViewer[?],
      messages: Messages
  ): Option[String] = app.publicPageHtml(path, rows, visitor, messages)
