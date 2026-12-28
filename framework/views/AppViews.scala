package marcel.views

import io.circe.Json
import marcel.i18n.Messages
import marcel.page.StaticViews
import marcel.policy.SettledRows
import marcel.read.LiveQueryKey
import marcel.routes.{StaticSite, StaticSiteProblem}
import marcel.server.PublicPageViews
import marcel.shell.MarcelTyrianApp

/** The views of the app beside it on the class path. The server's `ViewsLoader` creates it. */
private[marcel] final class AppViews extends PublicPageViews:
  private val app: MarcelTyrianApp[?, ?, ?, ?, ?, ?] =
    objectNamed("app.App").asInstanceOf[MarcelTyrianApp[?, ?, ?, ?, ?, ?]]

  private def objectNamed(name: String): Any =
    Class.forName(s"$name$$", true, getClass.getClassLoader).getField("MODULE$").get(null)

  def html(
      path: String,
      rows: SettledRows[?],
      resultOf: LiveQueryKey => Option[Json],
      messages: Messages
  ): Option[String] =
    app.publicPageHtml(path, rows, resultOf, messages)

  def staticSite(messages: Messages): Either[StaticSiteProblem, StaticSite] =
    val declared =
      try Some(objectNamed(StaticSite.ViewsObject))
      catch case _: ClassNotFoundException => None
    declared match
      case None => app.staticSite(Nil, messages)
      case Some(views: StaticViews) => app.staticSite(views.all, messages)
      case Some(_) => Left(StaticSiteProblem.ViewsUnreadable)
