package marcel.shell

import marcel.core.RawDb
import marcel.i18n.Messages
import marcel.routes.{AppTitle, PublicPageVisit, PublicPages, Routes}
import marcel.runtime.AppBasePath

import org.scalajs.dom.window

import scala.util.control.NonFatal

/** `appTitle` is the title `web/index.html` declares. */
private[marcel] final case class TabTitle(
    appTitle: String,
    path: String,
    text: String,
    source: Option[TitleSource] = None
):

  /** Keeps the shown title while the page's row has not arrived. */
  def follow(openPath: String, pages: PublicPages, rows: RawDb, messages: Messages): TabTitle =
    val openSource = TitleSource(openPath, pages, rows, messages)
    if source.exists(_.isSame(openSource)) then this
    else
      val openText = pages.visit(openPath) match
        case None => appTitle
        case Some(visit) =>
          titleOf(visit, rows, messages).getOrElse(if openPath == path then text else appTitle)
      copy(path = openPath, text = openText, source = Some(openSource))

  private def titleOf(visit: PublicPageVisit, rows: RawDb, messages: Messages): Option[String] =
    try
      visit
        .infoFrom(key => rows.get(key.entity).flatMap(_.get(key.ref)))
        .map(_.titleIn(messages).getOrElse(appTitle))
    catch
      case NonFatal(error) =>
        window.console.error(
          s"[marcel] DescribedPage ${visit.path} failed to describe itself: $error"
        )
        Some(appTitle)

private[marcel] final case class TitleSource(
    path: String,
    pages: PublicPages,
    rows: RawDb,
    messages: Messages
):
  // By reference: comparing rows would cost more than the title.
  def isSame(other: TitleSource): Boolean =
    path == other.path && (pages eq other.pages) && (rows eq other.rows) &&
      (messages eq other.messages)

private[marcel] object TabTitle:

  def atBoot: TabTitle =
    val document = window.document
    val appTitle = Option(document.querySelector(s"meta[name='${AppTitle.MetaName}']"))
      .flatMap(element => Option(element.getAttribute("content")))
    val pagePath = AppBasePath.pagePath(window.location.pathname, AppBasePath.current)
    TabTitle(
      appTitle = appTitle.getOrElse(document.title),
      path = Routes.pathOf(pagePath.getOrElse(Routes.RootPath)),
      text = document.title
    )
