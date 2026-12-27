package marcel.shell

import marcel.core.RawDb
import marcel.i18n.Messages
import marcel.routes.{AppTitle, PublicPageVisit, PublicPages, Routes}
import marcel.runtime.AppBasePath

import org.scalajs.dom.window

import scala.util.control.NonFatal

/** `appTitle` is the title `web/index.html` declares. */
private[marcel] final case class TabTitle(appTitle: String, text: String, origin: TitleOrigin):

  /** Keeps the shown title while the page's row has not arrived. */
  def follow(source: TitleSource): TabTitle =
    if origin.isFrom(source) then this
    else
      val waitingText = if source.path == origin.path then text else appTitle
      val openText = source.pages
        .visit(source.path)
        .fold(appTitle)(titleOf(_, source).getOrElse(waitingText))
      copy(text = openText, origin = TitleOrigin.Followed(source))

  private def titleOf(visit: PublicPageVisit, source: TitleSource): Option[String] =
    try
      visit
        .infoFrom(key => source.rows.get(key.entity).flatMap(_.get(key.ref)))
        .map(_.titleIn(source.messages).getOrElse(appTitle))
    catch
      case NonFatal(error) =>
        window.console.error(
          s"[marcel] DescribedPage ${visit.path} failed to describe itself: $error"
        )
        Some(appTitle)

private[marcel] enum TitleOrigin:
  case Served(servedPath: String)
  case Followed(source: TitleSource)

  def path: String = this match
    case Served(servedPath) => servedPath
    case Followed(source) => source.path

  def isFrom(open: TitleSource): Boolean = this match
    case Served(_) => false
    case Followed(source) => source.isSame(open)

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
      text = document.title,
      origin = TitleOrigin.Served(Routes.pathOf(pagePath.getOrElse(Routes.RootPath)))
    )
