package marcel.shell

import marcel.core.RawDb
import marcel.i18n.Messages
import marcel.routes.{AppTitle, PublicPages, Routes}
import marcel.runtime.AppBasePath

import org.scalajs.dom.window

import scala.util.control.NonFatal

/** The browser tab's title `text`, last chosen for the page at `path`. `appTitle` is the one
  * `web/index.html` declares.
  */
private[marcel] final case class TabTitle(appTitle: String, path: String, text: String):

  /** The title once the page at `path` is open. A public page whose row has not arrived keeps the
    * title already shown for it, which on arrival is the server's.
    */
  def on(path: String, pages: PublicPages, rows: RawDb, messages: Messages): TabTitle =
    val text = pages.visit(path) match
      case None => appTitle
      case Some(visit) =>
        val title =
          try visit.infoFrom(rows).map(_.titleIn(messages).getOrElse(appTitle))
          catch
            case NonFatal(error) =>
              window.console.error(
                s"[marcel] DescribedPage $path failed to describe itself: $error"
              )
              Some(appTitle)
        title.getOrElse(if path == this.path then this.text else appTitle)
    copy(path = path, text = text)

private[marcel] object TabTitle:

  /** What the document the server sent shows. */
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
