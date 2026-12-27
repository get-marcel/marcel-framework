package marcel.server

import marcel.core.RawDb
import marcel.i18n.Messages
import marcel.sync.AuthorizedViewer

/** The app's views as the server calls them. `ViewsLoader` loads the implementation. */
private[marcel] trait PublicPageViews:

  /** The element that takes the place of the index's empty root, or `None` for a page only the
    * browser can draw. `rows` must hold only what `visitor` may read.
    */
  def html(
      path: String,
      rows: RawDb,
      visitor: AuthorizedViewer[?],
      messages: Messages
  ): Option[String]
