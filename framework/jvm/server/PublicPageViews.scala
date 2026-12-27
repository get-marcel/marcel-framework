package marcel.server

import marcel.i18n.Messages
import marcel.policy.ViewerRows

/** The app's views as the server calls them. */
private[marcel] trait PublicPageViews:

  /** The element that takes the place of the index's empty root, or `None` for a page only the
    * browser can draw.
    */
  def html(path: String, rows: ViewerRows[?], messages: Messages): Option[String]
