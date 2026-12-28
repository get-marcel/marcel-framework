package marcel.server

import io.circe.Json
import marcel.i18n.Messages
import marcel.policy.SettledRows
import marcel.read.LiveQueryKey

/** The app's views as the server calls them. */
private[marcel] trait PublicPageViews:

  /** The element that takes the place of the index's empty root, or `None` for a page only the
    * browser can draw. `resultOf` answers the live queries the page reads, and has no result for
    * one that refuses an anonymous visitor. Throws when the view does, or when `resultOf` throws
    * for a query that failed.
    */
  def html(
      path: String,
      rows: SettledRows[?],
      resultOf: LiveQueryKey => Option[Json],
      messages: Messages
  ): Option[String]
