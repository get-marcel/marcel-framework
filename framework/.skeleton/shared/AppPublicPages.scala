package app

import marcel.routes.*

/** The pages search engines and link previews may show, with each page's title, description and
  * image. List only pages meant for people outside the app: a listed page also enters
  * `sitemap.xml`. The server reads their rows as an anonymous visitor.
  */
object AppPublicPages:
  val all: PublicPages = PublicPages(
    // TODO: when the app has public pages, e.g.:
    // DescribedPage(AppPaths.home)(
    //   PageInfo(title = Message(Copy.welcome), description = Message(Copy.homeSummary))
    // ),
    // DescribedPage(AppPaths.itemDetail)(item =>
    //   PageInfo(title = item.name, description = item.summary)
    // )
  )
