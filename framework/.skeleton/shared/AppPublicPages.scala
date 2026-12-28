package app

import marcel.routes.*

/** The pages search engines and link previews may show, with each page's title, description and
  * image. List only pages meant for people outside the app: a listed page also enters
  * `sitemap.xml`. The server reads their rows as an anonymous visitor.
  */
object AppPublicPages:
  val all: PublicPages = PublicPages(
    // TODO: import marcel.i18n.* and add the app's public pages, e.g.:
    // DescribedPage(AppPaths.home)(
    //   PageInfo(title = Message(Copy.welcome), description = Message(Copy.howToStart))
    // ),
    // DescribedPage(AppPaths.itemDetail)(item =>
    //   PageInfo(title = item.name, description = item.summary)
    // )
    // A page that is the same for everyone, with a view in js/AppStaticViews.scala and no route:
    // StaticPage(AppPaths.landing)(PageInfo("Title", "Description"))
  )
