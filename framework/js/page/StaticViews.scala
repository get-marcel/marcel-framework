package marcel.page

import marcel.routes.StaticPage
import tyrian.Html

/** The content of the `StaticPage` at `path`. It is the whole page: the app's own frame, data,
  * viewer and messages do not exist there, so the view handles no events.
  *
  * {{{
  * StaticView(AppPaths.landing, scripts = List("landing.js"))(LandingPage.view)
  * }}}
  *
  * `scripts` and `styles` are files under `web/assets/`, by their path there. Each script loads as
  * a JavaScript module, and the page also gets the app's own stylesheets.
  */
final class StaticView private (
    private[marcel] val path: String,
    private[marcel] val scripts: List[String],
    private[marcel] val styles: List[String],
    private[marcel] val view: () => Html[Nothing]
)

object StaticView:
  def apply(path: String, scripts: List[String] = Nil, styles: List[String] = Nil)(
      view: => Html[Nothing]
  ): StaticView =
    new StaticView(StaticPage.addressOf(path), scripts, styles, () => view)

/** The views of the app's static pages. The build reads them from `object AppStaticViews`, in
  * `js/AppStaticViews.scala`. Do not name that object in the app, or its script carries the pages.
  */
trait StaticViews:
  def all: List[StaticView]
