package marcel.routes

import io.circe.Codec

/** The static pages of one app in one language. `signedInPath` is where a person goes after signing
  * in without a page to return to.
  */
private[marcel] final case class StaticSite(signedInPath: String, pages: List[StaticPageContent])
    derives Codec.AsObject

private[marcel] object StaticSite:
  /** The app's object that lists the views. */
  val ViewsObject = "app.AppStaticViews"

/** `scripts` and `styles` are paths under `web/assets/`. */
private[marcel] final case class StaticPageContent(
    path: String,
    html: String,
    scripts: List[String],
    styles: List[String]
) derives Codec.AsObject

/** Why the app's static pages cannot be written. */
private[marcel] enum StaticSiteProblem:
  case WithoutView(path: String)
  case SeveralViews(path: String)
  case ViewNotListed(path: String)
  case ViewsUnreadable
  case ReadsAppData(path: String)
  case InitialPageIsStatic(path: String)

  override def toString: String = this match
    case WithoutView(path) =>
      s"StaticPage($path) has no view. Add StaticView($path)(...) to js/AppStaticViews.scala."
    case SeveralViews(path) =>
      s"the static page $path has more than one StaticView. Keep one."
    case ViewNotListed(path) =>
      s"StaticView($path) has no StaticPage($path) in shared/AppPublicPages.scala."
    case ViewsUnreadable =>
      s"${StaticSite.ViewsObject} does not extend marcel.page.StaticViews."
    case ReadsAppData(path) =>
      s"the static page $path reads a live query. A page with app data needs a route."
    case InitialPageIsStatic(path) =>
      s"App.initialPage has the address of the static page $path, so people who sign in could " +
        "not reach the app. Give its route another address."
