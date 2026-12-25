package marcel.ui

import marcel.routes.InternalUrl
import marcel.page.Link
import marcel.i18n.{t, FrameworkCopy}
import tyrian.*
import tyrian.Html.*

/** Framework-owned 404. Shown by the Tyrian shell when a URL matches no route (or an entity behind
  * a route is gone) and the app declared no `.onUnmatched` / `.onMissing` fallback. Apps that want
  * a branded page declare `.onUnmatched(path => Page.NotFound(path))` and design that page like any
  * other. `home`, the link of the app's `initialPage`, backs the "Back to home" button.
  */
object NotFoundView:
  def default(path: String, home: InternalUrl): Html[Nothing] =
    div(_class := "min-h-screen flex items-center justify-center px-6")(
      div(_class := "text-center space-y-4")(
        div(_class := "text-display text-muted-foreground")(text("404")),
        p(_class := "text-body text-muted-foreground")(
          text(t(FrameworkCopy.nothingLivesAt, "path" -> path))
        ),
        Link(
          home,
          "inline-block mt-2 px-4 py-2 rounded-md bg-primary text-primary-foreground " +
            "text-label hover:bg-primary/90 transition"
        )(text(t(FrameworkCopy.backToHome)))
      )
    )
