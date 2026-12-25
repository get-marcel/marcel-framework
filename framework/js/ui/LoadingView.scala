package marcel.ui

import tyrian.*
import tyrian.Html.*

/** Framework-owned loading screen. The Tyrian shell renders this instead of the app's pages until
  * the first Db snapshot has arrived and auth has resolved — pages never see a not-loaded db, so
  * there is no `isLoading` flag in the page API to misuse.
  *
  * Apps customize the look (not the existence) by overriding `MarcelTyrianApp.loadingView`.
  */
object LoadingView:
  def default: Html[Nothing] =
    div(_class := "min-h-screen flex items-center justify-center")(
      Spinner(size = SpinnerSize.Lg)
    )
