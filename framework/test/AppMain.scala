package app

import marcel.appaccess.DeclaredAccess
import marcel.i18n.{Locale, Locales}
import marcel.test.DefaultsApp

/** The app whose languages `CopyCatalogPrinter` reads. */
object AppMain extends DefaultsApp(using DeclaredAccess.inviteOnly):
  val LoadingLine = "fixture app is loading"
  println(LoadingLine)

  /** A system property that makes [[locales]] throw. */
  val BrokenLocalesProperty = "marcel.test.broken-locales"

  override def locales: Locales =
    if sys.props.contains(BrokenLocalesProperty) then throw IllegalStateException("no languages")
    else Locales.only(Locale.En).shownIn(Locale.PtBr)
