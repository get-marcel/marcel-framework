package app

import marcel.appaccess.DeclaredAccess
import marcel.i18n.{Locale, Locales}
import marcel.test.DefaultsApp

/** Where a generated app puts its `AppMain`; `CopyCatalogPrinter` reads the languages from it. */
object AppMain extends DefaultsApp(using DeclaredAccess.inviteOnly):
  val LoadingLine = "fixture app is loading"
  println(LoadingLine)

  override def locales: Locales = Locales.only(Locale.En).shownIn(Locale.PtBr)
