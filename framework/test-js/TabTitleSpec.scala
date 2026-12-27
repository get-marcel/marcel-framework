package marcel.test

import marcel.core.RawDb
import marcel.i18n.Messages
import marcel.shell.TabTitle
import munit.FunSuite

class TabTitleSpec extends FunSuite:
  import PublicPagesFixture.*

  private val served = TabTitle(appTitle = "Cookbook", path = "/recipes/r1", text = "Bread")
  private val rows = rowsOf(recipe("r1", "Sourdough"), recipe("r2", "Soup"))
  private val empty: RawDb = Map.empty

  private def textOn(path: String, rows: RawDb, from: TabTitle = served): String =
    from.on(path, pages, rows, Messages.source).text

  test("a public page shows its own title"):
    assertEquals(textOn("/recipes/r2", rows), "Soup")

  test("a page outside the declaration shows the app's title"):
    assertEquals(textOn("/orders", rows), "Cookbook")

  test("the served title stays until the row arrives, then follows the row"):
    val waiting = served.on("/recipes/r1", pages, empty, Messages.source)
    assertEquals(waiting.text, "Bread")
    assertEquals(textOn("/recipes/r1", rows, from = waiting), "Sourdough")

  test("another page's title never stands in for a row that has not arrived"):
    assertEquals(textOn("/recipes/r2", empty), "Cookbook")
