package marcel.test

import marcel.core.RawDb
import marcel.i18n.Messages
import marcel.routes.*
import marcel.shell.{TabTitle, TitleOrigin, TitleSource}
import munit.FunSuite

class TabTitleSpec extends FunSuite:
  import PublicPagesFixture.*

  private val served = TabTitle("Cookbook", text = "Bread", TitleOrigin.Served("/recipes/r1"))
  private val rows = rowsOf(recipe("r1", "Sourdough"), recipe("r2", "Soup"))
  private val empty: RawDb = Map.empty

  private def textOn(path: String, rows: RawDb, from: TabTitle = served): String =
    from.follow(TitleSource(path, pages, rows, Messages.source)).text

  test("a public page shows its own title"):
    assertEquals(textOn("/recipes/r2", rows), "Soup")

  test("a page outside the declaration shows the app's title"):
    assertEquals(textOn("/orders", rows), "Cookbook")

  test("the served title stays until the row arrives, then follows the row"):
    val waiting = served.follow(TitleSource("/recipes/r1", pages, empty, Messages.source))
    assertEquals(waiting.text, "Bread")
    assertEquals(textOn("/recipes/r1", rows, from = waiting), "Sourdough")

  test("another page's title never stands in for a row that has not arrived"):
    assertEquals(textOn("/recipes/r2", empty), "Cookbook")

  test("the title is chosen again only when the page, its rows or the messages change"):
    var titles = 0
    val counted = PublicPages(DescribedPage(Paths.recipe) { recipe =>
      titles += 1
      PageInfo(recipe.name, recipe.summary)
    })
    def follow(title: TabTitle, path: String, rows: RawDb): TabTitle =
      title.follow(TitleSource(path, counted, rows, Messages.source))
    val first = follow(served, "/recipes/r1", rows)
    assertEquals(follow(first, "/recipes/r1", rows).text, "Sourdough")
    assertEquals(titles, 1)
    assertEquals(follow(first, "/recipes/r2", rows).text, "Soup")
    assertEquals(follow(first, "/recipes/r1", rowsOf(recipe("r1", "Rye"))).text, "Rye")
    assertEquals(titles, 3)
