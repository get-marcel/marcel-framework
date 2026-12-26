package marcel.cli.dev

import munit.FunSuite

class ReloadScriptSpec extends FunSuite:

  test("the page's code keeps its line numbers") {
    val page = "first();\nsecond();\n"
    val served = ReloadScript.prependedTo(page)
    assert(served.endsWith(page))
    assertEquals(served.linesIterator.size, page.linesIterator.size)
  }

  test("the script reads the state from where the app serves it") {
    assert(ReloadScript.line.contains(s"\"/${ReloadScript.StatePath}\""))
  }
