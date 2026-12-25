package generatedapp

import munit.FunSuite

class LinkVisibilitySpec extends FunSuite:

  test("app code cannot read a typed link back as a string"):
    val errors = compileErrors("""
      enum Page:
        case Home
      val table = marcel.routes.Routes[Page](marcel.routes.Route.static[Page.Home.type]("/")(Page.Home))
      val address: String = table.urlFor[Page.Home.type].href
      """)
    assert(errors.contains("private[marcel] method href can only be accessed"), errors)
