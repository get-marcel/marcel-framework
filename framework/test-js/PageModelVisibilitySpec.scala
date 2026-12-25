package generatedapp

import munit.FunSuite

class PageModelVisibilitySpec extends FunSuite:

  test("generated app code cannot invoke framework model replacement with a widened page"):
    val errors = compileErrors("""
      case class HomeModel(value: String)
      case class RoomModel(value: String)
      enum Page[+M]:
        case Home(model: HomeModel) extends Page[HomeModel]
        case Room(model: RoomModel) extends Page[RoomModel]
      def replaceWithWrongModel(pageModel: marcel.page.PageModel[Page]): Page[Any] =
        val widened: Page[Any] = Page.Home(HomeModel("home"))
        pageModel.replace(widened, RoomModel("room"))
      """)
    assert(errors.contains("cannot be accessed"), errors)
