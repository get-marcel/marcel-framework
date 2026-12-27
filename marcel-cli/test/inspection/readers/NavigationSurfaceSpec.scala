package marcel.cli.inspection.readers

import marcel.cli.compile.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import munit.FunSuite

class NavigationSurfaceSpec extends FunSuite:

  private val appSource =
    """package app

import marcel.core.*
import marcel.routes.*

case class Game(id: String)

given gameDef: EntityDef[Game] = EntityDef("game")

case class OrdersModel(count: Int)
object OrdersPage:
  val init: OrdersModel = OrdersModel(0)

case class OrderDetailModel(orderId: String)
object OrderDetailPage:
  def init(orderId: String): OrderDetailModel = OrderDetailModel(orderId)

case class RowModel(game: Game, n: Int)
object RowPage:
  def init(game: Game, n: Int): RowModel = RowModel(game, n)

case class AnonModel()
object AnonPage:
  val init: AnonModel = AnonModel()

case class PairModel(second: String)
object PairPage:
  def init(second: String): PairModel = PairModel(second)

case class MissingModel()
object MissingPage:
  val init: MissingModel = MissingModel()

case class ItemModel(id: String)
object ItemPage:
  def init(id: String): ItemModel = ItemModel(id)

case class HomeModel()
object HomePage:
  val init: HomeModel = HomeModel()

case class PreviewModel()
object PreviewPage:
  val init: PreviewModel = PreviewModel()

enum Page:
  case Orders(model: OrdersModel)
  case OrderDetail(orderId: String, model: OrderDetailModel)
  case Row(game: RefTo[Game], n: Int, model: RowModel)
  case Anon(model: AnonModel)
  case Pair(first: String, second: String, model: PairModel)
  case Missing(model: MissingModel)
  case Home(model: HomeModel)
  case Preview(model: PreviewModel)
  case Draft(id: String, model: DraftModel)
  case Item(id: String, model: ItemModel)

object AppShell:
  // A complete RouteEntry the table never lists: the shell can never route to it, so it is not a
  // navigation. Sitting in the same file as the table is the case the old text pass got wrong.
  val preview: RouteEntry[Page] = Route.static[Page.Preview]("/preview")(Page.Preview(PreviewPage.init))

  val routes = Routes[Page](
    Route.static[Page.Orders](
      "/orders"
    )(
      Page.Orders(
        OrdersPage.init
      )
    ),
    Route[Page.OrderDetail]("/orders" / arg[String])(orderId =>
      Page.OrderDetail(orderId, OrderDetailPage.init(orderId))
    ) { case Page.OrderDetail(orderId, _) => orderId },
    // Route.static("/comentada")(Page.Home(HomePage.init))
    Route[Page.Row](AppPaths.row)((game, n) =>
      Page.Row(RefTo(game.id), n, RowPage.init(game, n))
    ) { case Page.Row(game, n, _) => (game, n) }
      .onMissing((game, n) => Page.Missing(MissingPage.init)),
    Route[Page.Anon]("/anon" / arg[Int])(_ => Page.Anon(AnonPage.init)) { case Page.Anon(_) => 0 },
    Route[Page.Pair]("/par" / arg[String] / arg[String])((_, second) =>
      Page.Pair("", second, PairPage.init(second))
    ) { case Page.Pair(first, second, _) => (first, second) },
    Route[Page.Item]("/itens" / arg[String]) { val suffix = ""; id => Page.Item(id + suffix, ItemPage.init(id)) } {
      case Page.Item(id, _) => id
    },
    Route.static[Page.Home](AppPaths.home)(Page.Home(HomePage.init))
  )
"""

  private val pathsSource =
    """package app

import marcel.routes.*

object AppPaths:
  transparent inline def home = "/"
  transparent inline def row = "/linha" / entity[Game] / "n" / arg[Int]
"""

  private val helperSource =
    """package app

import marcel.routes.*

case class DraftModel(id: String)
object DraftPage:
  def init(id: String): DraftModel = DraftModel(id)

object RouteHelpers:
  val draft: RouteEntry[Page] =
    Route[Page.Draft]("/draft" / arg[String])(id => Page.Draft(id, DraftPage.init(id))) {
      case Page.Draft(id, _) => id
    }
"""

  private lazy val actual: AppContractSnapshot =
    AppWorkspace.inspect("marcel-navigation-surface", Platform.ScalaJs)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/routes.scala" -> AppWorkspace.routesStub,
      "shared/AppPaths.scala" -> pathsSource,
      "js/Helpers.scala" -> helperSource,
      "js/App.scala" -> appSource
    )

  test("routes keep declaration order, with literal paths and rebuilt hole segments") {
    assertEquals(
      actual.navigations.map(value => value.ref -> value.route),
      List(
        "OrdersPage" -> "/orders",
        "OrderDetailPage" -> "/orders/:orderId",
        "RowPage" -> "/linha/:game/n/:n",
        "AnonPage" -> "/anon/:arg1",
        "PairPage" -> "/par/:arg1/:second",
        "ItemPage" -> "/itens/:id",
        "HomePage" -> "/"
      )
    )
  }

  test("an unusable builder parameter blanks its own hole and shifts no other") {
    val pair = actual.navigations.find(_.ref == "PairPage").getOrElse(fail("PairPage missing"))
    assertEquals(pair.route, "/par/:arg1/:second")
  }

  test("only entries of the Routes table are navigations") {
    assert(!actual.navigations.exists(_.ref == "PreviewPage"), "preview route in the same file")
    assert(!actual.navigations.exists(_.ref == "DraftPage"), "helper route in another js file")
    assert(!actual.navigations.exists(_.route == "/preview"))
    assert(!actual.navigations.exists(_.route == "/draft/:id"))
    assertEquals(
      actual.navigations.map(_.ref),
      List(
        "OrdersPage",
        "OrderDetailPage",
        "RowPage",
        "AnonPage",
        "PairPage",
        "ItemPage",
        "HomePage"
      )
    )
  }

  test("a commented-out route and a .onMissing fallback are not navigations") {
    assert(!actual.navigations.exists(_.route == "/comentada"))
    assert(!actual.navigations.exists(_.ref == "MissingPage"))
    assertEquals(actual.navigations.size, 7)
  }

  test("navigations point at the declaration in the file that holds it") {
    val orders = actual.navigations.head
    assertEquals(orders.source.file, "js/App.scala")
    val expected = appSource.linesIterator.indexWhere(_.trim == "Route.static[Page.Orders](") + 1
    assertEquals(orders.source.line, expected)
  }
