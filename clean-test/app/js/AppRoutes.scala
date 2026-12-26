//> using target.platform scala-js

package app

import marcel.routes.*

object AppRoutes:
  import App.Page

  // No type annotation: `urlFor` checks links against the inferred type.
  val table = Routes[Page[Any]](
    Route.static[Page.Home]("/")(Page.Home(HomePage.init)),
    Route.static[Page.ShoppingList]("/list")(Page.ShoppingList(ShoppingListPage.init))
    // TODO: add routes, e.g.:
    // Route[Page.ItemDetail]("/items" / arg[RefTo[Item]])(
    //   ref => Page.ItemDetail(ref, ItemDetailPage.init(ref))
    // )(_.ref),
    // Route[Page.OrderDetail]("/orders" / entity[Order])(
    //   order => Page.OrderDetail(order.id, OrderDetailPage.init(order))
    // )(_.ref)
    //   .onMissing(ref => Page.Home(HomePage.init))
  )
  // .onUnmatched(path => Page.NotFound(path))
