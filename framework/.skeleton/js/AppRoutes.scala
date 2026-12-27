//> using target.platform scala-js

package app

import marcel.routes.*

object AppRoutes:
  import App.Page

  // Addresses live in shared/AppPaths.scala.
  // No type annotation: `urlFor` checks links against the inferred type.
  val table = Routes[Page[Any]](
    Route.static[Page.Home](AppPaths.home)(Page.Home(HomePage.init))
    // TODO: add routes, e.g.:
    // Route[Page.ItemDetail](AppPaths.itemDetail)(
    //   ref => Page.ItemDetail(ref, ItemDetailPage.init(ref))
    // )(_.ref),
    // Route[Page.OrderDetail](AppPaths.orderDetail)(
    //   order => Page.OrderDetail(order.id, OrderDetailPage.init(order))
    // )(_.ref)
    //   .onMissing(ref => Page.Home(HomePage.init))
  )
  // .onUnmatched(path => Page.NotFound(path))
