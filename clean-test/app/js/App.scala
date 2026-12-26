//> using target.platform scala-js

package app

import cats.effect.IO
import marcel.entity.*
import marcel.policy.*
import marcel.rules.*
import marcel.page.*
import marcel.shell.*
import tyrian.*

import scala.scalajs.js.annotation.*

/** Public pages may paint anonymous cached history while the server validates the current view.
  * Protected pages require current admission; updates wait for network validation.
  */
@JSExportTopLevel("MarcelApp")
object App extends MarcelTyrianApp[App.Page, App.PageMsg, Unit, Nothing, Schema, AuthContext]:

  // App-global state survives page navigation. Use `Unit` when the app has none.
  val initialAppState: Unit = ()

  val readPolicy: ReadPolicy.Aux[Schema, AuthContext] = AppReadPolicy

  // Install source copy before the first frame so enum fallbacks use declared English.
  override def copy: marcel.i18n.CopyCatalog = Copy.definitions

  // Optimistic dispatch evaluates the same invariants as the writer.
  val invariants: InvariantSet = AppInvariants

  enum Page[+M]:
    case Home(model: HomePage.Model) extends Page[HomePage.Model], PublicPage
    case ShoppingList(model: ShoppingListPage.Model)
        extends Page[ShoppingListPage.Model],
        AuthedPage
    // TODO: add pages, e.g.:
    // case ItemDetail(ref: RefTo[Item], model: ItemDetailPage.Model)
    //   extends Page[ItemDetailPage.Model], AuthedPage

  val pageTiers: PageTiers[Page[Any]] = PageTiers.derived[Page[Any]]

  // Lets the shell route command confirmations/rejections into the CommandFormHandle /
  // ActionHandle values inside page models — forms and buttons unlock themselves; pages wire
  // nothing. (Convention: handles are top-level fields of the page's Model.)
  val handleLifecycle: HandleScan[Page[Any]] = HandleScan.derived

  enum PageMsg:
    case Home(m: HomePage.Msg)
    case ShoppingList(m: ShoppingListPage.Msg)
    // TODO: add per-page wrappers, e.g.:
    // case ItemDetail(ref: RefTo[Item], m: ItemDetailPage.Msg)

  val initialPage: Page[Any] = Page.Home(HomePage.init)

  def routes = AppRoutes.table

  // `viewer` says whether someone is logged in; pass it down so pages can adapt
  // ("Sign in" vs "My account") and use `CommandSpec.canRun(args, viewer.actor, db, authContext)`
  // for button visibility/disabled states.
  def viewPublic[M](
      page: Page[M] & PublicPage,
      appState: Unit,
      db: Db,
      viewer: Viewer,
      authContext: AuthContext
  ): Html[PageMsg] = page match
    case Page.Home(pm) => HomePage.view(pm, db, viewer, authContext).map(PageMsg.Home(_))

  def updatePublic[M](
      page: Page[M] & PublicPage,
      appState: Unit,
      db: Db,
      viewer: Viewer,
      authContext: AuthContext,
      msg: PageMsg
  ): (M, PageEffect[PageMsg, Schema, AuthContext]) = (page, msg) match
    case (Page.Home(pm), PageMsg.Home(m)) =>
      val (newPm, effect) = HomePage.update(pm, db, viewer, authContext, m)
      (newPm, effect.map(PageMsg.Home(_)))
    case _ => throw new MatchError((page, msg))
    // The catch-all only satisfies the compiler's exhaustiveness check on the (page, msg)
    // cross-product — it is UNREACHABLE at runtime: the shell stamps every page message with a
    // page epoch and drops stale ones (a Cmd from page A can never reach page B).

  // Only authed cases need arms here (the match on `Page[M] & AuthedPage` is exhaustive over just
  // them). `user` is the server-verified actor — non-optional by construction, never `actor.get`.
  // There are no authed pages yet, so these bodies are unreachable; when you add the first
  // `extends Page[PageModel], AuthedPage` case, replace the throw with the real match:
  //
  //   page match
  //     case Page.ItemDetail(ref, pm) =>
  //       ItemDetailPage.view(pm, db, user, authContext, ref).map(PageMsg.ItemDetail(ref, _))
  def viewAuthed[M](
      page: Page[M] & AuthedPage,
      appState: Unit,
      db: Db,
      user: User,
      authContext: AuthContext
  ): Html[PageMsg] =
    page match
      case Page.ShoppingList(pm) => ShoppingListPage.view(pm, db).map(PageMsg.ShoppingList(_))

  def updateAuthed[M](
      page: Page[M] & AuthedPage,
      appState: Unit,
      db: Db,
      user: User,
      authContext: AuthContext,
      msg: PageMsg
  ): (M, PageEffect[PageMsg, Schema, AuthContext]) =
    (page, msg) match
      case (Page.ShoppingList(pm), PageMsg.ShoppingList(m)) =>
        val (newPm, effect) = ShoppingListPage.update(pm, db, user, authContext, m)
        (newPm, effect.map(PageMsg.ShoppingList(_)))
      case _ => throw new MatchError((page, msg))

  // Optional: override `initPage` for pages that fetch their own data on entry.
  // It only fires after the loading gate opens (snapshot + auth resolved), so logic that
  // branches on db contents ("no profile row -> navigate to onboarding") is safe here.
  // override def initPage(
  //     page: Page[Any]
  // ): PageEffect[PageMsg, Schema, AuthContext] = page match
  //   case Page.ItemDetail(ref, _) =>
  //     PageEffect.Run(ItemDetailPage.fetchData(ref).map(PageMsg.ItemDetail(ref, _)))
  //   case _ => PageEffect.None

  // Page modules own their subscriptions; App only dispatches and lifts their messages.
  override def pageSubscriptions(page: Page[Any]): Sub[IO, PageMsg] = page match
    case Page.Home(model) => HomePage.subscriptions(model).map(PageMsg.Home(_))
    case Page.ShoppingList(_) => Sub.None

  // For app-wide behavior that survives navigation, replace the Unit/Nothing type arguments with
  // an AppState/AppMsg pair, then override `appSubscriptions`, `updateApp`, and optionally
  // `viewApp` to add global controls around `pageContent` with `AppViewMsg.App(...)` events.
