//> using target.platform scala-js

package app

import cats.effect.IO
import marcel.policy.*
import marcel.page.*
import marcel.i18n.t
import marcel.routes.NativePage
import marcel.ui.*
import tyrian.*
import tyrian.Html.*

// marcel-contract:start HomePage
// Generated from .studio/app-contract.json; local edits will be replaced.
// Use case: See the home page
// Intent: Says what the app does and links to the list or the sign-in page.
// marcel-contract:end
object HomePage:

  // Command handles own submission locks, confirmation, and errors. Derive success from their
  // confirmed state; a parallel flag set at dispatch can report success for a server rejection.
  case class Model( /* TODO: add handles, e.g.:
      newItem: CommandFormHandle[Schema, AuthContext, CreateItemCommand] =
        CreateItemCommand.form.clearOnConfirm,
      remove: ActionHandle[Schema, AuthContext, DeleteItemCommand] = DeleteItemCommand.action
   */ )
  val init: Model = Model()

  enum Msg:
    case NoOp // placeholder — replace with real messages

  // Return recurring timers, browser events, and other resources owned by this page. The shell
  // starts this subscription while Home is visible and cancels it on navigation.
  def subscriptions(@scala.annotation.unused m: Model): Sub[IO, Msg] = Sub.None

  // Public pages receive `Viewer`; authed pages receive `User`. The db is loaded before update,
  // except that `@unbounded` reads may return `Slice.Pending` while their slice hydrates.
  def update(
      m: Model,
      @scala.annotation.unused db: Db,
      @scala.annotation.unused viewer: Viewer,
      @scala.annotation.unused authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.NoOp => (m, PageEffect.None)

  def view(
      @scala.annotation.unused m: Model,
      @scala.annotation.unused db: Db,
      viewer: Viewer,
      @scala.annotation.unused authContext: AuthContext
  ): Html[Msg] =
    div(_class := "max-w-xl mx-auto px-6 py-16 space-y-6")(
      h1(_class := "text-display")(text(t(Copy.shoppingListTagline))),
      viewer match
        case Viewer.LoggedIn(_) =>
          ButtonLink(AppRoutes.table.urlFor[App.Page.ShoppingList])(text(t(Copy.openMyList)))
        case Viewer.Anonymous =>
          div(_class := "flex gap-2")(
            ButtonLink(NativePage.Register)(text(t(Copy.createMyAccount))),
            ButtonLink(NativePage.Login, ButtonVariant.Outline)(text(t(Copy.signIn)))
          )
    )
