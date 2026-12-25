//> using target.platform scala-js

package app

import cats.effect.IO
import marcel.policy.*
import marcel.page.*
import marcel.i18n.t
import marcel.ui.*
import tyrian.*
import tyrian.Html.*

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
      @scala.annotation.unused viewer: Viewer,
      @scala.annotation.unused authContext: AuthContext
  ): Html[Msg] =
    div(_class := "max-w-2xl mx-auto px-6 py-16")(
      Card()(
        CardHeader()(
          h1(_class := "text-display")(text(t(Copy.welcome))),
          CardDescription()(
            text(t(Copy.blankApp))
          )
        ),
        CardContent()(
          p(_class := "text-body text-muted-foreground")(
            text(t(Copy.howToStart))
          ),
          Separator(cls = "my-6"),
          div(_class := "mb-3 text-label text-muted-foreground")(
            text(t(Copy.examplesTitle))
          ),
          ul(_class := "space-y-2")(
            li(_class := "px-4 py-3 rounded-md bg-muted text-body text-foreground")(
              text(t(Copy.exampleBar))
            ),
            li(_class := "px-4 py-3 rounded-md bg-muted text-body text-foreground")(
              text(t(Copy.exampleCleaning))
            ),
            li(_class := "px-4 py-3 rounded-md bg-muted text-body text-foreground")(
              text(t(Copy.exampleSignups))
            )
          )
        )
      )
    )
