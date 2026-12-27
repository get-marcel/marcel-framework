package marcel.shell

import cats.effect.IO
import tyrian.*
import tyrian.Html.*

import scala.scalajs.js.annotation.{JSExport, JSExportTopLevel}

/** A page whose first view the driver shows as the server would send it. */
@JSExportTopLevel("ServerPageFixture")
object ServerPageFixture extends TyrianIOApp[ServerPageFixture.Msg, ServerPageFixture.Model]:
  final case class Model(
      name: String = "",
      story: String = "\nOnce <b>",
      isSubscribed: Boolean = false,
      plan: String = "free",
      size: String = "small",
      clicks: Int = 0
  )

  enum Msg:
    case NameTyped(name: String)
    case StoryTyped(story: String)
    case Subscribed
    case PlanChosen(plan: String)
    case SizeChosen(size: String)
    case Clicked
    case None

  def router: Location => Msg = Routing.none(Msg.None)

  def init(flags: Map[String, String]): (Model, Cmd[IO, Msg]) = (Model(), Cmd.None)

  def subscriptions(model: Model): Sub[IO, Msg] = Sub.None

  def update(model: Model): Msg => (Model, Cmd[IO, Msg]) = msg =>
    val next = msg match
      case Msg.NameTyped(name) => model.copy(name = name)
      case Msg.StoryTyped(story) => model.copy(story = story)
      case Msg.Subscribed => model.copy(isSubscribed = !model.isSubscribed)
      case Msg.PlanChosen(plan) => model.copy(plan = plan)
      case Msg.SizeChosen(size) => model.copy(size = size)
      case Msg.Clicked => model.copy(clicks = model.clicks + 1)
      case Msg.None => model
    (next, Cmd.None)

  def view(model: Model): Html[Msg] = page(model)

  private def page(model: Model): Tag[Msg] =
    Tag(
      "div",
      Nil,
      List(
        Empty,
        p(_class := "greeting")(text("Hello, "), text(""), text("<Ana> & co")),
        div(id := "raw")().innerHtml("<em>raw</em>"),
        input(id := "name", value := model.name, onInput(Msg.NameTyped(_))),
        textarea(id := "story", value := model.story, onInput(Msg.StoryTyped(_)))(),
        input(
          id := "subscribed",
          _type := "checkbox",
          checked(model.isSubscribed),
          onChange(_ => Msg.Subscribed)
        ),
        select(id := "plan", onChange(Msg.PlanChosen(_)))(
          option(value := "free", selected(model.plan == "free"))(text("Free")),
          option(value := "paid", selected(model.plan == "paid"))(text("Paid"))
        ),
        sizeRadio("large", model),
        sizeRadio("small", model),
        button(id := "click", onClick(Msg.Clicked))(text("Click")),
        output(id := "model")(
          text(
            List(model.name, model.story, model.isSubscribed, model.plan, model.size, model.clicks)
              .mkString("|")
          )
        )
      )
    )

  private def sizeRadio(size: String, model: Model): Html[Msg] =
    input(
      id := size,
      _type := "radio",
      name := "size",
      checked(model.size == size),
      onChange(_ => Msg.SizeChosen(size))
    )

  @JSExport
  def serverHtml(): String = ServerHtml.page(page(Model()))
