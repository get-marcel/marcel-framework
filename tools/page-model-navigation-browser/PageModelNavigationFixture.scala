package browserfixture

import io.circe.{Decoder, Encoder}
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.routes.*
import marcel.rules.*
import marcel.page.*
import marcel.shell.*
import marcel.shell.MarcelTyrianApp.{Model, Msg}
import marcel.effects.Clock
import tyrian.*
import tyrian.Html.*

import scala.scalajs.js.annotation.JSExportTopLevel

@JSExportTopLevel("MarcelApp")
object PageModelNavigationFixture
    extends MarcelTyrianApp[
      PageModelNavigationFixture.Page,
      PageModelNavigationFixture.PageMsg,
      Unit,
      Nothing,
      Any,
      Unit
    ](using new SchemaEntities[Any](Nil), Decoder[Unit], Encoder[Unit]):

  final case class CreateRoomCommand(label: String) derives MarcelCodec
  object CreateRoomCommand extends CommandSpec[Any, Unit, CreateRoomCommand, Unit]:
    def validate(args: CreateRoomCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
      Nil
    def optimisticHint(args: CreateRoomCommand, db: TypedDb[Any]): List[EventDraft] = Nil
    def access: AccessRule[Any, Unit, CreateRoomCommand, Unit] =
      AccessRule.public[Any, CreateRoomCommand]

  final case class HomeModel(
      label: String,
      create: ActionHandle[Any, Unit, CreateRoomCommand] = CreateRoomCommand.action
  )
  final case class RoomModel(label: String)

  enum Page[+M]:
    case Home(model: HomeModel) extends Page[HomeModel], PublicPage
    case Room(roomId: String, playerId: String, model: RoomModel)
        extends Page[RoomModel],
        PublicPage

  enum PageMsg:
    case CreateRoom

  type Out[M] = (M, PageEffect[PageMsg, Any, Unit])

  private var enteredPages: List[String] = Nil

  val initialPage: Page[Any] = Page.Home(HomeModel("home"))
  val initialAppState: Unit = ()
  val readPolicy: ReadPolicy.Aux[Any, Unit] = ReadPolicy.unsafeUnfiltered
  val invariants: InvariantSet = InvariantSet.empty
  val pageTiers: PageTiers[Page[Any]] = PageTiers.unsafe[Page[Any]]()
  val handleLifecycle: HandleScan[Page[Any]] = HandleScan.derived
  final val routes = Routes[Page[Any]](
    Route.static[Page.Home]("/")(Page.Home(HomeModel("home"))),
    Route[Page.Room]("/rooms" / arg[String] / arg[String])((roomId, playerId) =>
      Page.Room(roomId, playerId, RoomModel("restored"))
    )(room => (room.roomId, room.playerId))
  )

  override def initPage(page: Page[Any]): PageEffect[PageMsg, Any, Unit] =
    enteredPages = enteredPages :+ pageName(page)
    PageEffect.None

  override def commandConfirmed[M](
      page: Page[M],
      confirmed: ConfirmedCommand
  ): Option[Out[M]] = page match
    case Page.Home(pageModel) if confirmed.is(CreateRoomCommand) && pageModel.create.confirmed =>
      Some(
        (
          pageModel,
          PageEffect.Navigate(routes.urlFor[Page.Room]("room-created", "player-created"))
        )
      )
    case _ => None

  def viewPublic[M](
      page: Page[M] & PublicPage,
      appState: Unit,
      db: TypedDb[Any],
      viewer: Viewer,
      authContext: Unit
  ): Html[PageMsg] = page match
    case Page.Home(pageModel) =>
      button(id := "create-room", onClick(PageMsg.CreateRoom))(
        text(if pageModel.create.pending then "Creating" else "Create room")
      )
    case Page.Room(roomId, playerId, pageModel) =>
      div(
        id := "room-context",
        attribute("data-room", roomId),
        attribute("data-player", playerId),
        attribute("data-label", pageModel.label)
      )(text(s"$roomId/$playerId"))

  def viewAuthed[M](
      page: Page[M] & AuthedPage,
      appState: Unit,
      db: TypedDb[Any],
      user: User,
      authContext: Unit
  ): Html[PageMsg] = throw MatchError(page)

  def updatePublic[M](
      page: Page[M] & PublicPage,
      appState: Unit,
      db: TypedDb[Any],
      viewer: Viewer,
      authContext: Unit,
      msg: PageMsg
  ): Out[M] = (page, msg) match
    case (Page.Home(pageModel), PageMsg.CreateRoom) =>
      val (create, out) =
        pageModel.create.run(CreateRoomCommand("created"), viewer.actor, db, authContext)
      (pageModel.copy(create = create), out)
    case _ => throw MatchError((page, msg))

  def updateAuthed[M](
      page: Page[M] & AuthedPage,
      appState: Unit,
      db: TypedDb[Any],
      user: User,
      authContext: Unit,
      msg: PageMsg
  ): Out[M] = throw MatchError((page, msg))

  override def view(
      model: Model[Page[Any], Unit, Unit]
  ): Html[Msg[PageMsg, Nothing, Unit, Page[Any]]] =
    div(
      id := "shell-state",
      attribute("data-page", pageName(model.page)),
      attribute("data-page-epoch", model.pageEpoch.toString),
      attribute("data-snapshot-arrived", model.hasConfirmedView.toString),
      attribute("data-auth", authName(model)),
      attribute("data-pending-route", model.pendingRoute.getOrElse("")),
      attribute("data-entered-pages", enteredPages.mkString(","))
    )(super.view(model))

  private def pageName(page: Page[Any]): String = page match
    case Page.Home(_) => "Home"
    case Page.Room(_, _, _) => "Room"

  private def authName(model: Model[Page[Any], Unit, Unit]): String =
    if !model.hasConfirmedView then "Validating"
    else if model.actor.isDefined then "Authenticated"
    else "Anonymous"
