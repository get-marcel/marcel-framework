package marcel.test

import java.time.Instant

import cats.data.NonEmptyList
import cats.effect.{Deferred, IO, Ref}
import cats.effect.std.CountDownLatch
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import io.circe.{Decoder as CirceDecoder, Encoder as CirceEncoder, Json}
import io.circe.syntax.*
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.routes.*
import marcel.rules.*
import marcel.schema.*
import marcel.sync.*
import marcel.values.*
import marcel.runtime.db.SyncCacheRepo
import marcel.page.*
import marcel.runtime.*
import marcel.shell.*
import marcel.sync.ClientSync.SocketAttempt
import marcel.http.CommandOutbox
import marcel.core.Ref as EntityRef
import marcel.shell.MarcelTyrianApp.{CommandResult, Model, Msg}
import marcel.sync.ServerLink.{Attempt, BackoffReason, Heartbeat, Reachability, Socket}
import marcel.transport.{OperationRejectedResponse, QueryResponse, SeenArgument, SeenForm}
import marcel.i18n.{
  Catalog,
  CatalogEntry,
  FrameworkCopy,
  I18n,
  I18nBootstrap,
  I18nPayload,
  Locale,
  Message,
  Messages,
  StoredI18nPayload,
  TestMessages,
  t
}
import marcel.ui.{FormUi, ToastIntent, ToasterSide, empty}
import marcel.effects.Clock
import munit.FunSuite
import snabbdom.VNode
import tyrian.*
import tyrian.Html.*
import tyrian.runtime.{CmdHelper, Rendering, SubHelper}
import tyrian.websocket.{WebSocket, WebSocketConnect}

import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}
import scala.concurrent.Future
import scala.concurrent.duration.DurationInt
import scala.scalajs.js

private final class InertWebSocket(url: String) extends js.Object:
  private val observeUrl = js.Dynamic.global.window.selectDynamic("observeSocketUrl")
  if !js.isUndefined(observeUrl) then observeUrl.asInstanceOf[js.Function1[String, Unit]](url)
  val readyState: Int = 0
  private val observeSend = js.Dynamic.global.window.selectDynamic("observeSocketSend")
  val send: js.Function1[String, Unit] = frame =>
    if !js.isUndefined(observeSend) then observeSend.asInstanceOf[js.Function1[String, Unit]](frame)
  private val observeClose = js.Dynamic.global.window.selectDynamic("observeSocketClose")
  val close: js.Function0[Unit] = () =>
    if !js.isUndefined(observeClose) then observeClose.asInstanceOf[js.Function0[Unit]]()
  val addEventListener: js.Function2[String, js.Any, Unit] = (_, _) => ()
  val removeEventListener: js.Function2[String, js.Any, Unit] = (_, _) => ()

class MarcelTyrianAppSpec extends FunSuite:
  private val ReloadingBody = """{"error":"RELOADING","message":"retry shortly"}"""

  override def afterEach(context: AfterEach): Unit =
    LiveQueryRuntime.reset(ClientSync.SessionGeneration(0))

  private def withoutLiveResults[A](held: HeldSnapshot[A]): AuthorizedSnapshot[A] =
    AuthorizedSnapshot(
      held.position,
      held.cursor,
      held.rows,
      held.viewer,
      held.covers,
      LiveQueryResults.empty,
      Nil
    )

  @unbounded
  final case class DemandNote(
      id: RefTo[DemandNote],
      createdAt: Instant,
      updatedAt: Instant,
      body: String,
      ownerId: RefTo[NavigationSubject]
  ) extends Entity[DemandNote] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[NavigationSubject] = ownerId.resolve

  final case class AddNote(body: String) derives MarcelCodec

  final case class NavigationSubject(
      id: RefTo[NavigationSubject],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[NavigationSubject] derives MarcelCodec, MarcelEntity

  object AddNoteCommand extends CommandSpec[Any, Unit, AddNote, Unit]:
    def access: AccessRule[Any, Unit, AddNote, Unit] = AccessRule.public[Any, AddNote]
    def validate(args: AddNote, db: TypedDb[Any], clock: Clock): List[OperationError] =
      if args.body == "taken" then
        List(OperationError.Form("TAKEN", TestMessages.text("Already taken.")))
      else Nil
    def optimisticHint(args: AddNote, db: TypedDb[Any]): List[EventDraft] = Nil
    override def whenRejectedShows(args: AddNote, rejection: Rejection[AddNote]) =
      if rejection.code == "NOTE_BLOCKED" then rejection.at(_.body) else rejection

  final case class SubjectName(name: String) extends PatchShape[NavigationSubject]
      derives PatchSchema

  final case class RenameSubject(subject: Patch[SubjectName]) derives MarcelCodec

  object RenameSubjectCommand extends CommandSpec[Any, Unit, RenameSubject, Unit]:
    def access: AccessRule[Any, Unit, RenameSubject, Unit] = AccessRule.public[Any, RenameSubject]
    override def whenDataChangedSinceSeen(conflict: Conflict[RenameSubject]) =
      Reject(TestMessages.text("Someone else renamed it."))
    def validate(args: RenameSubject, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: RenameSubject, db: TypedDb[Any]): List[EventDraft] =
      List(EventDraft.updateEntity(args.subject))

  final case class FindNotes(term: String) derives MarcelCodec
  final case class FoundNotes(count: Int) derives MarcelCodec

  object FindNotesQuery extends QuerySpec[Any, Unit, FindNotes, Unit, FoundNotes]:
    def access: AccessRule[Any, Unit, FindNotes, Unit] = AccessRule.public[Any, FindNotes]

  private val unrunNotesQuery: QueryHandle[Any, Unit, FindNotes, FoundNotes] =
    FindNotesQuery.query

  case class HomeModel(
      greeting: String,
      add: CommandFormHandle[Any, Unit, AddNote],
      find: QueryHandle[Any, Unit, FindNotes, FoundNotes] = unrunNotesQuery,
      rowAction: ActionHandle[Any, Unit, AddNote] = AddNoteCommand.action
  )
  object HomeModel:
    def init: HomeModel = HomeModel("hello", AddNoteCommand.form)

  case class ProfileModel(tab: String)
  case class RoomModel(label: String)
  case class RenameModel(rename: CommandFormHandle[Any, Unit, RenameSubject])
  object RenameModel:
    val subjectId: RefTo[NavigationSubject] = RefTo("subject-1")
    def init: RenameModel =
      RenameModel(RenameSubjectCommand.form.editing(_.subject, subjectId))

  enum Page[+M]:
    case Home(model: HomeModel) extends Page[HomeModel], PublicPage
    case Profile(model: ProfileModel) extends Page[ProfileModel], AuthedPage
    case Settings extends Page[Nothing], AuthedPage
    case Room(roomId: String, playerId: String, model: RoomModel)
        extends Page[RoomModel],
        PublicPage
    case RoomPreview(roomId: String, model: RoomModel) extends Page[RoomModel], PublicPage
    case Subject(ref: RefTo[NavigationSubject], model: RoomModel)
        extends Page[RoomModel],
        PublicPage
    case Renaming(model: RenameModel) extends Page[RenameModel], PublicPage
    case About extends Page[Nothing], PublicPage
    case Board(ref: RefTo[NavigationSubject], model: RoomModel) extends Page[RoomModel], AuthedPage
    case BoardWithFallback(ref: RefTo[NavigationSubject], model: RoomModel)
        extends Page[RoomModel],
        AuthedPage

  enum PageMsg:
    case SetGreeting(greeting: String)
    case SubmitNote(body: String)
    case SubmitDraft
    case Rename(name: String)
    case EditNoteDraft(body: String)
    case RunRowAction(row: String)
    case ReplaceNoteDraft(body: String)
    case FindNotes
    case GoToProfile
    case GoToBoard(hasFallback: Boolean)
    case GoToRoom
    case RaiseError(reason: String)
    case Celebrate
    case BindPresence(secret: String)
    case SetRoomLabel(label: String)
    case LoadGreeting(greeting: String)
    case GoToPeople
    case GoToCheckout
    case OpenReport
    case BatchErrorThenNavigate
    case BatchNavigateThenError
    case BatchNavigateThenPeople
    case BatchRepeatedNavigation
    case NestedBatchRepeatedNavigation
    case SignOut

  enum AppMsg:
    case Increment

  /** Records which view/update entry point the shell reached, so a test asserts on a value rather
    * than on rendered noise.
    */
  enum Reached:
    case ViewPublic(page: Page[Any], viewer: Viewer)
    case ViewAuthed(page: Page[Any], user: User)
    case UpdatePublic(page: Page[Any], viewer: Viewer, msg: PageMsg)
    case UpdateAuthed(page: Page[Any], user: User, msg: PageMsg)
    case InitPage(page: Page[Any])

  type Out[M] = (M, PageEffect[PageMsg, Any, Unit])

  class TestApp(
      val initialPage: Page[Any] = Page.Home(HomeModel.init),
      entities: List[EntityDef[?]] = Nil,
      override val toasterSide: ToasterSide = ToasterSide.BottomRight,
      missingSubjectFallback: RefTo[NavigationSubject] => Page[Any] = _ =>
        Page.Room("fallback", "system", RoomModel("fallback")),
      missingBoardFallback: RefTo[NavigationSubject] => Page[Any] = _ => Page.About,
      historyOf: List[RefTo[NavigationSubject]] = Nil
  ) extends MarcelTyrianApp[Page, PageMsg, Int, AppMsg, Any, Unit](using
        new SchemaEntities[Any](entities),
        CirceDecoder[Unit],
        CirceEncoder[Unit]
      ):
    var reached: List[Reached] = Nil

    val initialAppState: Int = 0

    override def updateApp(appState: Int, msg: AppMsg): (Int, Cmd[IO, AppMsg]) = msg match
      case AppMsg.Increment => (appState + 1, Cmd.None)

    private def inertSubscription[A](id: String, msg: A): Sub[IO, A] =
      val observable: IO[(Either[Throwable, Unit] => Unit) => IO[Option[IO[Unit]]]] =
        IO.pure(_ => IO.pure(None))
      Sub.Observe(id, observable, (_: Unit) => Some(msg))

    override def appSubscriptions(appState: Int): Sub[IO, AppMsg] =
      inertSubscription("global-clock", AppMsg.Increment)

    override def pageSubscriptions(page: Page[Any]): Sub[IO, PageMsg] =
      inertSubscription("page-clock", PageMsg.SetGreeting("tick"))

    override def viewApp(
        appState: Int,
        db: TypedDb[Any],
        viewer: Viewer,
        authContext: Unit,
        currentUrl: Option[InternalUrl],
        pageContent: Html[AppViewMsg[PageMsg, AppMsg]]
    ): Html[AppViewMsg[PageMsg, AppMsg]] =
      div(
        span(_class := "global-count")(text(appState.toString)),
        button(onClick(AppViewMsg.App(AppMsg.Increment)))(text("increment")),
        pageContent
      )

    private def record(entry: Reached): Unit = reached = reached :+ entry

    val readPolicy: ReadPolicy.Aux[Any, Unit] = ReadPolicy.unsafeUnfiltered
    val invariants: InvariantSet = InvariantSet.empty
    // `PageTiers.derived` would suspend this unit on the Page enum it declares.
    val pageTiers: PageTiers[Page[Any]] = PageTiers.unsafe[Page[Any]]()
    val handleLifecycle: HandleScan[Page[Any]] = HandleScan.derived

    final val routes = Routes[Page[Any]](
      Route.static[Page.Home]("/")(Page.Home(HomeModel.init)),
      Route.static[Page.Profile]("/profile")(Page.Profile(ProfileModel("overview"))),
      Route[Page.Room]("/rooms" / arg[String] / arg[String])((roomId, playerId) =>
        Page.Room(roomId, playerId, RoomModel("room"))
      )(room => (room.roomId, room.playerId)),
      Route[Page.RoomPreview]("/room-previews" / arg[String])(roomId =>
        Page.RoomPreview(roomId, RoomModel("preview"))
      )(_.roomId),
      Route[Page.Subject]("/subjects" / entity[NavigationSubject])(subject =>
        Page.Subject(subject.id, RoomModel(subject.name))
      )(_.ref)
        .onMissing(missingSubjectFallback),
      Route.static[Page.Renaming]("/renaming")(Page.Renaming(RenameModel.init)),
      Route.static[Page.About.type]("/about")(Page.About),
      Route.static[Page.Settings.type]("/settings")(Page.Settings),
      Route[Page.Board]("/boards" / entity[NavigationSubject])(board =>
        Page.Board(board.id, RoomModel(board.name))
      )(_.ref),
      Route[Page.BoardWithFallback]("/boards-with-fallback" / entity[NavigationSubject])(board =>
        Page.BoardWithFallback(board.id, RoomModel(board.name))
      )(_.ref).onMissing(missingBoardFallback)
    )

    override def initPage(
        page: Page[Any]
    ): PageEffect[PageMsg, Any, Unit] =
      record(Reached.InitPage(page))
      PageEffect.None

    def viewPublic[M](
        page: Page[M] & PublicPage,
        appState: Int,
        db: TypedDb[Any],
        viewer: Viewer,
        authContext: Unit
    ): Html[PageMsg] =
      record(Reached.ViewPublic(page, viewer))
      page match
        case Page.Home(pageModel) =>
          val history = historyOf.map(ref => db.view[NavigationSubject].history(ref).toString)
          Html.div()(Html.text((pageModel.greeting :: history).mkString(" ")))
        case Page.Room(_, _, pageModel) => Html.div()(Html.text(pageModel.label))
        case Page.RoomPreview(_, pageModel) => Html.div()(Html.text(pageModel.label))
        case Page.Subject(_, pageModel) => Html.div()(Html.text(pageModel.label))
        case Page.Renaming(_) => Html.div()(Html.text("rename"))
        case Page.About => Html.div()(Html.text("about"))

    def viewAuthed[M](
        page: Page[M] & AuthedPage,
        appState: Int,
        db: TypedDb[Any],
        user: User,
        authContext: Unit
    ): Html[PageMsg] =
      record(Reached.ViewAuthed(page, user))
      page match
        case Page.Profile(pageModel) => Html.div()(Html.text(pageModel.tab))
        case Page.Settings => Html.div()(Html.text("settings"))
        case Page.Board(_, pageModel) => Html.div()(Html.text(pageModel.label))
        case Page.BoardWithFallback(_, pageModel) => Html.div()(Html.text(pageModel.label))

    def updatePublic[M](
        page: Page[M] & PublicPage,
        appState: Int,
        db: TypedDb[Any],
        viewer: Viewer,
        authContext: Unit,
        msg: PageMsg
    ): Out[M] =
      record(Reached.UpdatePublic(page, viewer, msg))
      (page, msg) match
        case (Page.Home(pageModel), PageMsg.SetGreeting(greeting)) =>
          (pageModel.copy(greeting = greeting), PageEffect.None)
        case (Page.Home(pageModel), PageMsg.SubmitNote(body)) =>
          val (form, effect) = pageModel.add.setDraft("body", body).submit
          (pageModel.copy(add = form), effect)
        case (Page.Home(pageModel), PageMsg.SubmitDraft) =>
          val (form, effect) = pageModel.add.submit
          (pageModel.copy(add = form), effect)
        case (Page.Renaming(pageModel), PageMsg.Rename(name)) =>
          val (form, effect) =
            pageModel.rename.setDraft("subject/name", name).submit(None, db, ())
          (pageModel.copy(rename = form), effect)
        case (Page.Home(pageModel), PageMsg.EditNoteDraft(body)) =>
          (pageModel.copy(add = pageModel.add.setDraft("body", body)), PageEffect.None)
        case (Page.Home(pageModel), PageMsg.ReplaceNoteDraft(body)) =>
          (pageModel.copy(add = AddNoteCommand.form.setDraft("body", body)), PageEffect.None)
        case (Page.Home(pageModel), PageMsg.RunRowAction(row)) =>
          val (action, effect) = pageModel.rowAction.run(AddNote(row), None, db, ())
          (pageModel.copy(rowAction = action), effect)
        case (Page.Home(pageModel), PageMsg.FindNotes) =>
          val (find, effect) = pageModel.find.run(FindNotes("milk"), None, db, ())
          (pageModel.copy(find = find), effect)
        case (Page.Home(pageModel), PageMsg.GoToProfile) =>
          (pageModel, PageEffect.Navigate(routes.urlFor[Page.Profile]))
        case (Page.Home(pageModel), PageMsg.GoToBoard(hasFallback)) =>
          val ref = RefTo[NavigationSubject]("board-1")
          val destination =
            if hasFallback then routes.urlFor[Page.BoardWithFallback](ref)
            else routes.urlFor[Page.Board](ref)
          (pageModel, PageEffect.Navigate(destination))
        case (Page.Home(pageModel), PageMsg.GoToRoom) =>
          (
            pageModel,
            PageEffect.Navigate(routes.urlFor[Page.Room]("room-9", "player-2"))
          )
        case (Page.Home(pageModel), PageMsg.RaiseError(reason)) =>
          (pageModel, PageEffect.Error(reason))
        case (Page.Home(pageModel), PageMsg.Celebrate) =>
          (pageModel, PageEffect.Toast(ToastIntent.success("Saved")))
        case (Page.Home(pageModel), PageMsg.BindPresence(secret)) =>
          (pageModel, PageEffect.SetPresence(Some(secret)))
        case (Page.Home(pageModel), PageMsg.LoadGreeting(greeting)) =>
          (pageModel, PageEffect.Run(Cmd.emit(PageMsg.SetGreeting(greeting))))
        case (Page.Home(pageModel), PageMsg.GoToPeople) =>
          (pageModel, PageEffect.Navigate(NativePage.People))
        case (Page.Home(pageModel), PageMsg.GoToCheckout) =>
          (pageModel, PageEffect.Navigate(UrlString("https://checkout.example.com/session/42")))
        case (Page.Home(pageModel), PageMsg.OpenReport) =>
          (pageModel, PageEffect.Navigate(StoredFileRef.fromKey("reports/march.pdf").toOption.get))
        case (Page.Home(pageModel), PageMsg.BatchErrorThenNavigate) =>
          (
            pageModel,
            PageEffect.batch(
              PageEffect.Error("cleared by navigation"),
              PageEffect.Navigate(routes.urlFor[Page.RoomPreview]("room-7"))
            )
          )
        case (Page.Home(pageModel), PageMsg.BatchNavigateThenError) =>
          (
            pageModel,
            PageEffect.batch(
              PageEffect.Navigate(routes.urlFor[Page.RoomPreview]("room-7")),
              PageEffect.Error("kept after navigation")
            )
          )
        case (Page.Home(pageModel), PageMsg.BatchNavigateThenPeople) =>
          (
            pageModel,
            PageEffect.batch(
              PageEffect.Navigate(routes.urlFor[Page.RoomPreview]("room-7")),
              PageEffect.Navigate(NativePage.People)
            )
          )
        case (Page.Home(pageModel), PageMsg.BatchRepeatedNavigation) =>
          val target = routes.urlFor[Page.RoomPreview]("room-7")
          (pageModel, PageEffect.batch(PageEffect.Navigate(target), PageEffect.Navigate(target)))
        case (Page.Home(pageModel), PageMsg.NestedBatchRepeatedNavigation) =>
          val target = routes.urlFor[Page.RoomPreview]("room-7")
          (
            pageModel,
            PageEffect.batch(
              PageEffect.Navigate(target),
              PageEffect.batch(PageEffect.None, PageEffect.Navigate(target))
            )
          )
        case (Page.Room(_, _, pageModel), PageMsg.SetRoomLabel(label)) =>
          (pageModel.copy(label = label), PageEffect.None)
        case (Page.RoomPreview(_, pageModel), PageMsg.SetRoomLabel(label)) =>
          (pageModel.copy(label = label), PageEffect.None)
        case (Page.Subject(_, pageModel), PageMsg.SetRoomLabel(label)) =>
          (pageModel.copy(label = label), PageEffect.None)
        case _ => throw new MatchError((page, msg))

    def updateAuthed[M](
        page: Page[M] & AuthedPage,
        appState: Int,
        db: TypedDb[Any],
        user: User,
        authContext: Unit,
        msg: PageMsg
    ): Out[M] =
      record(Reached.UpdateAuthed(page, user, msg))
      (page, msg) match
        case (Page.Profile(pageModel), PageMsg.SetGreeting(tab)) =>
          (pageModel.copy(tab = tab), PageEffect.None)
        case (Page.Profile(pageModel), PageMsg.SignOut) =>
          (pageModel, PageEffect.Logout)
        case _ => throw new MatchError((page, msg))

  private class MissingSubjectInitApp extends TestApp():
    private val missingSubject = RefTo[NavigationSubject]("missing-subject")

    override def initPage(
        page: Page[Any]
    ): PageEffect[PageMsg, Any, Unit] =
      reached = reached :+ Reached.InitPage(page)
      page match
        case Page.Room("room-9", _, _) =>
          PageEffect.Navigate(routes.urlFor[Page.Subject](missingSubject))
        case Page.Room("fallback", _, _) =>
          PageEffect.Navigate(routes.urlFor[Page.RoomPreview]("fallback"))
        case _ => PageEffect.None

  private val ada: User = User(
    id = RefTo[User]("user-ada"),
    createdAt = Instant.EPOCH,
    updatedAt = Instant.EPOCH,
    email = Email.unsafe("ada@example.com"),
    isActive = true,
    scopes = PermissionScopes.empty
  )

  private def withForm(page: Page[Any])(
      change: CommandFormHandle[Any, Unit, AddNote] => CommandFormHandle[Any, Unit, AddNote]
  ): Page[Any] = page match
    case Page.Home(home) => Page.Home(home.copy(add = change(home.add)))
    case other => other

  private def withoutPositions(page: Page[Any]): Page[Any] =
    withForm(page)(form => form.copy(handle = form.handle.copy(seen = SeenFields.unopened)))

  private def model(
      page: Page[Any] = Page.Home(HomeModel.init),
      hasConfirmedView: Boolean = true,
      actor: Option[User] = None,
      pageEpoch: Int = 0,
      notFound: Option[String] = None,
      error: Option[String] = None,
      toasts: List[marcel.ui.ToastItem] = Nil,
      commandsInFlight: Map[ClientReqId, CommandName] = Map.empty,
      lastPresenceRejectMs: Double = 0d,
      appState: Int = 0
  ): Model[Page[Any], Int, Unit] =
    val viewer = actor.fold[AuthorizedViewer[Unit]](AuthorizedViewer.Anonymous(()))(
      AuthorizedViewer.Admitted(_, ())
    )
    val confirmed = Option.when(hasConfirmedView)(
      HeldSnapshot(
        PublishedPosition("shell", PublishedRevision.zero),
        EventId(""),
        Map.empty,
        viewer,
        CoverState.empty
      )
    )
    val identity =
      try SyncIdentity.of(Option(org.scalajs.dom.window.localStorage.getItem("marcel-uid")))
      catch case _: Throwable => SyncIdentity.of(None)
    val empty = ClientSync.State.empty[Unit](identity).copy(confirmed = confirmed)
    val formRequest = page match
      case Page.Home(home) => home.add.lastReqId.map(_ -> AddNoteCommand.name).toMap
      case _ => Map.empty[ClientReqId, CommandName]
    val inFlight = commandsInFlight ++ formRequest
    val sync = inFlight.foldLeft(empty) { case (current, (id, command)) =>
      ClientSync
        .transition(
          current,
          current.session,
          ClientSync.Event
            .Dispatched(
              Optimistic.Pending(id, command, io.circe.Json.obj(), Nil),
              ClientSync.PageEpoch(pageEpoch)
            )
        )
        .state
    }
    val enqueuedAt = Instant.ofEpochMilli(js.Date.now().toLong)
    val outbox = inFlight.foldLeft(CommandOutbox.empty) { case (current, (id, command)) =>
      CommandOutbox
        .transition(
          current,
          CommandOutbox.Event.Dispatched(
            CommandOutbox
              .OutgoingCommand(id, command, io.circe.Json.obj(), Some(ArgsSignature("fixture")))
          ),
          enqueuedAt
        )
        .outbox
    }
    Model[Page[Any], Int, Unit](
      sync = sync,
      link = ServerLink.State(Socket.Idle(SocketAttempt.initial), Reachability.Reached),
      page =
        if hasConfirmedView then withForm(page)(_.shownAt(EventId.logStart))
        else page,
      appState = appState,
      pendingProtectedPage = None,
      pendingRoute = None,
      bootUrl = "https://app.test/",
      tabTitle = None,
      pageEpoch = pageEpoch,
      notFound = notFound,
      error = error,
      toasts = toasts,
      presenceOnline = Set.empty,
      presenceSecret = None,
      lastPresenceRejectMs = lastPresenceRejectMs,
      i18nReady = true,
      sessionLifecycle = MarcelTyrianApp.SessionLifecycle.Active(
        if hasConfirmedView then MarcelTyrianApp.ConnectionNotice.Quiet
        else MarcelTyrianApp.ConnectionNotice.Starting
      ),
      cache = MarcelTyrianApp.CachePhase.Settled(None),
      outbox = outbox
    )

  private def socketAttempt(value: Int): SocketAttempt = SocketAttempt(value)

  private def opening(
      value: Int,
      socket: Option[WebSocket[IO]]
  ): ServerLink.State[WebSocket[IO]] =
    ServerLink.State(
      Socket.Opening(Attempt(socketAttempt(value), Instant.EPOCH, 0), socket),
      Reachability.Reached
    )

  private def open(
      value: Int,
      socket: WebSocket[IO],
      heartbeat: Heartbeat = Heartbeat.Answered(Instant.EPOCH)
  ): ServerLink.State[WebSocket[IO]] =
    ServerLink.State(
      Socket.Open(Attempt(socketAttempt(value), Instant.EPOCH, 0), socket, heartbeat),
      Reachability.Reached
    )

  private def streaming(
      current: Model[Page[Any], Int, Unit],
      value: Int,
      socket: WebSocket[IO]
  ): Model[Page[Any], Int, Unit] =
    current.copy(
      link = open(value, socket),
      sync = current.sync.copy(socket =
        Some(
          ClientSync.ActiveSocket
            .Connected(socketAttempt(value), CoverState.empty, Set.empty, Set.empty)
        )
      )
    )

  private def pongDeadline(value: Int): ServerLink.Timer =
    ServerLink.Timer(
      ServerLink.Purpose.PongDeadline(socketAttempt(value)),
      Instant.EPOCH.plusSeconds(5)
    )

  private def unreachable(current: Model[Page[Any], Int, Unit]): Model[Page[Any], Int, Unit] =
    current.copy(link =
      current.link.copy(reachability = Reachability.Unreachable(ServerLink.Cause.ServerUnreachable))
    )

  private def authedModel(page: Page[Any]): Model[Page[Any], Int, Unit] =
    model(page = page, actor = Some(ada))

  private def submittedForm: (CommandFormHandle[Any, Unit, AddNote], ClientReqId) =
    val form: CommandFormHandle[Any, Unit, AddNote] =
      AddNoteCommand.form.setDraft("body", "buy milk")
    val (submitted, out) = form.submit
    out match
      case PageEffect.Command(_, _, Some(reqId)) => (submitted, reqId)
      case other => fail(s"expected PageEffect.Command, got $other")

  private def greetingOf(page: Page[Any]): String = page match
    case Page.Home(pageModel) => pageModel.greeting
    case other => fail(s"expected Page.Home, got $other")

  private def formOf(page: Page[Any]): CommandFormHandle[Any, Unit, AddNote] = page match
    case Page.Home(pageModel) => pageModel.add
    case other => fail(s"expected Page.Home, got $other")

  private def findOf(page: Page[Any]): QueryHandle[Any, Unit, FindNotes, FoundNotes] = page match
    case Page.Home(pageModel) => pageModel.find
    case other => fail(s"expected Page.Home, got $other")

  private def subscriptionIds(
      app: TestApp,
      current: Model[Page[Any], Int, Unit]
  ): Set[String] =
    SubHelper.flatten(app.subscriptions(current)).map(_.id).toSet

  private def documentWithoutMetadata(baseUri: String): js.Dynamic =
    js.Dynamic.literal(
      baseURI = baseUri,
      querySelector = ((_: String) => null): js.Function1[String, js.Any]
    )

  private def withNetworkWindow[A](run: => A): A =
    val globalThis = js.Dynamic.global.globalThis
    val previousWindow = globalThis.selectDynamic("window")
    globalThis.updateDynamic("window")(
      js.Dynamic.literal(
        location = js.Dynamic.literal(pathname = "/", protocol = "http:", host = "app.test"),
        document = documentWithoutMetadata("http://app.test/"),
        navigator = js.Dynamic.literal(onLine = true),
        addEventListener = ((_: String, _: js.Any) => ()): js.Function2[String, js.Any, Unit],
        removeEventListener = ((_: String, _: js.Any) => ()): js.Function2[String, js.Any, Unit]
      )
    )
    try run
    finally globalThis.updateDynamic("window")(previousWindow)

  private def withWallClockAt[A](instant: Instant)(run: => A): A =
    val date = js.Dynamic.global.Date
    val previousNow = date.selectDynamic("now")
    date.updateDynamic("now")((() => instant.toEpochMilli.toDouble): js.Function0[Double])
    try run
    finally date.updateDynamic("now")(previousNow)

  private def inertSocket(
      closes: AtomicInteger = new AtomicInteger(),
      sentFrames: AtomicReference[List[String]] = new AtomicReference(Nil)
  ): IO[WebSocket[IO]] =
    val globalThis = js.Dynamic.global.globalThis
    IO {
      val previousWindow = globalThis.selectDynamic("window")
      val previousWebSocket = globalThis.selectDynamic("WebSocket")
      globalThis.updateDynamic("window")(
        js.Dynamic.literal(
          location = js.Dynamic.literal(pathname = "/", protocol = "http:", host = "app.test"),
          document = documentWithoutMetadata("http://app.test/"),
          navigator = js.Dynamic.literal(onLine = true),
          observeSocketClose = (() =>
            val _ = closes.incrementAndGet()
          ): js.Function0[Unit],
          observeSocketSend = ((frame: String) =>
            val _ = sentFrames.updateAndGet(_ :+ frame)
          ): js.Function1[String, Unit]
        )
      )
      globalThis.updateDynamic("WebSocket")(js.constructorOf[InertWebSocket])
      (previousWindow, previousWebSocket)
    }.bracket(_ =>
      val command = WebSocket.connect[IO, WebSocket[IO]](
        "ws://app.test/ws/commits"
      ):
        case WebSocketConnect.Socket(socket) => socket
        case WebSocketConnect.Error(error) => fail(error.toString)
      CmdHelper.cmdToTaskList(command).sequence.map(_.flatten.head)
    )((previousWindow, previousWebSocket) =>
      IO {
        globalThis.updateDynamic("window")(previousWindow)
        globalThis.updateDynamic("WebSocket")(previousWebSocket)
      }
    )

  private def decodedFrames(frames: List[String]): List[SyncClientFrame] =
    frames.map(frame => io.circe.parser.decode[SyncClientFrame](frame).toTry.get)

  private def connectedUrls(
      command: Cmd[IO, Msg[PageMsg, AppMsg, Unit, Page[Any]]]
  ): IO[List[String]] =
    val globalThis = js.Dynamic.global.globalThis
    val urls = js.Array[String]()
    IO {
      val previousWindow = globalThis.selectDynamic("window")
      val previousWebSocket = globalThis.selectDynamic("WebSocket")
      globalThis.updateDynamic("window")(
        js.Dynamic.literal(
          location = js.Dynamic.literal(pathname = "/", protocol = "http:", host = "app.test"),
          document = documentWithoutMetadata("http://app.test/"),
          navigator = js.Dynamic.literal(onLine = true),
          observeSocketUrl = ((url: String) => urls.push(url): Unit): js.Function1[String, Unit]
        )
      )
      globalThis.updateDynamic("WebSocket")(js.constructorOf[InertWebSocket])
      (previousWindow, previousWebSocket)
    }.bracket(_ => CmdHelper.cmdToTaskList(command).sequence.map(_ => urls.toList))(
      (previousWindow, previousWebSocket) =>
        IO {
          globalThis.updateDynamic("window")(previousWindow)
          globalThis.updateDynamic("WebSocket")(previousWebSocket)
        }
    )

  private def executeWithBrowserHistory(
      cmd: Cmd[IO, Msg[PageMsg, AppMsg, Unit, Page[Any]]]
  ): IO[List[String]] = executeWithBrowserNavigation("/", cmd).map(_.pushedUrls)

  private final case class BrowserNavigation(
      pushedUrls: List[String],
      assignedUrls: List[String],
      replacedUrls: List[String],
      documentTitle: Option[String]
  )

  private def executeWithBrowserNavigation(
      basePath: String,
      cmd: Cmd[IO, Msg[PageMsg, AppMsg, Unit, Page[Any]]]
  ): IO[BrowserNavigation] =
    var pushedUrls = List.empty[String]
    var assignedUrls = List.empty[String]
    var replacedUrls = List.empty[String]
    val history = js.Dynamic.literal()
    history.updateDynamic("pushState")(
      ((_: String, _: String, url: String) => pushedUrls = pushedUrls :+ url): js.Function3[
        String,
        String,
        String,
        Unit
      ]
    )
    val location = js.Dynamic.literal()
    location.updateDynamic("assign")(
      ((url: String) => assignedUrls = assignedUrls :+ url): js.Function1[String, Unit]
    )
    location.updateDynamic("replace")(
      ((url: String) => replacedUrls = replacedUrls :+ url): js.Function1[String, Unit]
    )
    val document = documentWithoutMetadata(s"https://app.test$basePath")
    IO {
      val globalThis = js.Dynamic.global.globalThis
      val previousWindow = globalThis.selectDynamic("window")
      globalThis.updateDynamic("window")(
        js.Dynamic.literal(history = history, location = location, document = document)
      )
      previousWindow
    }.flatMap: previousWindow =>
      CmdHelper
        .cmdToTaskList(cmd)
        .sequence_
        .map(_ =>
          BrowserNavigation(
            pushedUrls,
            assignedUrls,
            replacedUrls,
            document.title.asInstanceOf[js.UndefOr[String]].toOption
          )
        )
        .guarantee(IO(js.Dynamic.global.globalThis.updateDynamic("window")(previousWindow)))

  private def routeAt(
      app: TestApp,
      pathname: String,
      basePath: String
  ): Msg[PageMsg, AppMsg, Unit, Page[Any]] =
    val globalThis = js.Dynamic.global.globalThis
    val previousWindow = globalThis.selectDynamic("window")
    globalThis.updateDynamic("window")(
      js.Dynamic.literal(
        location = js.Dynamic.literal(
          pathname = pathname,
          href = s"https://app.test$pathname"
        ),
        document = documentWithoutMetadata(s"https://app.test$basePath")
      )
    )
    try app.router(Location.Internal(LocationDetails.fromUrl(pathname)))
    finally globalThis.updateDynamic("window")(previousWindow)

  private type ShellModel = Model[Page[Any], Int, Unit]
  private type ShellMsg = Msg[PageMsg, AppMsg, Unit, Page[Any]]

  private def withPending(
      current: ShellModel,
      id: String,
      command: CommandName = AddNoteCommand.name
  ): ShellModel =
    val requestId = ClientReqId(id)
    if current.sync.requests.contains(requestId) then current
    else
      current.copy(
        sync = ClientSync
          .transition(
            current.sync,
            current.sync.session,
            ClientSync.Event.Dispatched(
              Optimistic.Pending(requestId, command, io.circe.Json.obj(), Nil),
              ClientSync.PageEpoch(current.pageEpoch)
            )
          )
          .state,
        outbox = CommandOutbox
          .transition(
            current.outbox,
            CommandOutbox.Event.Dispatched(
              CommandOutbox
                .OutgoingCommand(
                  requestId,
                  command,
                  io.circe.Json.obj(),
                  Some(ArgsSignature("fixture"))
                )
            ),
            Instant.ofEpochMilli(js.Date.now().toLong)
          )
          .outbox
      )

  private def overdue(
      current: ShellModel,
      id: ClientReqId,
      args: Json = Json.obj()
  ): ShellModel =
    current.copy(outbox =
      CommandOutbox
        .transition(
          CommandOutbox.empty,
          CommandOutbox.Event.Dispatched(
            CommandOutbox
              .OutgoingCommand(id, AddNoteCommand.name, args, Some(ArgsSignature("fixture")))
          ),
          Instant.ofEpochMilli(js.Date.now().toLong).minusSeconds(61)
        )
        .outbox
    )

  private def commandAnswered(
      id: String,
      answer: CommandOutbox.Answer[CommandResult[Unit]]
  ): ShellMsg =
    Msg.CommandAnswered(ClientReqId(id), answer)

  private def commandRejected(
      id: String,
      errors: List[OperationError],
      isOutdatedPage: Boolean = false
  ): ShellMsg =
    val response = OperationRejectedResponse(errors, isOutdatedPage)
    commandAnswered(id, CommandOutbox.Answer.Decided(CommandResult.Rejected(response)))

  private def complete(
      app: TestApp,
      current: ShellModel,
      id: String,
      patch: DbPatch
  ): (ShellModel, Cmd[IO, ShellMsg]) =
    val pending = withPending(current, id)
    val before = pending.sync.confirmed.get
    val target = before.position.copy(revision = before.position.revision.next)
    val update = AuthorizedDelta(
      before.position,
      target,
      patch,
      before.viewer,
      CoverState.empty,
      LiveQueryResults.empty,
      Nil
    )
    val receipt = CommandReceipt(ClientReqId(id), TxnId(id), patch, Nil)
    app.update(pending)(
      Msg.Sync(
        ClientSync.Event.Succeeded(SyncCommandResponse(AuthorizedUpdate.Delta(update), receipt))
      )
    )

  private def receiveSnapshot(
      app: TestApp,
      current: ShellModel,
      viewer: AuthorizedViewer[Unit] = AuthorizedViewer.Anonymous(())
  ): (ShellModel, Cmd[IO, ShellMsg]) =
    val recovering =
      ClientSync.transition(current.sync, current.sync.session, ClientSync.Event.Recover).state
    val ClientSync.Phase.Recovering(generation, _, _, _) = recovering.phase: @unchecked
    val snapshot = AuthorizedSnapshot(
      PublishedPosition(
        "shell",
        recovering.confirmed.fold(PublishedRevision.zero)(_.position.revision).next
      ),
      EventId("current"),
      Map.empty,
      viewer,
      CoverState.empty,
      LiveQueryResults.empty,
      Nil
    )
    app.update(current.copy(sync = recovering))(
      Msg.Sync(ClientSync.Event.Snapshot(ClientSync.RecoverySource.Http(generation), snapshot))
    )

  private final case class BootI18n(
      served: Option[I18nBootstrap] = None,
      stored: Option[String] = None,
      answer: I18nAnswer = I18nAnswer.Missing,
      isStorageFailing: Boolean = false
  )

  private enum I18nAnswer:
    case Missing, Unreachable
    case Serves(payload: I18nPayload, entityTag: Option[String])

  private object BootBrowser:
    def run(
        initialIdentity: Option[String],
        snapshotStatus: Int = 200,
        i18n: BootI18n = BootI18n(),
        bootstrapReply: Option[SyncBootstrap[Unit]] = None
    )(
        scenario: BootBrowser => IO[Unit]
    ): Future[Unit] =
      use(initialIdentity, snapshotStatus, i18n, bootstrapReply)(scenario).unsafeToFuture()

    def use[A](
        initialIdentity: Option[String],
        snapshotStatus: Int = 200,
        i18n: BootI18n,
        bootstrapReply: Option[SyncBootstrap[Unit]] = None
    )(
        scenario: BootBrowser => IO[A]
    ): IO[A] =
      Ref
        .of[IO, List[(String, String)]](Nil)
        .flatMap: fetches =>
          val browser =
            new BootBrowser(initialIdentity, snapshotStatus, i18n, fetches, bootstrapReply)
          browser.installed(scenario(browser))

  private final class BootBrowser(
      initialIdentity: Option[String],
      snapshotStatus: Int,
      i18n: BootI18n,
      fetches: Ref[IO, List[(String, String)]],
      bootstrapReply: Option[SyncBootstrap[Unit]]
  ):
    private val i18nKey = "marcel-i18n:/"
    private val commandReply = new AtomicReference(Option.empty[String])
    private val snapshotFailures = new AtomicInteger()
    private val nextAnswers = new AtomicReference(List.empty[(String, Int, String)])
    private val logoutStarted = Deferred.unsafe[IO, Unit]
    private val logoutResult = Deferred.unsafe[IO, Boolean]
    private val isLogoutDelayed = new AtomicBoolean(false)
    private val hasSessionCookie = new AtomicBoolean(initialIdentity.isDefined)
    private val hintRemovals = new AtomicInteger()
    def identityStorageEvents: Int = hintRemovals.get()
    def delayLogout(): Unit = isLogoutDelayed.set(true)
    def awaitLogout: IO[Unit] = logoutStarted.get
    def finishLogout(succeeds: Boolean): IO[Unit] = logoutResult.complete(succeeds).void
    private val i18nReleased = Deferred.unsafe[IO, Unit]
    private val isI18nHeld = new AtomicBoolean(false)
    def holdI18n(): Unit = isI18nHeld.set(true)
    def releaseI18n: IO[Unit] = i18nReleased.complete(()).void

    def replyToCommands(body: String): Unit = commandReply.set(Some(body))
    def failNextSnapshots(count: Int): Unit = snapshotFailures.set(count)
    private val commandBodyFailure = new AtomicBoolean(false)
    def failNextCommandResponseBody(): Unit = commandBodyFailure.set(true)
    def answerNextCommandWith(status: Int, body: String): Unit =
      answerNextWith("__marcel/commands/", status, body)
    def answerNextWith(pathPrefix: String, status: Int, body: String): Unit =
      val _ = nextAnswers.updateAndGet(_ :+ (pathPrefix, status, body))
    private val replacedDocumentUrls = new AtomicReference(List.empty[String])
    private val location = js.Dynamic.literal(
      pathname = "/",
      protocol = "http:",
      host = "app.test",
      href = "http://app.test/",
      search = "",
      hash = ""
    )
    location.updateDynamic("replace")(
      ((url: String) => replacedDocumentUrls.set(replacedDocumentUrls.get() :+ url)): js.Function1[
        String,
        Unit
      ]
    )
    private val storage = js.Dictionary(
      (initialIdentity.map("marcel-uid" -> _) ++ i18n.stored.map(i18nKey -> _)).toSeq*
    )

    private val socketFrames = new AtomicReference(List.empty[String])
    def sentSocketFrames: IO[List[SyncClientFrame]] = IO(decodedFrames(socketFrames.get()))

    def dbRequests: IO[Int] =
      fetches.get.map(_.count((url, _) => url.startsWith("__marcel/db?sync=2")))
    def commandRequests: IO[List[String]] = fetches.get.map(_.collect {
      case (url, _) if url.startsWith("__marcel/commands/") => url.takeWhile(_ != '?')
    })
    def queryRequests: IO[List[String]] = fetches.get.map(_.collect {
      case (url, _) if url.startsWith("__marcel/queries/") => url
    })
    private val observedBootstraps = new AtomicReference(List.empty[SyncBootstrapRequest])
    def bootstrapRequests: IO[List[SyncBootstrapRequest]] = IO(observedBootstraps.get())
    private val observedCommands = new AtomicReference(List.empty[SyncCommandRequest])
    def commandBodies: IO[List[SyncCommandRequest]] = IO(observedCommands.get())
    def authRequests: IO[Int] = fetches.get.map(_.count((url, _) => url == "__marcel/auth/me"))
    def i18nRequests: IO[Int] = fetches.get.map(_.count((url, _) => url == "__marcel/i18n"))
    def copyWhileI18nFetches: IO[List[String]] =
      fetches.get.map(_.collect { case ("__marcel/i18n", connecting) => connecting })
    def href: String = location.href.asInstanceOf[String]
    def pathname: String = location.pathname.asInstanceOf[String]
    def search: String = location.search.asInstanceOf[String]
    def fragment: String = location.hash.asInstanceOf[String]

    def replacedDocuments: List[String] = replacedDocumentUrls.get()

    def servedUnder(basePath: String): Unit = document.baseURI = s"http://app.test$basePath"

    def setOnline(isOnline: Boolean): Unit = window.navigator.updateDynamic("onLine")(isOnline)

    def openedAt(url: String): Unit =
      val target = new org.scalajs.dom.URL(url, document.baseURI.asInstanceOf[String])
      location.href = target.href
      location.pathname = target.pathname
      location.search = target.search
      location.hash = target.hash

    def routerMessage(app: TestApp): ShellMsg =
      app.router(Location.Internal(LocationDetails.fromUrl(href)))
    def setIdentity(value: String): Unit = storage("marcel-uid") = value
    def storedIdentity: Option[String] = storage.get("marcel-uid")
    def storedI18n: Option[String] = storage.get(i18nKey)

    private def response(url: String): js.Dynamic =
      def matches(answer: (String, Int, String)) = url.startsWith(answer._1)
      val nextAnswer = nextAnswers
        .getAndUpdate { answers =>
          val (before, after) = answers.span(answer => !matches(answer))
          before ++ after.drop(1)
        }
        .find(matches)
      val (status, body, headers) = url match
        case _ if nextAnswer.isDefined =>
          val (_, answerStatus, answerBody) = nextAnswer.get
          (answerStatus, answerBody, js.Dictionary.empty[String])
        case path if path.startsWith("__marcel/db?sync=2") =>
          val viewer =
            if hasSessionCookie.get() && snapshotStatus == 200 then
              AuthorizedViewer.Admitted(ada, ())
            else AuthorizedViewer.Anonymous(())
          val snapshot = AuthorizedSnapshot(
            PublishedPosition("boot", PublishedRevision.zero.next),
            EventId("evt-1"),
            Map.empty,
            viewer,
            CoverState.empty,
            LiveQueryResults.empty,
            Nil
          )
          val bootstrap: SyncBootstrap[Unit] =
            bootstrapReply.getOrElse(SyncBootstrap.FullSnapshot(snapshot))
          (
            if snapshotStatus == 401 then 401 else 200,
            bootstrap.asJson.noSpaces,
            js.Dictionary.empty[String]
          )
        case path if path.startsWith("__marcel/commands/") && commandReply.get().isDefined =>
          (200, commandReply.get().get, js.Dictionary.empty[String])
        case path if path.startsWith("__marcel/queries/") =>
          (200, QueryResponse(FoundNotes(2)).asJson.noSpaces, js.Dictionary.empty[String])
        case "__marcel/i18n" =>
          i18n.answer match
            case I18nAnswer.Serves(payload, entityTag) =>
              (200, payload.asJson.noSpaces, js.Dictionary(entityTag.map("ETag" -> _).toSeq*))
            case I18nAnswer.Missing | I18nAnswer.Unreachable => (404, "", js.Dictionary.empty)
        case _ => (404, "", js.Dictionary.empty[String])
      js.Dynamic.newInstance(js.Dynamic.global.Response)(
        body,
        js.Dynamic.literal(status = status, headers = headers)
      )

    private val fetch: js.Function2[String, js.Any, js.Promise[js.Dynamic]] = (url, options) =>
      if url.startsWith("__marcel/db?sync=2") then
        val body = options.asInstanceOf[js.Dynamic].body.asInstanceOf[String]
        val request = io.circe.parser.decode[SyncBootstrapRequest](body).toOption.get
        val _ = observedBootstraps.updateAndGet(_ :+ request)
      if url.startsWith("__marcel/commands/") then
        val body = options.asInstanceOf[js.Dynamic].body.asInstanceOf[String]
        val request = io.circe.parser.decode[SyncCommandRequest](body).toOption.get
        val _ = observedCommands.updateAndGet(_ :+ request)
      fetches
        .update(_ :+ (url -> t(FrameworkCopy.connecting)))
        .flatMap: _ =>
          val isFailingSnapshot = url.startsWith("__marcel/db?sync=2") &&
            snapshotFailures.getAndUpdate(remaining => math.max(remaining - 1, 0)) > 0
          if isFailingSnapshot || (url == "__marcel/i18n" && i18n.answer == I18nAnswer.Unreachable)
          then
            IO.raiseError(
              js.JavaScriptException(
                js.Dynamic.newInstance(js.Dynamic.global.TypeError)(
                  "NetworkError when attempting to fetch resource."
                )
              )
            )
          else if url.startsWith("__marcel/commands/") && commandBodyFailure.getAndSet(false) then
            IO(
              js.Dynamic.literal(
                status = 200,
                text = (
                    () => js.Promise.reject(js.Error("command response body dropped"))
                ): js.Function0[js.Promise[Nothing]]
              )
            )
          else if url == "__marcel/i18n" && isI18nHeld.get() then
            i18nReleased.get *> IO(response(url))
          else if url == "__marcel/auth/logout" && isLogoutDelayed.get() then
            logoutStarted.complete(()).void *> logoutResult.get.flatMap: succeeds =>
              if succeeds then
                IO {
                  hasSessionCookie.set(false)
                  response(url)
                }
              else IO.raiseError(js.JavaScriptException(js.Error("logout transport failed")))
          else IO(response(url))
        .unsafeToPromise()

    private def servedMeta(name: String): Option[String] = i18n.served.flatMap: bootstrap =>
      if name == I18nBootstrap.LocaleMetaName then Some(bootstrap.locale.tag)
      else if name == I18nBootstrap.RevisionMetaName then Some(bootstrap.revision.value)
      else None

    private val document = js.Dynamic.literal(
      baseURI = "http://app.test/",
      querySelector = (
          (selector: String) =>
            servedMeta(selector.stripPrefix("meta[name='").stripSuffix("']"))
              .map(content =>
                js.Dynamic.literal(
                  getAttribute = (
                      (attribute: String) => if attribute == "content" then content else null
                  ): js.Function1[String, String]
                )
              )
              .orNull
      ): js.Function1[String, js.Dynamic]
    )

    private def checkedStorageKey(key: String): Unit =
      if i18n.isStorageFailing && key == i18nKey then
        throw js.JavaScriptException(js.Error("SecurityError"))

    private val window = js.Dynamic.literal(
      location = location,
      document = document,
      navigator = js.Dynamic.literal(onLine = true),
      history = js.Dynamic.literal(
        pushState = ((_: js.Any, _: String, url: String) => openedAt(url)): js.Function3[
          js.Any,
          String,
          String,
          Unit
        ],
        replaceState = ((_: js.Any, _: String, url: String) => openedAt(url)): js.Function3[
          js.Any,
          String,
          String,
          Unit
        ]
      ),
      localStorage = js.Dynamic.literal(
        getItem = ((key: String) =>
          checkedStorageKey(key)
          storage.get(key).orNull
        ): js.Function1[String, String],
        setItem = (
            (key: String, value: String) =>
              checkedStorageKey(key)
              storage(key) = value
        ): js.Function2[String, String, Unit],
        removeItem = ((key: String) =>
          if key == "marcel-uid" && storage.contains(key) then
            val _ = hintRemovals.incrementAndGet()
          js.special.delete(storage, key)
        ): js.Function1[String, Unit]
      ),
      addEventListener = ((_: String, _: js.Any) => ()): js.Function2[String, js.Any, Unit],
      removeEventListener = ((_: String, _: js.Any) => ()): js.Function2[String, js.Any, Unit],
      observeSocketSend = ((frame: String) =>
        val _ = socketFrames.updateAndGet(_ :+ frame)
      ): js.Function1[String, Unit]
    )

    private def installed[A](scenario: IO[A]): IO[A] =
      val globalThis = js.Dynamic.global.globalThis
      val replaced = List("window", "fetch", "WebSocket")
      IO {
        val previous = replaced.map(name => name -> globalThis.selectDynamic(name))
        val previousMessages = I18n.current
        globalThis.updateDynamic("window")(window)
        globalThis.updateDynamic("fetch")(fetch)
        globalThis.updateDynamic("WebSocket")(js.constructorOf[InertWebSocket])
        I18n.install(Messages.source)
        (previous, previousMessages)
      }.bracket(_ => scenario)((previous, previousMessages) =>
        IO {
          previous.foreach((name, value) => globalThis.updateDynamic(name)(value))
          I18n.install(previousMessages)
        }
      )

    def execute(cmd: Cmd[IO, ShellMsg]): IO[List[ShellMsg]] =
      CmdHelper.cmdToTaskList(cmd).sequence.map(_.flatten)

    def boot(app: TestApp): IO[(ShellModel, List[ShellMsg])] =
      IO(app.init(Map.empty)).flatMap((model, cmd) => execute(cmd).map(model -> _))

    /** Boots with each boot command in its own fiber, returning once all but one settle; the
      * returned action awaits the last one and yields its messages.
      */
    def bootAwaitingLast(app: TestApp): IO[(ShellModel, List[ShellMsg], IO[List[ShellMsg]])] =
      for
        (model, cmd) <- IO(app.init(Map.empty))
        tasks = CmdHelper.cmdToTaskList(cmd)
        settled <- CountDownLatch[IO](tasks.size - 1)
        produced <- Ref.of[IO, List[ShellMsg]](Nil)
        fibers <- tasks.traverse(task =>
          task.flatMap(msg => produced.update(_ ++ msg.toList)).guarantee(settled.release).start
        )
        _ <- settled.await
        early <- produced.get
      yield (
        model,
        early,
        fibers.traverse_(_.joinWithNever) *> produced.get.map(_.drop(early.size))
      )

    def deliver(
        app: TestApp,
        model: ShellModel,
        msgs: List[ShellMsg]
    ): IO[(ShellModel, List[ShellMsg])] =
      msgs.foldLeftM((model, List.empty[ShellMsg])) { case ((current, produced), msg) =>
        val (next, cmd) = app.update(current)(msg)
        execute(cmd).map(more => (next, produced ++ more))
      }

    def deliverAll(
        app: TestApp,
        current: ShellModel,
        messages: List[ShellMsg],
        remaining: Int = 16
    ): IO[ShellModel] =
      if messages.isEmpty then IO.pure(current)
      else if remaining == 0 then
        IO.raiseError(new IllegalStateException("bootstrap did not settle"))
      else
        deliver(app, current, messages).flatMap((next, produced) =>
          deliverAll(app, next, produced, remaining - 1)
        )

    def bootSynced(app: TestApp): IO[ShellModel] =
      for
        (booted, messages) <- boot(app)
        synced <- deliverAll(app, booted, messages)
      yield synced

  private def isI18nAnswer(msg: ShellMsg): Boolean = msg match
    case Msg.I18nLoaded() => true
    case _ => false

  private def isLoadingView(app: TestApp, current: ShellModel): Boolean =
    render(app.view(current)).contains(s"""aria-label="${t(FrameworkCopy.loading)}"""")

  private def connectionStatus(app: TestApp, current: ShellModel): Tag[ShellMsg] =
    app.view(current) match
      case Tag(_, _, children, _) =>
        children.collect {
          case region @ Tag("div", attributes, _, _)
              if attributes.contains(Attribute("role", "status")) =>
            region
        } match
          case List(status) => status
          case other => fail(s"expected one connection status region, got $other")
      case other => fail(s"expected the shell, got $other")

  private def assertConnectionStatus(
      app: TestApp,
      current: ShellModel,
      expected: String = ""
  ): Unit =
    val status = connectionStatus(app, current)
    assert(status.attributes.contains(Attribute("aria-atomic", "true")))
    assertEquals(status.children, Option.when(expected.nonEmpty)(text(expected)).toList)

  private def connectionStatusKey(app: TestApp, current: ShellModel): String =
    Rendering.toVNode(connectionStatus(app, current).map(_ => ()), _ => (), _ => ()) match
      case VNode.Element("div", data, _) =>
        data.key.getOrElse(fail("expected a keyed status region"))
      case other => fail(s"expected a status region element, got $other")

  private def renderedShellBanner(app: TestApp, current: ShellModel): String =
    app.view(current) match
      case Tag(_, _, _ :: _ :: banner :: _, _) => banner.render
      case other => fail(s"expected a shell banner slot, got $other")

  private object DefaultsApp
      extends DefaultsShell(
        Routes.unsafe(
          Seq(
            Routes.tableEntry(
              Route.static[Page.Home]("/")(Page.Home(HomeModel.init)),
              requiresLogin = false
            )
          )
        )
      )

  private class DefaultsShell(val routes: Routes[Page[Any], Tuple])
      extends MarcelTyrianApp[Page, PageMsg, Unit, Nothing, Any, Unit](using
        new SchemaEntities[Any](Nil),
        CirceDecoder[Unit],
        CirceEncoder[Unit]
      ):
    val initialPage: Page[Any] = Page.Home(HomeModel.init)
    val initialAppState: Unit = ()
    val readPolicy: ReadPolicy.Aux[Any, Unit] = ReadPolicy.unsafeUnfiltered
    val invariants: InvariantSet = InvariantSet.empty
    val pageTiers: PageTiers[Page[Any]] = PageTiers.unsafe[Page[Any]]()
    val handleLifecycle: HandleScan[Page[Any]] = HandleScan.derived
    def viewPublic[M](
        p: Page[M] & PublicPage,
        s: Unit,
        db: TypedDb[Any],
        v: Viewer,
        a: Unit
    ): Html[PageMsg] =
      Html.div()()
    def viewAuthed[M](
        p: Page[M] & AuthedPage,
        s: Unit,
        db: TypedDb[Any],
        u: User,
        a: Unit
    ): Html[PageMsg] =
      Html.div()()
    def updatePublic[M](
        p: Page[M] & PublicPage,
        s: Unit,
        db: TypedDb[Any],
        v: Viewer,
        a: Unit,
        m: PageMsg
    ): Out[M] = p match
      case Page.Home(model) => (model, PageEffect.None)
      case Page.Room(_, _, model) => (model, PageEffect.None)
      case Page.RoomPreview(_, model) => (model, PageEffect.None)
      case Page.Subject(_, model) => (model, PageEffect.None)
      case Page.Renaming(model) => (model, PageEffect.None)
      case Page.About => throw new MatchError((p, m))
    def updateAuthed[M](
        p: Page[M] & AuthedPage,
        s: Unit,
        db: TypedDb[Any],
        u: User,
        a: Unit,
        m: PageMsg
    ): Out[M] = p match
      case Page.Profile(model) => (model, PageEffect.None)
      case Page.Board(_, model) => (model, PageEffect.None)
      case Page.BoardWithFallback(_, model) => (model, PageEffect.None)
      case Page.Settings => throw new MatchError((p, m))

  test("the app root opens initialPage when no route owns it"):
    val app = new DefaultsShell(
      Routes.unsafe(
        Seq(
          Routes.tableEntry(
            Route.static[Page.Home]("/home")(Page.Home(HomeModel.init)),
            requiresLogin = false
          )
        )
      )
    )
    val start = model(page = Page.About).copy(appState = ())
    val (atRoot, _) = app.update(start)(Msg.RouteChanged(""))
    val (elsewhere, _) = app.update(start)(Msg.RouteChanged("nowhere"))
    assertEquals(
      (withoutPositions(atRoot.page), atRoot.notFound),
      (Page.Home(HomeModel.init), None)
    )
    assertEquals((elsewhere.page, elsewhere.notFound), (Page.About, Some("/nowhere")))

  test("the app root opens initialPage ahead of the app's onUnmatched page"):
    val app = new DefaultsShell(
      Routes
        .unsafe(
          Seq(
            Routes.tableEntry(
              Route.static[Page.Home]("/home")(Page.Home(HomeModel.init)),
              requiresLogin = false
            )
          )
        )
        .onUnmatched(_ => Page.About)
    )
    val start = model(page = Page.RoomPreview("room-1", RoomModel("preview"))).copy(appState = ())
    val (atRoot, _) = app.update(start)(Msg.RouteChanged(""))
    val (elsewhere, _) = app.update(start)(Msg.RouteChanged("nowhere"))
    assertEquals(
      (withoutPositions(atRoot.page), atRoot.notFound),
      (Page.Home(HomeModel.init), None)
    )
    assertEquals((elsewhere.page, elsewhere.notFound), (Page.About, None))

  test("initPage defaults to no side effect — a page that fetches nothing wires nothing"):
    assertEquals(DefaultsApp.initPage(Page.Home(HomeModel.init)), PageEffect.None)
    assertEquals(DefaultsApp.initPage(Page.Profile(ProfileModel("overview"))), PageEffect.None)

  test("commandConfirmed defaults to no hook — the shell's own unlock is the whole lifecycle"):
    val confirmed =
      ConfirmedCommand(ClientReqId("req-1"), AddNoteCommand.name, DbPatch.empty(EventId("")))
    assertEquals(DefaultsApp.commandConfirmed(Page.Home(HomeModel.init), confirmed), None)

  test("presenceRejected defaults to no hook — the subject just shows offline until re-register"):
    assertEquals(DefaultsApp.presenceRejected(Page.Home(HomeModel.init)), None)

  test("app and page subscriptions default to disabled"):
    assertEquals(DefaultsApp.appSubscriptions(()), Sub.None)
    assertEquals(DefaultsApp.pageSubscriptions(Page.Home(HomeModel.init)), Sub.None)

  test("toasterSide defaults to the bottom-right corner"):
    assertEquals(DefaultsApp.toasterSide, ToasterSide.BottomRight)

  test("loadingView defaults to the framework spinner"):
    val out = render(DefaultsApp.loadingView)
    assert(out.contains("""role="status""""), out)
    assert(out.contains("animate-spin"), out)
    assert(out.contains("min-h-screen"), out)

  test("newClientReqId mints a distinct RFC 4122 v4 id on every call"):
    val first = DefaultsApp.newClientReqId()
    val second = DefaultsApp.newClientReqId()
    assertNotEquals(first.value, second.value)
    val uuidV4 = "^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$".r
    assert(uuidV4.matches(first.value), s"not a v4 UUID: ${first.value}")
    assert(uuidV4.matches(second.value), s"not a v4 UUID: ${second.value}")

  test("logTechnical defers the console write instead of performing it at construction"):
    // Pages call this from `update`, which must stay pure; the write happens when the runtime
    // interprets the Cmd.
    DefaultsApp.logTechnical("codec drift on the commits frame") match
      case Cmd.SideEffect(_) => ()
      case other => fail(s"expected a deferred side effect, got $other")

  test("view shows the loading view until the first snapshot arrives"):
    val app = new TestApp()
    val unsynced = model(hasConfirmedView = false)
    val out = render(app.view(unsynced))
    assertEquals(unsynced.optimistic, None)
    assert(out.contains(s"""aria-label="${t(FrameworkCopy.loading)}""""), out)
    assertEquals(app.reached, Nil, "no page may render before the gate opens")

  test("view dispatches a public page to viewPublic with the resolved viewer"):
    val app = new TestApp()
    val shown = model(page = Page.Home(HomeModel("welcome", AddNoteCommand.form)))
    val out = render(app.view(shown))
    assert(out.contains("welcome"), out)
    assertEquals(
      app.reached,
      List(Reached.ViewPublic(shown.page, Viewer.Anonymous))
    )

  test("app-global state is visible to the app wrapper and changes through typed app messages"):
    val app = new TestApp()
    val before = model(appState = 4)
    val renderedBefore = render(app.view(before))
    assert(renderedBefore.contains("global-count"), renderedBefore)
    assert(renderedBefore.contains(">4<"), renderedBefore)

    val (next, _) = app.update(before)(Msg.App(AppMsg.Increment))
    assertEquals(next.appState, 5)
    val renderedAfter = render(app.view(next))
    assert(renderedAfter.contains(">5<"), renderedAfter)

  test("the current app-global state reaches page rendering and page update dispatch"):
    val app = new TestApp():
      override def viewPublic[M](
          page: Page[M] & PublicPage,
          appState: Int,
          db: TypedDb[Any],
          viewer: Viewer,
          authContext: Unit
      ): Html[PageMsg] = div(text(s"page-state=$appState"))

      override def updatePublic[M](
          page: Page[M] & PublicPage,
          appState: Int,
          db: TypedDb[Any],
          viewer: Viewer,
          authContext: Unit,
          msg: PageMsg
      ): Out[M] = (page, msg) match
        case (Page.Home(pageModel), PageMsg.SetGreeting(greeting)) =>
          (
            pageModel.copy(greeting = s"$greeting-$appState"),
            PageEffect.None
          )
        case (Page.Room(_, _, pageModel), _) => (pageModel, PageEffect.None)
        case (Page.RoomPreview(_, pageModel), _) => (pageModel, PageEffect.None)
        case _ => throw new MatchError((page, msg))

    val before = model(appState = 6)
    assert(render(app.view(before)).contains("page-state=6"))
    val (next, _) = app.update(before)(Msg.Page(0, PageMsg.SetGreeting("hello")))
    assertEquals(greetingOf(next.page), "hello-6")

  test("app messages survive page navigation and do not use the page epoch"):
    val app = new TestApp()
    val navigated = authedModel(Page.Profile(ProfileModel("overview"))).copy(
      appState = 8,
      pageEpoch = 12
    )
    val (next, _) = app.update(navigated)(Msg.App(AppMsg.Increment))
    assertEquals(next.page, navigated.page)
    assertEquals(next.pageEpoch, 12)
    assertEquals(next.appState, 9)

  test("subscriptions namespace app and page identities independently"):
    val ids = subscriptionIds(new TestApp(), model(pageEpoch = 7))
    assert(ids.contains("app/0/global-clock"), ids)
    assert(ids.contains("page/7/page-clock"), ids)
    assert(ids.contains("browser-connectivity"), ids)

  test("browser connectivity subscription emits current state, events, and removes listeners"):
    val app = new TestApp()
    val listeners = js.Dictionary.empty[js.Any]
    var removed = Set.empty[String]
    var received = List.empty[ShellMsg]
    val fakeWindow = js.Dynamic.literal(
      navigator = js.Dynamic.literal(onLine = false),
      addEventListener = (
          (name: String, listener: js.Any) => listeners(name) = listener
      ): js.Function2[String, js.Any, Unit],
      removeEventListener = (
          (name: String, listener: js.Any) =>
            if listeners.get(name).contains(listener) then removed += name
      ): js.Function2[String, js.Any, Unit]
    )
    val globalThis = js.Dynamic.global.globalThis
    val previousWindow = globalThis.selectDynamic("window")
    globalThis.updateDynamic("window")(fakeWindow)
    val observe = SubHelper
      .flatten(app.subscriptions(model()))
      .find(_.id == "browser-connectivity")
      .get
      .asInstanceOf[Sub.Observe[IO, Any, ShellMsg]]
    def awaitListeners: IO[Unit] =
      IO(
        listeners.contains("online") &&
          received.contains(Msg.Link(ServerLink.Evidence.BrowserWentOffline))
      ).flatMap: ready =>
        if ready then IO.unit else IO.sleep(10.millis) *> awaitListeners
    SubHelper
      .runObserve(observe) {
        case Right(Some(message)) => received = received :+ message
        case _ => ()
      }
      .flatMap: (_, cancel) =>
        awaitListeners *> IO {
          listeners("online")
            .asInstanceOf[js.Function1[js.Any, Unit]](js.Dynamic.literal())
          assertEquals(
            received,
            List(
              Msg.Link(ServerLink.Evidence.BrowserWentOffline),
              Msg.Link(ServerLink.Evidence.BrowserWentOnline)
            )
          )
        } *> cancel *> IO(assertEquals(removed, Set("offline", "online")))
      .guarantee(IO(globalThis.updateDynamic("window")(previousWindow)))
      .unsafeToFuture()

  private final class FakeBrowser(isOnline: Boolean):
    val listeners = js.Dictionary.empty[js.Any]
    var removed = Set.empty[String]
    private def eventTarget(name: String): js.Dynamic = js.Dynamic.literal(
      addEventListener = (
          (event: String, listener: js.Any) => listeners(s"$name:$event") = listener
      ): js.Function2[String, js.Any, Unit],
      removeEventListener = (
          (event: String, listener: js.Any) =>
            if listeners.get(s"$name:$event").contains(listener) then removed += s"$name:$event"
      ): js.Function2[String, js.Any, Unit]
    )
    val navigator = js.Dynamic.literal(onLine = isOnline)
    val document = eventTarget("document")
    document.updateDynamic("visibilityState")("visible")
    val window = eventTarget("window")
    window.updateDynamic("navigator")(navigator)
    window.updateDynamic("document")(document)
    def dispatch(listener: String, event: js.Dynamic = js.Dynamic.literal()): Unit =
      listeners(listener).asInstanceOf[js.Function1[js.Any, Unit]](event)

  private def observeMisses(app: TestApp)(
      interact: (ShellModel, () => List[ShellMsg]) => IO[Unit]
  ): IO[Unit] =
    inertSocket().flatMap: socket =>
      val current = streaming(model(actor = Some(ada)), 1, socket)
      listenForPageReads(app, current)(received => interact(current, received))

  private def listenForPageReads[A](app: TestApp, current: ShellModel)(
      interact: (() => List[ShellMsg]) => IO[A]
  ): IO[A] =
    var received = List.empty[ShellMsg]
    val observe = SubHelper
      .flatten(app.subscriptions(current))
      .find(_.id == s"page-read-misses/${current.sync.session.value}")
      .get
      .asInstanceOf[Sub.Observe[IO, Any, ShellMsg]]
    IO(ClientSlices.reset(current.sync.session)) *>
      observe.observable
        .flatMap(listen =>
          listen(_.toOption.flatMap(observe.toMsg).foreach(msg => received = received :+ msg))
        )
        .flatMap(release => interact(() => received).guarantee(release.getOrElse(IO.unit)))

  private def observeFrameworkSub(id: String, browser: FakeBrowser, lastListener: String)(
      interact: (() => List[ShellMsg]) => Unit
  ): IO[Unit] =
    val app = new TestApp()
    val current = model()
    val globalThis = js.Dynamic.global.globalThis
    val previousWindow = globalThis.selectDynamic("window")
    var received = List.empty[ShellMsg]
    def awaitListener: IO[Unit] =
      IO(browser.listeners.contains(lastListener)).flatMap: ready =>
        if ready then IO.sleep(10.millis) else IO.sleep(10.millis) *> awaitListener
    IO(globalThis.updateDynamic("window")(browser.window))
      .flatMap: _ =>
        val observe = SubHelper
          .flatten(app.subscriptions(current))
          .find(_.id == id)
          .get
          .asInstanceOf[Sub.Observe[IO, Any, ShellMsg]]
        SubHelper.runObserve(observe) {
          case Right(Some(message)) => received = received :+ message
          case _ => ()
        }
      .flatMap((_, cancel) => awaitListener *> IO(interact(() => received)) *> cancel)
      .guarantee(IO(globalThis.updateDynamic("window")(previousWindow)))

  test("an online boot emits no connectivity event, then one per browser event"):
    val browser = FakeBrowser(isOnline = true)
    observeFrameworkSub("browser-connectivity", browser, "window:online") { received =>
      assertEquals(received(), Nil)
      browser.dispatch("window:offline")
      browser.dispatch("window:online")
      assertEquals(
        received(),
        List(
          Msg.Link(ServerLink.Evidence.BrowserWentOffline),
          Msg.Link(ServerLink.Evidence.BrowserWentOnline)
        )
      )
    }.flatMap(_ => IO(assertEquals(browser.removed, Set("window:offline", "window:online"))))
      .unsafeToFuture()

  test("a tab wakes when it becomes visible, is restored from the page cache, or resumes"):
    val browser = FakeBrowser(isOnline = true)
    val wokeOnline: ShellMsg = Msg.Link(ServerLink.Evidence.Woke(isBrowserOnline = true))
    observeFrameworkSub("page-wake", browser, "document:resume") { received =>
      browser.document.updateDynamic("visibilityState")("hidden")
      browser.dispatch("document:visibilitychange")
      assertEquals(received(), Nil)
      browser.document.updateDynamic("visibilityState")("visible")
      browser.dispatch("document:visibilitychange")
      assertEquals(received(), List(wokeOnline))
      browser.dispatch("window:pageshow", js.Dynamic.literal(persisted = false))
      assertEquals(received(), List(wokeOnline))
      browser.dispatch("window:pageshow", js.Dynamic.literal(persisted = true))
      assertEquals(received(), List(wokeOnline, wokeOnline))
      browser.navigator.updateDynamic("onLine")(false)
      browser.dispatch("document:resume")
      assertEquals(
        received(),
        List(wokeOnline, wokeOnline, Msg.Link(ServerLink.Evidence.Woke(isBrowserOnline = false)))
      )
    }.flatMap(_ =>
      IO(
        assertEquals(
          browser.removed,
          Set("document:visibilitychange", "window:pageshow", "document:resume")
        )
      )
    ).unsafeToFuture()

  test("app and page local ids cannot replace a framework subscription with the same id"):
    val app = new TestApp():
      override def appSubscriptions(appState: Int): Sub[IO, AppMsg] =
        Sub.every[IO](1.second, "sync-identity").map(_ => AppMsg.Increment)
      override def pageSubscriptions(page: Page[Any]): Sub[IO, PageMsg] =
        Sub.every[IO](1.second, "sync-identity").map(_ => PageMsg.SetGreeting("tick"))

    val ids = SubHelper.flatten(app.subscriptions(model(pageEpoch = 2))).map(_.id)
    assert(ids.contains("sync-identity"), ids)
    assert(ids.contains("app/0/sync-identity"), ids)
    assert(ids.contains("page/2/sync-identity"), ids)

  test("an app subscription hook failure preserves page and framework subscriptions"):
    val app = new TestApp():
      override def appSubscriptions(appState: Int): Sub[IO, AppMsg] =
        throw new IllegalStateException("broken app subscription")

    val ids = subscriptionIds(app, model())
    assertEquals(
      ids,
      Set(
        "browser-connectivity",
        "busy-buttons",
        "field-refusals",
        "live-query-reads",
        "page-focus",
        "page-wake",
        "page-read-misses/0",
        "sync-identity",
        "page/0/page-clock"
      )
    )

  test("a page subscription hook failure preserves app and framework subscriptions"):
    val app = new TestApp():
      override def pageSubscriptions(page: Page[Any]): Sub[IO, PageMsg] =
        throw new IllegalStateException("broken page subscription")

    val before = model()
    val beforeIds = subscriptionIds(app, before)
    assertEquals(
      beforeIds,
      Set(
        "browser-connectivity",
        "busy-buttons",
        "field-refusals",
        "live-query-reads",
        "page-focus",
        "page-wake",
        "page-read-misses/0",
        "sync-identity",
        "app/0/global-clock"
      )
    )

    val (after, _) = app.update(before)(Msg.Page(0, PageMsg.SetGreeting("still-running")))
    assertEquals(greetingOf(after.page), "still-running")
    assertEquals(subscriptionIds(app, after), beforeIds)

  test("failures in both app-owned subscription hooks preserve framework subscriptions"):
    val app = new TestApp():
      override def appSubscriptions(appState: Int): Sub[IO, AppMsg] =
        throw new IllegalStateException("broken app subscription")
      override def pageSubscriptions(page: Page[Any]): Sub[IO, PageMsg] =
        throw new IllegalStateException("broken page subscription")

    assertEquals(
      subscriptionIds(app, model()),
      Set(
        "browser-connectivity",
        "busy-buttons",
        "field-refusals",
        "live-query-reads",
        "page-focus",
        "page-wake",
        "page-read-misses/0",
        "sync-identity"
      )
    )

  test("a failed subscription hook is evaluated again and recovers after a model update"):
    val app = new TestApp():
      override def appSubscriptions(appState: Int): Sub[IO, AppMsg] =
        if appState == 0 then throw new IllegalStateException("not ready")
        else super.appSubscriptions(appState)

    val before = model(appState = 0)
    assertEquals(
      subscriptionIds(app, before),
      Set(
        "browser-connectivity",
        "busy-buttons",
        "field-refusals",
        "live-query-reads",
        "page-focus",
        "page-wake",
        "page-read-misses/0",
        "sync-identity",
        "page/0/page-clock"
      )
    )

    val (after, _) = app.update(before)(Msg.App(AppMsg.Increment))
    assertEquals(after.appState, 1)
    assertEquals(
      subscriptionIds(app, after),
      Set(
        "browser-connectivity",
        "busy-buttons",
        "field-refusals",
        "live-query-reads",
        "page-focus",
        "page-wake",
        "page-read-misses/0",
        "sync-identity",
        "app/0/global-clock",
        "page/0/page-clock"
      )
    )

  test("page subscription identity changes on navigation while app identity remains stable"):
    val app = new TestApp()
    val before = subscriptionIds(app, model(pageEpoch = 3))
    val after = subscriptionIds(
      app,
      authedModel(Page.Profile(ProfileModel("overview"))).copy(
        pageEpoch = 4
      )
    )
    assert(before.contains("page/3/page-clock"), before)
    assert(after.contains("page/4/page-clock"), after)
    assertEquals(before.contains("app/0/global-clock"), true)
    assertEquals(after.contains("app/0/global-clock"), true)

  test("page subscriptions stop behind a 404 while app subscriptions continue"):
    val ids = subscriptionIds(new TestApp(), model(notFound = Some("/missing")))
    assert(ids.contains("app/0/global-clock"), ids)
    assert(!ids.exists(_.startsWith("page/")), ids)

  test("app and page subscriptions wait for the current view and locale"):
    val app = new TestApp()
    val loadingIds = subscriptionIds(app, model(hasConfirmedView = false))
    assert(!loadingIds.exists(_.startsWith("app/")), loadingIds)
    assert(!loadingIds.exists(_.startsWith("page/")), loadingIds)

    val unresolvedAuthedPage = model(
      page = Page.Profile(ProfileModel("overview")),
      hasConfirmedView = true
    )
    val unresolvedIds = subscriptionIds(app, unresolvedAuthedPage)
    assert(unresolvedIds.contains("app/0/global-clock"), unresolvedIds)
    assert(!unresolvedIds.exists(_.startsWith("page/")), unresolvedIds)

  test("app and page subscriptions remain active during a reconnect after the first snapshot"):
    val reconnecting = model().copy(link = opening(1, None))
    assertEquals(reconnecting.status, ServerLink.Status.Reconnecting)
    val ids = subscriptionIds(new TestApp(), reconnecting)
    assert(ids.contains("app/0/global-clock"), ids)
    assert(ids.contains("page/0/page-clock"), ids)
    assert(ids.exists(_.startsWith("server-link/")), ids)

  test("view hands a logged-in viewer to viewPublic as Viewer.LoggedIn"):
    val app = new TestApp()
    val shown = authedModel(Page.Home(HomeModel.init))
    val _ = render(app.view(shown))
    assertEquals(app.reached, List(Reached.ViewPublic(shown.page, Viewer.LoggedIn(ada))))

  test("view dispatches an authed page to viewAuthed with the verified user"):
    val app = new TestApp()
    val page = Page.Profile(ProfileModel("billing"))
    val out = render(app.view(authedModel(page)))
    assert(out.contains("billing"), out)
    assertEquals(app.reached, List(Reached.ViewAuthed(page, ada)))

  test("view renders the framework 404 instead of the page when a URL matched nothing"):
    val app = new TestApp()
    val out = render(app.view(model(notFound = Some("/nope"))))
    assert(out.contains("404"), out)
    assert(out.contains("/nope"), out)
    assertEquals(app.reached, Nil, "the page behind the 404 must not render")

  test("the framework 404 names the unmatched path decoded"):
    val out = render(new TestApp().view(model(notFound = Some("/servi%C3%A7oz"))))
    assert(out.contains("Nothing lives at /serviçoz"), out)

  test("view mounts the toaster at the declared side"):
    val bottomRight = render(new TestApp().view(model()))
    assert(bottomRight.contains("bottom-4 right-4 items-end"), bottomRight)
    val topLeft =
      render(new TestApp(toasterSide = ToasterSide.TopLeft).view(model()))
    assert(topLeft.contains("top-4 left-4 items-start"), topLeft)

  test("view keeps the page at one root child index whatever the shell overlays"):
    inertSocket()
      .map { socket =>
        val app = new TestApp()
        val connected =
          streaming(model(page = Page.Home(HomeModel("welcome", AddNoteCommand.form))), 1, socket)
        def rootSlots(current: Model[Page[Any], Int, Unit]): List[String] =
          app.view(current) match
            case Tag(_, _, children, _) =>
              children.map { child =>
                val rendered = child.render
                if rendered.contains("welcome") then "page"
                else if rendered.contains("""role="status"""") then "status"
                else if rendered.contains(t(FrameworkCopy.connecting)) then "connecting"
                else if rendered.contains(t(FrameworkCopy.offline)) then "offline"
                else if rendered.contains("boom") then "error"
                else if rendered == "<template></template>" then "empty"
                else "toaster"
              }
            case other => fail(s"expected a root element, got $other")

        assertEquals(
          List(
            connected,
            connected.copy(link = connected.link.copy(socket = Socket.Idle(socketAttempt(2)))),
            connected.copy(link =
              ServerLink.State(
                Socket.Idle(socketAttempt(2)),
                Reachability.Unreachable(ServerLink.Cause.BrowserOffline)
              )
            ),
            connected.copy(error = Some("boom"))
          ).map(rootSlots),
          List(
            List("empty", "status", "empty", "page", "toaster"),
            List("connecting", "status", "empty", "page", "toaster"),
            List("empty", "status", "offline", "page", "toaster"),
            List("empty", "status", "error", "page", "toaster")
          )
        )
      }
      .unsafeToFuture()

  test("a page message reaches updatePublic and the returned page becomes current"):
    val app = new TestApp()
    val before = model()
    val (next, _) = app.update(before)(Msg.Page(0, PageMsg.SetGreeting("bonjour")))
    assertEquals(greetingOf(next.page), "bonjour")
    assertEquals(
      app.reached,
      List(
        Reached.UpdatePublic(
          before.page,
          Viewer.Anonymous,
          PageMsg.SetGreeting("bonjour")
        )
      )
    )

  test("a page update preserves route identity fields around the replaced model"):
    val app = new TestApp()
    val before = model(page = Page.Room("room-7", "player-3", RoomModel("before")))
    val (next, _) = app.update(before)(Msg.Page(0, PageMsg.SetRoomLabel("after")))
    assertEquals(next.page, Page.Room("room-7", "player-3", RoomModel("after")))

  test("a page update preserves the current variant when variants share a model type"):
    val app = new TestApp()
    val before = model(page = Page.RoomPreview("room-7", RoomModel("before")))
    val (next, _) = app.update(before)(Msg.Page(0, PageMsg.SetRoomLabel("after")))
    assertEquals(next.page, Page.RoomPreview("room-7", RoomModel("after")))

  test("a page message on an authed page reaches updateAuthed with the verified user"):
    val app = new TestApp()
    val page = Page.Profile(ProfileModel("overview"))
    val (next, _) = app.update(authedModel(page))(Msg.Page(0, PageMsg.SetGreeting("billing")))
    assertEquals(next.page, Page.Profile(ProfileModel("billing")))
    assertEquals(
      app.reached,
      List(Reached.UpdateAuthed(page, ada, PageMsg.SetGreeting("billing")))
    )

  test("a command-producing page message waits for the first confirmed authorized view"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      for
        (booted, bootstrapMessages) <- browser.boot(app)
        (blocked, produced) <- browser.deliver(
          app,
          booted,
          List(Msg.Page(booted.pageEpoch, PageMsg.SubmitNote("ready")))
        )
        beforeRequests <- browser.commandRequests
        _ = assertEquals(beforeRequests, Nil)
        _ = assertEquals(blocked.sync.confirmed, None)
        _ = assertEquals(blocked.sync.requests.size, 0)
        _ = assert(!formOf(blocked.page).submitting)
        _ = assertEquals(app.reached, Nil)
        _ = assertEquals(produced, Nil)
        confirmed <- browser.deliverAll(app, blocked, bootstrapMessages)
        (dispatched, _) <- browser.deliver(
          app,
          confirmed,
          List(Msg.Page(confirmed.pageEpoch, PageMsg.SubmitNote("ready")))
        )
        afterRequests <- browser.commandRequests
      yield
        assertEquals(afterRequests, List(s"__marcel/commands/${AddNoteCommand.name.value}"))
        assertEquals(
          dispatched.sync.requests.values.map(_.preview.argsJson).toList,
          List(io.circe.Json.obj("body" -> io.circe.Json.fromString("ready")))
        )
        assert(formOf(dispatched.page).submitting)
        assertEquals(initPages(app), List(withoutPositions(confirmed.page)))
        assertEquals(
          app.reached.collect { case Reached.UpdatePublic(_, viewer, message) =>
            (viewer, message)
          },
          List((Viewer.Anonymous, PageMsg.SubmitNote("ready")))
        )

  test("a page message minted under a stale epoch never reaches the current page"):
    val app = new TestApp()
    val (next, _) = app.update(model(pageEpoch = 3))(Msg.Page(2, PageMsg.SetGreeting("stale")))
    assertEquals(greetingOf(next.page), "hello")
    assertEquals(app.reached, Nil)

  test("a page message is dropped while the framework 404 is showing"):
    val app = new TestApp()
    val (next, _) =
      app.update(model(notFound = Some("/nope")))(Msg.Page(0, PageMsg.SetGreeting("bonjour")))
    assertEquals(greetingOf(next.page), "hello")
    assertEquals(app.reached, Nil)

  test("an authed page with no resolved actor drops the message instead of guessing"):
    val app = new TestApp()
    val before = model(page = Page.Profile(ProfileModel("overview")), hasConfirmedView = true)
    val (next, _) = app.update(before)(Msg.Page(0, PageMsg.SetGreeting("billing")))
    assertEquals(next.page, Page.Profile(ProfileModel("overview")))
    assertEquals(app.reached, Nil)

  test("PageEffect.Error raises the shell's error banner"):
    val app = new TestApp()
    val (next, _) = app.update(model())(Msg.Page(0, PageMsg.RaiseError("could not save")))
    assertEquals(next.error, Some("could not save"))

  test("PageEffect.Run lifts its browser command into the current page epoch"):
    val app = new TestApp()
    val (unchanged, command) =
      app.update(model(pageEpoch = 6))(Msg.Page(6, PageMsg.LoadGreeting("loaded")))
    assertEquals(greetingOf(unchanged.page), "hello")
    command match
      case Cmd.Emit(Msg.Page(epoch, pageMessage)) =>
        assertEquals(epoch, 6)
        assertEquals(pageMessage, PageMsg.SetGreeting("loaded"))
      case other => fail(s"expected a page-scoped emitted message, got $other")

  test("PageEffect.Batch applies model transitions from left to right"):
    val app = new TestApp()
    val (errorThenNavigation, _) =
      app.update(model())(Msg.Page(0, PageMsg.BatchErrorThenNavigate))
    assertEquals(errorThenNavigation.error, None)
    assertEquals(errorThenNavigation.page, Page.RoomPreview("room-7", RoomModel("preview")))

    val (navigationThenError, _) =
      app.update(model())(Msg.Page(0, PageMsg.BatchNavigateThenError))
    assertEquals(navigationThenError.error, Some("kept after navigation"))
    assertEquals(navigationThenError.page, Page.RoomPreview("room-7", RoomModel("preview")))

  test("PageEffect.Batch initializes and pushes a repeated navigation target once"):
    val app = new TestApp()
    val (next, command) = app.update(model())(Msg.Page(0, PageMsg.BatchRepeatedNavigation))
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.RoomPreview("room-7", RoomModel("preview")))
        assertEquals(next.pageEpoch, 1)
        assertEquals(pushedUrls, List("./room-previews/room-7"))
        assertEquals(
          app.reached.collect { case entry: Reached.InitPage => entry },
          List(Reached.InitPage(Page.RoomPreview("room-7", RoomModel("preview"))))
        )
      }
      .unsafeToFuture()

  test("a nested PageEffect.Batch carries repeated navigation state"):
    val app = new TestApp()
    val (next, command) =
      app.update(model())(Msg.Page(0, PageMsg.NestedBatchRepeatedNavigation))
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.RoomPreview("room-7", RoomModel("preview")))
        assertEquals(next.pageEpoch, 1)
        assertEquals(pushedUrls, List("./room-previews/room-7"))
        assertEquals(
          app.reached.collect { case entry: Reached.InitPage => entry },
          List(Reached.InitPage(Page.RoomPreview("room-7", RoomModel("preview"))))
        )
      }
      .unsafeToFuture()

  test("a save the browser would refuse goes to the server when its form showed older rows"):
    def submitted(openedAt: String): Model[Page[Any], Int, Unit] =
      val page = withForm(Page.Home(HomeModel.init))(
        _.setDraft("body", "taken").shownAt(EventId(openedAt))
      )
      new TestApp().update(model(page = page))(Msg.Page(0, PageMsg.SubmitDraft))._1
    val (latest, older) = (submitted(""), submitted("older"))
    assertEquals(latest.sync.requests.size, 0)
    assertEquals(formOf(latest.page).formErrors.map(_.code.value), List("TAKEN"))
    assertEquals(older.sync.requests.size, 1)
    assert(formOf(older.page).submitting)

  test("commands and queries are sent while reconnecting and refused once unreachable"):
    val app = new TestApp()
    val reconnecting = model().copy(link = opening(1, None))
    assertEquals(reconnecting.status, ServerLink.Status.Reconnecting)
    val sent = app.update(reconnecting)(Msg.Page(0, PageMsg.SubmitNote("milk")))._1
    assertEquals(sent.sync.requests.size, 1)
    assertEquals(formOf(sent.page).formErrors, Nil)
    val refused = app.update(unreachable(reconnecting))(Msg.Page(0, PageMsg.SubmitNote("milk")))._1
    assertEquals(refused.sync.requests.size, 0)
    assertEquals(
      formOf(refused.page).formErrors.map(error => t(error.message)),
      List(t(FrameworkCopy.serverUnavailableActionNotSent))
    )
    val (queried, query) = app.update(reconnecting)(Msg.Page(0, PageMsg.FindNotes))
    val (unanswered, _) = app.update(unreachable(reconnecting))(Msg.Page(0, PageMsg.FindNotes))
    assertEquals(
      findOf(unanswered.page).lastError,
      Some(t(FrameworkCopy.serverUnavailableActionNotSent))
    )
    val offline = reconnecting.copy(link =
      ServerLink.State(
        Socket.Idle(socketAttempt(1)),
        Reachability.Unreachable(ServerLink.Cause.BrowserOffline)
      )
    )
    assertEquals(
      findOf(app.update(offline)(Msg.Page(0, PageMsg.FindNotes))._1.page).lastError,
      Some(t(FrameworkCopy.offlineActionNotSent))
    )
    BootBrowser.run(None): browser =>
      for
        produced <- browser.execute(query)
        answered <- browser.deliverAll(app, queried, produced)
        requests <- browser.queryRequests
      yield
        assertEquals(requests, List(s"__marcel/queries/${FindNotesQuery.name.value}"))
        assertEquals(findOf(answered.page).resultFor(FindNotes("milk")), Some(FoundNotes(2)))

  test("a tab whose sockets never open loads and refreshes its data over HTTP"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      browser.failNextSnapshots(1)
      for
        failed <- browser.bootSynced(app)
        refusal: ShellMsg = Msg.Session(
          failed.sync.session,
          Msg.Link(ServerLink.SocketEvent.Closed(failed.socketAttempt))
        )
        loaded <- browser.deliverAll(app, failed, List(refusal))
        stranded = loaded.copy(link =
          ServerLink.State(
            Socket.BackingOff(loaded.socketAttempt.next, 2, Instant.EPOCH, BackoffReason.Failed),
            Reachability.Unreachable(ServerLink.Cause.ServerUnreachable)
          )
        )
        retry = ServerLink.Timer(
          ServerLink.Purpose.Retry(loaded.socketAttempt.next),
          Instant.EPOCH
        )
        refreshed <- browser.deliverAll(app, stranded, List(Msg.Link(ServerLink.TimerFired(retry))))
        requests <- browser.dbRequests
      yield
        assertEquals(failed.status, ServerLink.Status.Loading)
        assertEquals(loaded.status, ServerLink.Status.Reconnecting)
        assertEquals(
          stranded.status,
          ServerLink.Status.Unreachable(ServerLink.Cause.ServerUnreachable)
        )
        assertEquals(refreshed.status, ServerLink.Status.Reconnecting)
        assertEquals(refreshed.link.reachability, Reachability.Reached)
        assertEquals(requests, 3)

  test("a snapshot the app refuses while reloading ends the outage"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      browser.failNextSnapshots(1)
      for
        failed <- browser.bootSynced(app)
        refusal: ShellMsg = Msg.Session(
          failed.sync.session,
          Msg.Link(ServerLink.SocketEvent.Closed(failed.socketAttempt))
        )
        loaded <- browser.deliverAll(app, failed, List(refusal))
        stranded = loaded.copy(link =
          ServerLink.State(
            Socket.BackingOff(loaded.socketAttempt.next, 2, Instant.EPOCH, BackoffReason.Failed),
            Reachability.Unreachable(ServerLink.Cause.ServerUnreachable)
          )
        )
        retry = ServerLink.Timer(
          ServerLink.Purpose.Retry(loaded.socketAttempt.next),
          Instant.EPOCH
        )
        _ = browser.answerNextWith("__marcel/db?sync=2", 503, ReloadingBody)
        refused <- browser.deliverAll(app, stranded, List(Msg.Link(ServerLink.TimerFired(retry))))
      yield assertEquals(refused.link.reachability, Reachability.Reached)

  test("a query that fails at the gateway resolves silently once the server answers"):
    val app = new TestApp()
    val (queried, query) = app.update(model())(Msg.Page(0, PageMsg.FindNotes))
    BootBrowser.run(None): browser =>
      browser.answerNextWith("__marcel/queries/", 502, "")
      for
        produced <- browser.execute(query)
        answered <- browser.deliverAll(app, queried, produced)
        requests <- browser.queryRequests
      yield
        assertEquals(requests.size, 2)
        assertEquals(produced.size, 1)
        assertEquals(findOf(answered.page).resultFor(FindNotes("milk")), Some(FoundNotes(2)))
        assertEquals(findOf(answered.page).lastError, None)
        assertEquals(answered.error, None)
        assertEquals(answered.link.reachability, Reachability.Reached)

  test("a query the app refuses while reloading resolves silently once the app answers"):
    val app = new TestApp()
    val (queried, query) = app.update(model())(Msg.Page(0, PageMsg.FindNotes))
    BootBrowser.run(None): browser =>
      browser.answerNextWith("__marcel/queries/", 503, ReloadingBody)
      for
        produced <- browser.execute(query)
        answered <- browser.deliverAll(app, queried, produced)
        requests <- browser.queryRequests
      yield
        assertEquals(requests.size, 2)
        assertEquals(produced.size, 1)
        assertEquals(findOf(answered.page).resultFor(FindNotes("milk")), Some(FoundNotes(2)))
        assertEquals(findOf(answered.page).lastError, None)
        assertEquals(answered.error, None)
        assertEquals(answered.link.reachability, Reachability.Reached)

  test("a final write refusal shows the query failure without starting an outage"):
    val app = new TestApp()
    val (queried, _) = app.update(model())(Msg.Page(0, PageMsg.FindNotes))
    val reqId = findOf(queried.page).lastReqId.get.value
    val (answered, _) =
      app.update(queried)(Msg.QueryFailed(0, reqId, ServerLink.Evidence.HttpReached, "RELOADING"))
    assertEquals(answered.link.reachability, Reachability.Reached)
    assertEquals(findOf(answered.page).lastError, Some(t(FrameworkCopy.queryTransportFailed)))

  test("a superseded query's final write refusal ends an outage"):
    val app = new TestApp()
    val (first, _) = app.update(model())(Msg.Page(0, PageMsg.FindNotes))
    val staleReqId = findOf(first.page).lastReqId.get.value
    val (rerun, _) = app.update(first)(Msg.Page(0, PageMsg.FindNotes))
    val inOutage =
      rerun.copy(link = rerun.link.copy(reachability = Reachability.Outage(Instant.EPOCH)))
    val (next, _) = app.update(inOutage)(
      Msg.QueryFailed(0, staleReqId, ServerLink.Evidence.HttpReached, "RELOADING")
    )
    assertEquals(next.link.reachability, Reachability.Reached)
    assert(findOf(next.page).isLoading)
    assertEquals(findOf(next.page).lastError, None)

  test("the server writes what the first synchronized view draws"):
    val rows =
      DefaultsApp.readPolicy.viewerRows(None, TypedDb.detached[Any](Map.empty), Map.empty)
    val written = DefaultsApp.publicPageHtml("/", rows.settled, _ => None, I18n.current)
    inertSocket()
      .map { socket =>
        val synchronizedModel = streaming(model(), 1, socket).copy(appState = ())
        DefaultsApp.view(synchronizedModel) match
          case drawn: Tag[?] => assertEquals(written, Some(ServerHtml.page(drawn)))
          case other => fail(s"expected the shell, got $other")
      }
      .unsafeToFuture()

  test("the unreachable banner renders in flow before the page with a cause-specific message"):
    val app = new TestApp()
    val current = model(page = Page.Home(HomeModel("welcome", AddNoteCommand.form)))
    val offline = current.copy(link =
      current.link.copy(
        reachability = Reachability.Unreachable(ServerLink.Cause.BrowserOffline)
      )
    )

    List(
      (unreachable(current), FrameworkCopy.serverUnavailable, FrameworkCopy.offline),
      (offline, FrameworkCopy.offline, FrameworkCopy.serverUnavailable)
    ).foreach { (outage, message, otherMessage) =>
      app.view(outage) match
        case root @ Tag(_, _, _ :: _ :: (banner @ Tag(_, attributes, _, _)) :: page :: _, _) =>
          assertEquals(banner.children, List(text(t(message))))
          assert(!attributes.contains(Attribute("aria-hidden", "true")))
          assert(clue(page.render).contains("welcome"))
          assert(!clue(root.render).contains(t(otherMessage)))
          val positioning = attributes
            .collectFirst { case Attribute("class", value) => value.split(' ').toSet }
            .getOrElse(Set.empty)
            .intersect(Set("absolute", "fixed", "sticky"))
          assertEquals(positioning, Set.empty[String])
        case other => fail(s"expected a notice before the page, got $other")
    }

  test("socket frames drive the heartbeat timers the shell subscribes to"):
    inertSocket()
      .map { socket =>
        val app = new TestApp()
        val awaiting = model().copy(link = open(4, socket, Heartbeat.AwaitingPong(Instant.EPOCH)))
        assert(
          subscriptionIds(app, awaiting).contains(s"server-link/${pongDeadline(4)}"),
          subscriptionIds(app, awaiting)
        )
        val (answered, _) =
          app.update(awaiting)(Msg.WsMessage(socketAttempt(4), SyncServerFrame.Pong))
        answered.link.socket match
          case Socket.Open(_, `socket`, Heartbeat.Answered(at)) =>
            val ping = ServerLink.Timer(
              ServerLink.Purpose.Ping(socketAttempt(4)),
              at.plusSeconds(10)
            )
            assert(subscriptionIds(app, answered).contains(s"server-link/$ping"))
          case other => fail(s"expected an answered open socket, got $other")
      }
      .unsafeToFuture()

  test("a socket stuck opening past its deadline is replaced"):
    val app = new TestApp()
    val stuck = model().copy(link = opening(5, None))
    val deadline = ServerLink.Timer(
      ServerLink.Purpose.ConnectDeadline(socketAttempt(5)),
      Instant.EPOCH.plusSeconds(35)
    )
    val (restarted, _) = withNetworkWindow:
      app.update(stuck)(Msg.Link(ServerLink.TimerFired(deadline)))
    assertEquals(restarted.socketAttempt, socketAttempt(6))
    assertEquals(restarted.ws, None)

  test("heartbeat timeout degrades to HTTP recovery without blanking the page"):
    inertSocket()
      .map { socket =>
        val app = new TestApp()
        val waiting = model(hasConfirmedView = true).copy(
          link = open(5, socket, Heartbeat.AwaitingPong(Instant.EPOCH))
        )
        val (timedOut, _) = withNetworkWindow:
          app.update(waiting)(Msg.Link(ServerLink.TimerFired(pongDeadline(5))))
        assert(!timedOut.wsReady)
        assertEquals(timedOut.status, ServerLink.Status.Reconnecting)
        assert(timedOut.hasConfirmedView)
        assertEquals(timedOut.page, waiting.page)
        assertEquals(
          timedOut.sync.phase,
          ClientSync.Phase.Recovering(
            ClientSync.Generation(1),
            ClientSync.RecoveryChannel.Http,
            Vector.empty,
            ClientSync
              .RecoveryRequest(Set.empty, Set(ClientSync.RuntimeIncarnation("shell")), Set.empty)
          )
        )

        val (httpRecovered, _) = receiveSnapshot(app, timedOut)
        assertEquals(httpRecovered.link.reachability, Reachability.Reached)
        assertEquals(httpRecovered.status.refusal, None)
      }
      .unsafeToFuture()

  test("a superseded socket attempt cannot replace the current attempt"):
    (inertSocket(), inertSocket()).tupled
      .map { (staleSocket, currentSocket) =>
        val app = new TestApp()
        val current = model().copy(link = opening(2, None))

        val (afterStale, _) = app.update(current)(
          Msg.Link(ServerLink.SocketEvent.Allocated(socketAttempt(1), staleSocket))
        )
        val (afterCurrent, _) = app.update(afterStale)(
          Msg.Link(ServerLink.SocketEvent.Allocated(socketAttempt(2), currentSocket))
        )

        assertEquals(afterStale, current)
        assertEquals(afterCurrent.link, opening(2, Some(currentSocket)))
      }
      .unsafeToFuture()

  test("PageEffect.Navigate enters the target page, bumps the epoch, and runs its initPage"):
    val app = new TestApp()
    val before =
      model(actor = Some(ada), pageEpoch = 4)
    val (next, _) = app.update(before)(Msg.Page(4, PageMsg.GoToProfile))
    assertEquals(next.page, Page.Profile(ProfileModel("overview")))
    assertEquals(next.pageEpoch, 5, "the epoch bump is what strands in-flight Cmds of the old page")
    assertEquals(
      app.reached.collect { case entry: Reached.InitPage => entry },
      List(Reached.InitPage(Page.Profile(ProfileModel("overview"))))
    )

  test("opening a public page shows its title in the tab, and leaving it shows the app's"):
    val app = new TestApp():
      override def publicPages: PublicPages = PublicPages(
        DescribedPage("/rooms" / arg[String] / arg[String])((room, player) =>
          PageInfo(s"$room for $player", "A room")
        )
      )
    val home = model(actor = Some(ada))
      .copy(tabTitle = Some(TabTitle("App", "App", TitleOrigin.Served("/"))))
    val (room, opened) = app.update(home)(Msg.Page(0, PageMsg.GoToRoom))
    val (_, left) = app.update(room.copy(page = home.page))(
      Msg.Page(room.pageEpoch, PageMsg.SetGreeting("hi"))
    )
    val (_, stayed) = app.update(home)(Msg.Page(0, PageMsg.SetGreeting("hi")))

    List(opened, left, stayed)
      .traverse(executeWithBrowserNavigation("/", _).map(_.documentTitle))
      .map(titles => assertEquals(titles, List(Some("room-9 for player-2"), Some("App"), None)))
      .unsafeToFuture()

  test("NativePage navigation loads the framework page from a root-hosted app"):
    val app = new TestApp()
    val before = model()
    val (next, command) = app.update(before)(Msg.Page(0, PageMsg.GoToPeople))

    executeWithBrowserNavigation("/", command)
      .map { navigation =>
        assertEquals(next, before)
        assertEquals(navigation.pushedUrls, Nil)
        assertEquals(navigation.assignedUrls, List("/auth/people"))
      }
      .unsafeToFuture()

  test("an external URL navigation loads it in this tab without an app history push"):
    val app = new TestApp()
    val before = model()
    val (next, command) = app.update(before)(Msg.Page(0, PageMsg.GoToCheckout))

    executeWithBrowserNavigation("/apps/app-123/", command)
      .map { navigation =>
        assertEquals(next, before)
        assertEquals(navigation.pushedUrls, Nil)
        assertEquals(navigation.assignedUrls, List("https://checkout.example.com/session/42"))
      }
      .unsafeToFuture()

  test("a stored file navigation loads it below a fleet app's path without a history push"):
    val app = new TestApp()
    val before = model()
    val (next, command) = app.update(before)(Msg.Page(0, PageMsg.OpenReport))

    executeWithBrowserNavigation("/apps/app-123/", command)
      .map { navigation =>
        assertEquals(next, before)
        assertEquals(navigation.pushedUrls, Nil)
        assertEquals(
          navigation.assignedUrls,
          List("/apps/app-123/__marcel/files/content/reports/march.pdf")
        )
      }
      .unsafeToFuture()

  test("NativePage navigation keeps a fleet app's path prefix"):
    val app = new TestApp()
    val (next, command) = app.update(model())(Msg.Page(0, PageMsg.GoToPeople))

    executeWithBrowserNavigation("/apps/app-123/", command)
      .map { navigation =>
        assertEquals(withoutPositions(next.page), Page.Home(HomeModel.init))
        assertEquals(navigation.pushedUrls, Nil)
        assertEquals(navigation.assignedUrls, List("/apps/app-123/auth/people"))
      }
      .unsafeToFuture()

  test("NativePage navigation suppresses a batched app history push"):
    val app = new TestApp()
    val (next, command) =
      app.update(model())(Msg.Page(0, PageMsg.BatchNavigateThenPeople))

    executeWithBrowserNavigation("/apps/app-123/", command)
      .map { navigation =>
        assertEquals(next.page, Page.RoomPreview("room-7", RoomModel("preview")))
        assertEquals(navigation.pushedUrls, Nil)
        assertEquals(navigation.assignedUrls, List("/apps/app-123/auth/people"))
      }
      .unsafeToFuture()

  test("the router loads an intercepted download in place of the pushed entry"):
    val app = new TestApp()
    val path = "/apps/app-123/__marcel/files/content/report.pdf"
    val command = app.update(model())(routeAt(app, path, "/apps/app-123/"))._2

    executeWithBrowserNavigation("/apps/app-123/", command)
      .map: navigation =>
        assertEquals(navigation.pushedUrls, Nil)
        assertEquals(navigation.assignedUrls, Nil)
        assertEquals(navigation.replacedUrls, List(s"https://app.test$path"))
      .unsafeToFuture()

  test("the router loads a path the app server answers as its own document"):
    val app = new TestApp()

    assertEquals(
      routeAt(app, "/apps/app-123/auth/login", "/apps/app-123/"),
      Msg.ReplaceDocument("https://app.test/apps/app-123/auth/login")
    )

  test("the router loads a path whose encoded first segment the app server owns"):
    val app = new TestApp()

    assertEquals(
      routeAt(app, "/apps/app-123/%5F_marcel/db", "/apps/app-123/"),
      Msg.ReplaceDocument("https://app.test/apps/app-123/%5F_marcel/db")
    )

  test("the router loads a static page as a document"):
    val app = new TestApp():
      override def publicPages: PublicPages =
        PublicPages(StaticPage("/")(PageInfo("Home", "")), StaticPage("/terms")(PageInfo("T", "")))
    assertEquals(
      List("", "terms").map(path => routeAt(app, s"/apps/app-123/$path", "/apps/app-123/")),
      List("", "terms").map(path => Msg.ReplaceDocument(s"https://app.test/apps/app-123/$path"))
    )
    assertEquals(
      routeAt(app, "/apps/app-123/orders", "/apps/app-123/"),
      Msg.RouteChanged("orders")
    )

  test("the router loads a same-origin path outside the app base as a document"):
    val app = new TestApp()

    assertEquals(
      routeAt(app, "/apps/other-app/orders/1", "/apps/app-123/"),
      Msg.ReplaceDocument("https://app.test/apps/other-app/orders/1")
    )

  test("the router opens the page at the document path below the app base"):
    val app = new TestApp()

    assertEquals(
      routeAt(app, "/apps/app-123/room-previews/room-9", "/apps/app-123/"),
      Msg.RouteChanged("room-previews/room-9")
    )
    assertEquals(routeAt(app, "/apps/app-123/", "/apps/app-123/"), Msg.RouteChanged(""))
    assertEquals(
      routeAt(app, "/apps/app-123/admin/stats", "/apps/app-123/"),
      Msg.RouteChanged("admin/stats")
    )

  test("PageEffect.Navigate to an authed page while anonymous never enters it"):
    // The shell bounces to login instead; entering would render authed content for a viewer the
    // server never verified.
    val app = new TestApp()
    val (next, _) = app.update(model(pageEpoch = 4))(Msg.Page(4, PageMsg.GoToProfile))
    assertEquals(withoutPositions(next.page), Page.Home(HomeModel.init))
    assertEquals(next.pageEpoch, 4)
    assertEquals(next.actor, None)
    assertEquals(
      app.reached.collect { case entry: Reached.InitPage => entry },
      Nil,
      "a page that was never entered must not run its init"
    )

  test("PageEffect.Navigate to an authed page while anonymous signs in toward that page"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      browser.servedUnder("/apps/app-123/")
      browser.openedAt("/apps/app-123/")
      for
        (booted, messages) <- browser.boot(app)
        resolved <- browser.deliverAll(app, booted, messages)
        _ <- browser.deliver(app, resolved, List(Msg.Page(resolved.pageEpoch, PageMsg.GoToProfile)))
      yield assertEquals(browser.href, "http://app.test/apps/app-123/auth/login?next=.%2Fprofile")

  test("PageEffect.Toast appends the toast the page asked for"):
    val app = new TestApp()
    val (next, _) = app.update(model())(Msg.Page(0, PageMsg.Celebrate))
    assertEquals(next.toasts.map(_.title), List("Saved"))

  test("PageEffect.SetPresence stores the secret so every reconnect re-announces it"):
    val app = new TestApp()
    val (next, _) = app.update(model())(Msg.Page(0, PageMsg.BindPresence("secret-abc")))
    assertEquals(next.presenceSecret, Some("secret-abc"))

  test("a confirmed command unlocks the originating form inside the page model"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    assert(form.submitting)
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val (next, _) =
      complete(app, before, reqId.value, DbPatch.empty(EventId("")))
    assert(!formOf(next.page).submitting)
    assert(formOf(next.page).confirmed, "the success flag views render on")
    assertEquals(next.error, None)

  test("a rejected command lands the server's field errors on the originating form"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val errors = List(
      OperationError.Field("body", "TOO_LONG", TestMessages.text("Note is too long"))
    )
    val (next, _) =
      app.update(withPending(before, reqId.value))(commandRejected(reqId.value, errors))
    assertEquals(formOf(next.page).errorsOf("body").map(_.code.value), List("TOO_LONG"))
    assertEquals(next.error, None, "a handle owned the request, so no global banner")

  test("an edit conflict's notice lasts until its form saves, drops the edit or leaves the page"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val changed = TestMessages.text("Someone else changed this note.")
    val errors = List("title", "body").map(field =>
      OperationError.Conflict(Some(field), FrameworkErrors.EditConflict, changed)
    )
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val (conflicted, _) =
      app.update(withPending(before, reqId.value))(commandRejected(reqId.value, errors))
    assertEquals(conflicted.toasts.map(_.title), List("Someone else changed this note."))
    val refused = formOf(conflicted.page)
    val readForm: CommandFormHandle[Any, Unit, AddNote] = refused.copy(editConflict =
      refused.editConflict.map(conflict => conflict.copy(refusedAt = Instant.EPOCH))
    )
    val read = conflicted.copy(page = Page.Home(HomeModel("hello", readForm)))
    val (saving, _) = app.update(read)(
      Msg.Page(conflicted.pageEpoch, PageMsg.SubmitNote("again"))
    )
    assertEquals(saving.toasts, Nil)
    val (dropped, _) = app.update(conflicted)(
      Msg.Page(conflicted.pageEpoch, PageMsg.ReplaceNoteDraft("theirs"))
    )
    assertEquals(dropped.toasts, Nil)
    val (moved, _) = app.update(conflicted)(Msg.RouteChanged("about"))
    assertEquals(moved.toasts, Nil)
    val (unrelated, effect) = app.update(conflicted)(
      Msg.Page(conflicted.pageEpoch, PageMsg.RunRowAction("water the plants"))
    )
    assertNotEquals(effect, Cmd.None)
    assertEquals(unrelated.toasts, conflicted.toasts)

  private val endOfPage = "End of the page."

  private final class NoteApp(draw: HomeModel => Html[PageMsg]) extends TestApp:
    override def viewPublic[M](
        page: Page[M] & PublicPage,
        appState: Int,
        db: TypedDb[Any],
        viewer: Viewer,
        authContext: Unit
    ): Html[PageMsg] =
      page match
        case Page.Home(home) => Html.div()(draw(home), Html.p(endOfPage))
        case other => fail(s"expected Page.Home, got $other")

  private final case class TimesShown(inPage: Int, inToasts: Int)

  private def timesShown(app: NoteApp, shown: ShellModel): TimesShown =
    val html = render(app.view(shown))
    val (page, toasts) = html.splitAt(html.indexOf(endOfPage))
    def timesIn(part: String): Int = part.split("Someone else changed this note.", -1).length - 1
    TimesShown(timesIn(page), timesIn(toasts))

  private def refusedOverConflict(app: NoteApp, home: HomeModel, reqId: ClientReqId): ShellModel =
    val conflict = OperationError.Conflict(
      Some("body"),
      FrameworkErrors.EditConflict,
      TestMessages.text("Someone else changed this note.")
    )
    app
      .update(withPending(model(page = Page.Home(home)), reqId.value))(
        commandRejected(reqId.value, List(conflict))
      )
      ._1

  private def formMessages(home: HomeModel): Html[PageMsg] =
    Html.p(home.add.formErrors.map(error => t(error.message)).mkString)

  List[(String, HomeModel => Html[PageMsg], TimesShown)](
    ("draws FormUi.formErrors", home => FormUi.formErrors(home.add), TimesShown(1, 0)),
    (
      "draws the conflict's message",
      home => Html.p(home.add.conflictMessage.fold("")(t(_))),
      TimesShown(1, 0)
    ),
    (
      "only asks whether the form has errors",
      home => Html.p(if home.add.formErrors.nonEmpty then "Check the form." else ""),
      TimesShown(0, 1)
    ),
    ("draws form.formErrors by hand", formMessages, TimesShown(1, 1)),
    ("draws none of it", _ => Html.empty, TimesShown(0, 1))
  ).foreach { (what, draw, expected) =>
    test(s"where an edit conflict shows when the page $what"):
      val app = NoteApp(draw)
      val (form, reqId) = submittedForm
      val conflicted = refusedOverConflict(app, HomeModel("hello", form), reqId)
      assert(formOf(conflicted.page).conflictMessage.isDefined, "read before the page is drawn")
      assertEquals(timesShown(app, conflicted), expected)
  }

  test("an edit conflict's notice returns when the page stops drawing the form"):
    var isFormOpen = true
    val app = NoteApp(home => if isFormOpen then FormUi.formErrors(home.add) else Html.empty)
    val (form, reqId) = submittedForm
    val conflicted = refusedOverConflict(app, HomeModel("hello", form), reqId)
    assertEquals(timesShown(app, conflicted), TimesShown(1, 0))
    isFormOpen = false
    assertEquals(timesShown(app, conflicted), TimesShown(0, 1))

  test("an action whose error the page draws shows an edit conflict once"):
    val app = NoteApp(home => Html.p(home.rowAction.lastError.getOrElse("")))
    val rowAction: ActionHandle[Any, Unit, AddNote] = AddNoteCommand.action
    val (action, _) = rowAction.run(AddNote("mine"), None, TypedDb.detached(Map.empty), ())
    val home = HomeModel("hello", AddNoteCommand.form, rowAction = action)
    val conflicted = refusedOverConflict(app, home, action.lastReqId.get)
    assertEquals(timesShown(app, conflicted), TimesShown(1, 0))

  private val outdatedPage =
    OperationError.Form(FrameworkErrors.OutdatedPage, Message(FrameworkCopy.pageOutdated))
  private val askToReload = "This page was updated. Reload to continue."
  private val couldNotSave = "This could not be saved. Try again later."

  test("a form sent by an outdated page asks to reload and keeps what the person typed"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val (refused, _) = app.update(withPending(before, reqId.value))(
      commandRejected(reqId.value, List(outdatedPage))
    )
    assertEquals(refused.toasts.map(_.title), List(askToReload))
    assertEquals(formOf(refused.page).valueOf("body"), "buy milk")
    val (sending, _) =
      app.update(refused)(Msg.Page(refused.pageEpoch, PageMsg.SubmitNote("again")))
    assertEquals(sending.toasts, Nil)

  List(
    outdatedPage -> askToReload,
    OperationError.Defect(DefectCode.InvalidArgs, None) -> couldNotSave
  ).foreach { (error, notice) =>
    test(s"a button whose command is refused with ${OperationError.code(error)} says so"):
      val app = new TestApp()
      val rowAction: ActionHandle[Any, Unit, AddNote] = AddNoteCommand.action
      val (action, _) = rowAction.run(AddNote("mine"), None, TypedDb.detached(Map.empty), ())
      val reqId = action.lastReqId.get
      val before =
        model(page = Page.Home(HomeModel("hello", AddNoteCommand.form, rowAction = action)))
      val (refused, _) = app.update(withPending(before, reqId.value))(
        commandRejected(reqId.value, List(error))
      )
      assertEquals(refused.toasts.map(_.title), List(notice))
  }

  private def unshownFieldsAfter(
      app: TestApp,
      refused: ShellModel
  ): List[FieldRefusals.UnshownFields] =
    var reported = List.empty[FieldRefusals.UnshownFields]
    val deliver: List[FieldRefusals.UnshownFields] => Unit = unshown => reported ++= unshown
    FieldRefusals.listen(deliver)
    try
      val _ = app.view(refused)
      val _ = app.view(refused)
    finally FieldRefusals.unlisten(deliver)
    reported

  test("a refusal for a field the page does not show says that it could not save, once"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val hidden = OperationError.Field("personId", "INVALID", TestMessages.text("Invalid value"))
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val (refused, _) =
      app.update(withPending(before, reqId.value))(commandRejected(reqId.value, List(hidden)))
    assertEquals((refused.toasts, refused.error), (Nil, None))
    val unshown = unshownFieldsAfter(app, refused)
    assertEquals(
      unshown.map(found => (found.refusal.command, found.fields, found.isNoneShown)),
      List((AddNoteCommand.name, Set("personId"), true))
    )
    val (noticed, _) = app.update(refused)(Msg.FieldErrorsUnshown(unshown))
    assertEquals(noticed.toasts.map(_.title), List(couldNotSave))
    val later = unshown.map(_.copy(isFirstDrawing = false))
    assertEquals(app.update(refused)(Msg.FieldErrorsUnshown(later))._1.toasts, Nil)

  test("a message the command chose for a field the page does not show is still reported"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val blocked = OperationError.Form("NOTE_BLOCKED", TestMessages.text("Too long for today."))
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val (refused, _) =
      app.update(withPending(before, reqId.value))(commandRejected(reqId.value, List(blocked)))
    val unshown = unshownFieldsAfter(app, refused)
    val (settled, reports) =
      consoleErrorsOf(app.update(refused)(Msg.FieldErrorsUnshown(unshown))._1)
    assertEquals(settled.toasts, Nil)
    val general = formOf(settled.page).formErrors.map(error => t(error.message): String)
    assertEquals(general, List("Too long for today."))
    assertEquals(
      reports.map(_.trim),
      List(
        s"[marcel] command ${AddNoteCommand.name.value} was refused for fields the page does not " +
          "show: body"
      )
    )

  private def consoleErrorsOf[A](body: => A): (A, List[String]) =
    val console = js.Dynamic.global.console
    val original = console.error
    var written = List.empty[String]
    console.error = ((line: String) => written = written :+ line): js.Function1[String, Unit]
    try
      val result = body
      (result, written)
    finally console.error = original

  test("an outdated page refused for a field it does not show asks to reload"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val hidden = OperationError.Field("personId", "REQUIRED", TestMessages.text("Required"))
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val (refused, _) = app.update(withPending(before, reqId.value))(
      commandRejected(reqId.value, List(hidden), isOutdatedPage = true)
    )
    val (noticed, _) = app.update(refused)(Msg.FieldErrorsUnshown(unshownFieldsAfter(app, refused)))
    assertEquals(noticed.toasts.map(_.title), List(askToReload))

  List(true -> askToReload, false -> couldNotSave).foreach { (isOutdatedPage, notice) =>
    test(s"a button refused for a field says: $notice"):
      val app = new TestApp()
      val rowAction: ActionHandle[Any, Unit, AddNote] = AddNoteCommand.action
      val (action, _) = rowAction.run(AddNote("mine"), None, TypedDb.detached(Map.empty), ())
      val reqId = action.lastReqId.get
      val before =
        model(page = Page.Home(HomeModel("hello", AddNoteCommand.form, rowAction = action)))
      val tooLong = OperationError.Field("body", "TOO_LONG", TestMessages.text("Note is too long"))
      val (refused, _) = app.update(withPending(before, reqId.value))(
        commandRejected(reqId.value, List(tooLong), isOutdatedPage)
      )
      val (noticed, _) =
        app.update(refused)(Msg.FieldErrorsUnshown(unshownFieldsAfter(app, refused)))
      assertEquals(noticed.toasts.map(_.title), List(notice))
  }

  test("the request to reload stays when a field refused with it is not shown"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val hidden = OperationError.Field("personId", "INVALID", TestMessages.text("Invalid value"))
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val (refused, _) = app.update(withPending(before, reqId.value))(
      commandRejected(reqId.value, List(outdatedPage, hidden))
    )
    val unshown = unshownFieldsAfter(app, refused)
    assertEquals(unshown.map(_.fields), List(Set("personId")))
    val (noticed, _) = app.update(refused)(Msg.FieldErrorsUnshown(unshown))
    assertEquals(noticed.toasts.map(_.title), List(askToReload))

  test("a query that fails says nothing about saving"):
    val app = new TestApp()
    val (find, _) = unrunNotesQuery.run(FindNotes("milk"), None, TypedDb.detached(Map.empty), ())
    val before = model(page = Page.Home(HomeModel("hello", AddNoteCommand.form, find = find)))
    val threw = OperationError.Defect(DefectCode.QueryThrew, None)
    val (failed, _) =
      app.update(before)(Msg.QueryRejected(find.lastReqId.get.value, List(threw)))
    assertEquals(failed.toasts, Nil)
    assertEquals(findOf(failed.page).lastError, Some(t(OperationError.message(threw))))

  test("a refusal of an outdated page for a field it shows needs no other notice"):
    val app = new TestApp():
      override def viewPublic[M](
          page: Page[M] & PublicPage,
          appState: Int,
          db: TypedDb[Any],
          viewer: Viewer,
          authContext: Unit
      ): Html[PageMsg] =
        Html.div()(Html.text(formOf(page).errorsOf("body").mkString))
    val (form, reqId) = submittedForm
    val shown = OperationError.Field("body", "TOO_LONG", TestMessages.text("Note is too long"))
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val (refused, _) = app.update(withPending(before, reqId.value))(
      commandRejected(reqId.value, List(shown), isOutdatedPage = true)
    )
    assertEquals(unshownFieldsAfter(app, refused), Nil)

  test("an action refused as an edit conflict keeps its notice until it runs again"):
    val app = new TestApp()
    val rowAction: ActionHandle[Any, Unit, AddNote] = AddNoteCommand.action
    val (action, _) = rowAction.run(AddNote("mine"), None, TypedDb.detached(Map.empty), ())
    val reqId = action.lastReqId.get
    val errors = List(
      OperationError.Conflict(
        Some("body"),
        FrameworkErrors.EditConflict,
        TestMessages.text("Someone else changed this note.")
      )
    )
    val before =
      model(page = Page.Home(HomeModel("hello", AddNoteCommand.form, rowAction = action)))
    val (conflicted, _) =
      app.update(withPending(before, reqId.value))(commandRejected(reqId.value, errors))
    assertEquals(conflicted.toasts.map(_.title), List("Someone else changed this note."))
    val (kept, _) = app.update(conflicted)(
      Msg.Page(conflicted.pageEpoch, PageMsg.SetGreeting("later"))
    )
    assertEquals(kept.toasts, conflicted.toasts)
    val refused = conflicted.page match
      case Page.Home(home) => home.rowAction
      case other => fail(s"expected Page.Home, got $other")
    val readAction: ActionHandle[Any, Unit, AddNote] = refused.copy(editConflict =
      refused.editConflict.map(conflict => conflict.copy(refusedAt = Instant.EPOCH))
    )
    val read = conflicted.copy(
      page = Page.Home(HomeModel("hello", AddNoteCommand.form, rowAction = readAction))
    )
    val (again, _) = app.update(read)(
      Msg.Page(conflicted.pageEpoch, PageMsg.RunRowAction("ours"))
    )
    assertEquals(again.toasts, Nil)

  test("a rejection no handle owns falls back to the global banner"):
    val app = new TestApp()
    val (form, _) = submittedForm
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val errors =
      List(OperationError.Form("GONE", TestMessages.text("That note is gone")))
    val (next, _) = app.update(withPending(before, "nobody"))(
      commandRejected(ClientReqId("nobody").value, errors)
    )
    assertEquals(next.error, Some("That note is gone"))
    assert(formOf(next.page).submitting, "the unrelated in-flight form stays locked")

  test("a rejected command or query is a server answer that ends an outage"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val inOutage =
      before.copy(link = before.link.copy(reachability = Reachability.Outage(Instant.EPOCH)))
    val errors =
      List(OperationError.Form("GONE", TestMessages.text("That note is gone")))
    val (rejectedCommand, _) =
      app.update(withPending(inOutage, reqId.value))(commandRejected(reqId.value, errors))
    assertEquals(rejectedCommand.link.reachability, Reachability.Reached)
    val (rejectedQuery, _) = app.update(inOutage)(Msg.QueryRejected("query", errors))
    assertEquals(rejectedQuery.link.reachability, Reachability.Reached)

  test("the global banner renders the rejection through the installed catalog"):
    val installed = marcel.i18n.I18n.current
    try
      marcel.i18n.I18n.install(
        marcel.i18n.Messages.of(
          marcel.i18n.Locale.PtBr,
          marcel.i18n.Catalog(
            marcel.i18n.Locale.PtBr,
            Map("That note is gone" -> marcel.i18n.CatalogEntry.Text("Essa nota não existe mais")),
            Map.empty
          )
        )
      )
      val app = new TestApp()
      val (form, _) = submittedForm
      val before = model(page = Page.Home(HomeModel("hello", form)))
      val errors =
        List(OperationError.Form("GONE", TestMessages.text("That note is gone")))
      val (next, _) = app.update(withPending(before, "nobody"))(
        commandRejected(ClientReqId("nobody").value, errors)
      )
      assertEquals(next.error, Some("Essa nota não existe mais"))
    finally marcel.i18n.I18n.install(installed)

  test("a command refused while the app reloads is sent again and saved"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      browser.answerNextCommandWith(503, ReloadingBody)
      for
        synced <- browser.bootSynced(app)
        refused <- browser.deliverAll(
          app,
          synced,
          List(Msg.Page(synced.pageEpoch, PageMsg.SubmitNote("milk")))
        )
        reqId = refused.sync.requests.keys.head
        before = refused.sync.confirmed.get
        update = AuthorizedDelta(
          before.position,
          before.position.copy(revision = before.position.revision.next),
          DbPatch.empty(EventId("")),
          before.viewer,
          CoverState.empty,
          LiveQueryResults.empty,
          Nil
        )
        _ = browser.replyToCommands(
          SyncCommandResponse[Unit](
            AuthorizedUpdate.Delta(update),
            CommandReceipt(
              reqId,
              TxnId(reqId.value),
              DbPatch.empty(EventId("")),
              Nil,
              Some(
                ComparedArguments(
                  EventId(""),
                  List("body"),
                  Map("body" -> io.circe.Json.fromString("oats"))
                )
              )
            )
          ).asJson.noSpaces
        )
        _ <- IO.sleep(300.millis)
        saved <- browser.deliverAll(
          app,
          refused,
          List(Msg.Session(refused.sync.session, Msg.OutboxWoke()))
        )
        commands <- browser.commandRequests
      yield
        assert(formOf(refused.page).submitting, "a refusal is not an outcome")
        assertEquals(refused.link.reachability, Reachability.Reached)
        assertEquals(commands.size, 2)
        assert(!formOf(saved.page).submitting)
        assert(formOf(saved.page).confirmed)
        assertEquals(formOf(saved.page).valueOf("body"), "oats")
        assertEquals(saved.sync.requests.size, 0)
        assertEquals(CommandOutbox.wakeAt(saved.outbox), None)

  test("a re-sent command carries the covers wanted when it goes again"):
    val app = new TestApp()
    val wanted: CoveringKey = CoveringKey.Row(EntityName("note"), EntityRef("wanted"))
    BootBrowser.run(None): browser =>
      browser.answerNextCommandWith(503, ReloadingBody)
      for
        synced <- browser.bootSynced(app)
        refused <- browser.deliverAll(
          app,
          synced.copy(sync = synced.sync.copy(desired = Set.empty)),
          List(Msg.Page(synced.pageEpoch, PageMsg.SubmitNote("milk")))
        )
        _ <- IO.sleep(300.millis)
        _ <- browser.deliverAll(
          app,
          refused.copy(sync = refused.sync.copy(desired = Set(wanted))),
          List(Msg.OutboxWoke())
        )
        bodies <- browser.commandBodies
      yield assertEquals(bodies.map(_.bootstrap.covers), List(Set.empty, Set(wanted)))

  test("an applied command ends an outage"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val failed = withPending(before, reqId.value).copy(link =
      ServerLink.State(Socket.Idle(socketAttempt(0)), Reachability.Outage(Instant.EPOCH))
    )
    val confirmed = failed.sync.confirmed.get
    val update = AuthorizedDelta(
      confirmed.position,
      confirmed.position.copy(revision = confirmed.position.revision.next),
      DbPatch.empty(EventId("")),
      confirmed.viewer,
      CoverState.empty,
      LiveQueryResults.empty,
      Nil
    )
    val applied = CommandResult.Applied(
      SyncCommandResponse[Unit](
        AuthorizedUpdate.Delta(update),
        CommandReceipt(reqId, TxnId(reqId.value), DbPatch.empty(EventId("")), Nil)
      )
    )
    val (next, _) =
      app.update(failed)(commandAnswered(reqId.value, CommandOutbox.Answer.Decided(applied)))
    assertEquals(next.link.reachability, Reachability.Reached)

  test("a session change drops a command waiting to be sent again"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val (waiting, _) = app.update(withPending(before, reqId.value))(
      commandAnswered(reqId.value, CommandOutbox.Answer.Refused)
    )
    assert(CommandOutbox.wakeAt(waiting.outbox).isDefined, "the refusal waits to retry")
    val (cleared, _) = app.update(waiting)(Msg.Unauthorized())
    assertEquals(cleared.outbox, CommandOutbox.empty)

  test("a command transport failure starts an outage and verifies the retained command"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val failedAt = Instant.ofEpochMilli(js.Date.now().toLong)
    val (next, _) = app.update(withPending(before, reqId.value))(
      commandAnswered(reqId.value, CommandOutbox.Answer.Uncertain)
    )
    next.link.reachability match
      case Reachability.Outage(since) => assert(!since.isBefore(failedAt), since)
      case other => fail(s"a POST that failed in transit starts an outage, got $other")
    assert(next.sync.phase.isInstanceOf[ClientSync.Phase.Recovering[?]])
    assertEquals(next.sync.pendingCommandIds, Set(reqId))
    assertEquals(CommandOutbox.wakeAt(next.outbox), None)

  test("an app answer that a command's outcome is unknown keeps the link and reports it"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val (next, _) = app.update(withPending(before, reqId.value))(
      commandAnswered(reqId.value, CommandOutbox.Answer.OutcomeUnknown)
    )
    assertEquals(next.link.reachability, Reachability.Reached)
    assertEquals(
      formOf(next.page).formErrors.map(error => t(error.message)),
      List(t(FrameworkCopy.commandVerifying))
    )
    assertEquals(CommandOutbox.wakeAt(next.outbox), None)

  test("a command still unanswered at its deadline reports an unknown outcome and recovers"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val (next, _) = app.update(overdue(before, reqId))(
      commandAnswered(reqId.value, CommandOutbox.Answer.DeadlinePassed)
    )
    assert(formOf(next.page).submitting)
    assertEquals(
      formOf(next.page).formErrors.map(error => t(error.message)),
      List(t(FrameworkCopy.commandVerifying))
    )
    assert(next.sync.phase.isInstanceOf[ClientSync.Phase.Recovering[?]], next.sync.phase)

  test("a command the shell stopped waiting for at its deadline reports it without an outage"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val reached = model(page = Page.Home(HomeModel("hello", form)))
    val links = List(reached, unreachable(reached)).map(before =>
      app
        .update(overdue(before, reqId))(
          commandAnswered(reqId.value, CommandOutbox.Answer.DeadlinePassed)
        )
        ._1
        .link
        .reachability
    )
    assertEquals(
      links,
      List(Reachability.Reached, Reachability.Unreachable(ServerLink.Cause.ServerUnreachable))
    )
    val (next, _) = app.update(overdue(reached, reqId))(
      commandAnswered(reqId.value, CommandOutbox.Answer.DeadlinePassed)
    )
    assertEquals(
      formOf(next.page).formErrors.map(error => t(error.message)),
      List(t(FrameworkCopy.commandVerifying))
    )
    assertEquals(CommandOutbox.wakeAt(next.outbox), None)

  test("a command refused until its deadline says it was not saved without recovering"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val before = model(page = Page.Home(HomeModel("hello", form)))
    val (next, _) = app.update(overdue(before, reqId))(
      commandAnswered(reqId.value, CommandOutbox.Answer.Refused)
    )
    assert(!formOf(next.page).submitting)
    assertEquals(
      formOf(next.page).formErrors.map(error => t(error.message)),
      List(t(FrameworkCopy.commandNotSavedWhileUpdating))
    )
    assertEquals(next.sync.phase, ClientSync.Phase.Ready)
    assertEquals(next.sync.requests.size, 0)

  test("a query transport failure starts an outage without reloading the data"):
    val app = new TestApp()
    val (queried, _) = app.update(model())(Msg.Page(0, PageMsg.FindNotes))
    val reqId = findOf(queried.page).lastReqId.get.value
    val (next, _) =
      app.update(queried)(Msg.QueryFailed(0, reqId, ServerLink.Evidence.HttpFailed, "HTTP 502"))
    next.link.reachability match
      case Reachability.Outage(_) => ()
      case other => fail(s"a query that failed in transit starts an outage, got $other")
    assertEquals(next.sync.phase, ClientSync.Phase.Ready)
    assertEquals(findOf(next.page).lastError, Some(t(FrameworkCopy.queryTransportFailed)))

  test("a superseded query's transport failure leaves the newer query loading"):
    val app = new TestApp()
    val (first, _) = app.update(model())(Msg.Page(0, PageMsg.FindNotes))
    val staleReqId = findOf(first.page).lastReqId.get.value
    val (rerun, _) = app.update(first)(Msg.Page(0, PageMsg.FindNotes))
    val (next, _) =
      app.update(rerun)(Msg.QueryFailed(0, staleReqId, ServerLink.Evidence.HttpFailed, "HTTP 502"))
    assert(findOf(next.page).isLoading)
    assertEquals(findOf(next.page).lastError, None)
    assertEquals(next.error, None)
    assertEquals(next.link.reachability, Reachability.Reached)

  test("a query abandoned by navigating to a missing route fails without an outage"):
    val app = new TestApp()
    val (queried, _) = app.update(model())(Msg.Page(0, PageMsg.FindNotes))
    val reqId = findOf(queried.page).lastReqId.get.value
    val (missing, _) = app.update(queried)(Msg.RouteChanged("nowhere"))
    val (next, _) =
      app.update(missing)(Msg.QueryFailed(0, reqId, ServerLink.Evidence.HttpFailed, "HTTP 502"))
    assertEquals(missing.notFound, Some("/nowhere"))
    assertEquals(findOf(next.page).lastError, None)
    assertEquals(next.error, None)
    assertEquals(next.link.reachability, Reachability.Reached)

  test("an unusable snapshot response ends an outage; a transport failure keeps it"):
    val app = new TestApp()
    val generation = ClientSync.Generation(4)
    val recovering = model().copy(
      link = ServerLink.State(Socket.Idle(socketAttempt(0)), Reachability.Outage(Instant.EPOCH)),
      sync = model().sync.copy(
        generation = generation,
        phase = ClientSync.Phase.Recovering(
          generation,
          ClientSync.RecoveryChannel.Http,
          Vector.empty,
          ClientSync.RecoveryRequest(Set.empty, Set.empty, Set.empty)
        )
      )
    )
    val (unusable, _) =
      app.update(recovering)(Msg.SyncResponseUnusable(generation, "HTTP 500"))
    assertEquals(
      (unusable.link.reachability, unusable.sync.phase),
      (Reachability.Reached, ClientSync.Phase.Ready)
    )
    val (failed, _) = app.update(recovering)(Msg.SyncTransportFailed(generation, "HTTP 502"))
    assertEquals(
      (failed.link.reachability, failed.sync.phase),
      (Reachability.Outage(Instant.EPOCH), ClientSync.Phase.Ready)
    )

  test("a tab that wakes while backing off reconnects and resyncs at once"):
    val app = new TestApp()
    val backingOff = model().copy(link =
      ServerLink.State(
        Socket.BackingOff(socketAttempt(3), 2, Instant.now().plusSeconds(60), BackoffReason.Failed),
        Reachability.Outage(Instant.EPOCH)
      )
    )
    val beforeWake = Instant.ofEpochMilli(js.Date.now().toLong)
    val (woke, _) = withNetworkWindow:
      app.update(backingOff)(Msg.Link(ServerLink.Evidence.Woke(isBrowserOnline = true)))
    val afterWake = Instant.ofEpochMilli(js.Date.now().toLong)
    woke.link.socket match
      case Socket.Opening(attempt, None) => assertEquals(attempt.number, socketAttempt(3))
      case other => fail(s"waking cancels the backoff, got $other")
    woke.link.reachability match
      case Reachability.Outage(since) =>
        assert(!since.isBefore(beforeWake) && !since.isAfter(afterWake), since)
      case other => fail(s"waking restarts the grace, got $other")
    assertEquals(woke.status, ServerLink.Status.Reconnecting)
    woke.sync.phase match
      case ClientSync.Phase.Recovering(_, _, _, _) => ()
      case other => fail(s"waking without a live socket resyncs, got $other")

  test("each socket attempt connects to its own URL"):
    val app = new TestApp()
    val (replaced, command) = withNetworkWindow:
      app.update(model().copy(link = opening(4, None)))(
        Msg.Link(ServerLink.Instruction.Retire(socketAttempt(4)))
      )
    assertEquals(replaced.socketAttempt, socketAttempt(5))
    connectedUrls(command)
      .map(urls => assertEquals(urls, List("ws://app.test/__marcel/ws/commits?sync=2&attempt=5")))
      .unsafeToFuture()

  test("the confirmation hook receives the command name recorded at dispatch"):
    var seen: Option[ConfirmedCommand] = None
    val app = new TestApp():
      override def commandConfirmed[M](
          page: Page[M],
          confirmed: ConfirmedCommand
      ): Option[Out[M]] =
        seen = Some(confirmed)
        None
    val reqId = ClientReqId("req-9")
    val before = model(commandsInFlight = Map(reqId -> AddNoteCommand.name))
    val _ = complete(app, before, reqId.value, DbPatch.empty(EventId("")))
    assertEquals(seen.map(_.command), Some(AddNoteCommand.name))
    assert(seen.exists(_.is(AddNoteCommand)), "the `is(spec)` guard apps write must match")

  test("the confirmation hook's PageEffect.Navigate gets the full enter treatment"):
    val app = new TestApp():
      override def commandConfirmed[M](
          page: Page[M],
          confirmed: ConfirmedCommand
      ): Option[Out[M]] = page match
        case Page.Home(pageModel) =>
          Some(
            (
              pageModel,
              PageEffect.Navigate(routes.urlFor[Page.Profile])
            )
          )
        case _ => None
    val before =
      model(actor = Some(ada), pageEpoch = 7)
    val (next, _) = complete(app, before, "req-9", DbPatch.empty(EventId("")))
    assertEquals(next.page, Page.Profile(ProfileModel("overview")))
    assertEquals(next.pageEpoch, 8)

  test("confirmation navigation updates history and a fresh shell restores route context"):
    val app = new TestApp():
      override def commandConfirmed[M](
          page: Page[M],
          confirmed: ConfirmedCommand
      ): Option[Out[M]] = page match
        case Page.Home(pageModel) =>
          Some(
            (
              pageModel,
              PageEffect.Navigate(routes.urlFor[Page.Room]("room-created", "player-created"))
            )
          )
        case _ => None

    val (created, cmd) =
      complete(app, model(pageEpoch = 4), "req-create", DbPatch.empty(EventId("event-created")))
    executeWithBrowserHistory(cmd)
      .map { pushedUrls =>
        assertEquals(
          created.page,
          Page.Room("room-created", "player-created", RoomModel("room"))
        )
        assertEquals(created.pageEpoch, 5)
        assertEquals(pushedUrls, List("./rooms/room-created/player-created"))
        assertEquals(
          app.reached.collect { case entry: Reached.InitPage => entry },
          List(Reached.InitPage(Page.Room("room-created", "player-created", RoomModel("room"))))
        )

        val reloadedApp = new TestApp()
        val (reloaded, _) = reloadedApp.update(model())(Msg.RouteChanged(pushedUrls.last))
        assertEquals(
          reloaded.page,
          Page.Room("room-created", "player-created", RoomModel("room"))
        )
        assertEquals(reloaded.pageEpoch, 1)
        assertEquals(
          reloadedApp.reached.collect { case entry: Reached.InitPage => entry },
          List(Reached.InitPage(Page.Room("room-created", "player-created", RoomModel("room"))))
        )
      }
      .unsafeToFuture()

  test("a confirmation replaces only the current model and preserves room identity"):
    val app = new TestApp():
      override def commandConfirmed[M](
          page: Page[M],
          confirmed: ConfirmedCommand
      ): Option[Out[M]] = page match
        case Page.Room(_, _, pageModel) =>
          Some((pageModel.copy(label = "confirmed"), PageEffect.None))
        case _ => None
    val before = model(page = Page.Room("room-7", "player-3", RoomModel("pending")))
    val (next, _) = complete(app, before, "req-9", DbPatch.empty(EventId("")))
    assertEquals(next.page, Page.Room("room-7", "player-3", RoomModel("confirmed")))
    assertEquals(next.pageEpoch, 0)

  test("without a confirmation hook the page only changes by the shell's own unlock"):
    val app = new TestApp()
    val (form, reqId) = submittedForm
    val before = model(page = Page.Home(HomeModel("hello", form)), pageEpoch = 7)
    val (next, _) =
      complete(app, before, reqId.value, DbPatch.empty(EventId("")))
    assertEquals(greetingOf(next.page), "hello")
    assertEquals(next.pageEpoch, 7, "no navigation, so no epoch bump")

  private val presenceRejectedFrame = SyncServerFrame.PresenceRejected

  test("a presence-rejected frame reaches the app's re-register hook"):
    var calls = 0
    val app = new TestApp():
      override def presenceRejected[M](page: Page[M]): Option[Out[M]] = page match
        case Page.Home(pageModel) =>
          calls += 1
          Some((pageModel, PageEffect.Error("re-registering")))
        case _ => None
    val (next, _) =
      app.update(model())(Msg.WsMessage(socketAttempt(0), presenceRejectedFrame))
    assertEquals(calls, 1)
    assertEquals(next.error, Some("re-registering"))
    assert(next.lastPresenceRejectMs > 0d, "the backoff clock must be stamped on delivery")

  test("presence recovery replaces only the current model and preserves room identity"):
    val app = new TestApp():
      override def presenceRejected[M](page: Page[M]): Option[Out[M]] = page match
        case Page.Room(_, _, pageModel) =>
          Some((pageModel.copy(label = "recovering"), PageEffect.None))
        case _ => None
    val before = model(page = Page.Room("room-7", "player-3", RoomModel("offline")))
    val (next, _) =
      app.update(before)(Msg.WsMessage(socketAttempt(0), presenceRejectedFrame))
    assertEquals(next.page, Page.Room("room-7", "player-3", RoomModel("recovering")))

  test("a second presence-reject inside the backoff window is dropped, not delivered"):
    // A reject storm (server restart, registry sweep) must not loop the app's join flow tightly.
    var calls = 0
    val app = new TestApp():
      override def presenceRejected[M](page: Page[M]): Option[Out[M]] = page match
        case Page.Home(pageModel) =>
          calls += 1
          Some((pageModel, PageEffect.None))
        case _ => None
    val (afterFirst, _) =
      app.update(model())(Msg.WsMessage(socketAttempt(0), presenceRejectedFrame))
    val (afterSecond, _) =
      app.update(afterFirst)(Msg.WsMessage(socketAttempt(0), presenceRejectedFrame))
    assertEquals(calls, 1)
    assertEquals(afterSecond.lastPresenceRejectMs, afterFirst.lastPresenceRejectMs)

  test("without a presence hook the frame only stamps the backoff clock"):
    val app = new TestApp()
    val (next, _) =
      app.update(model())(Msg.WsMessage(socketAttempt(0), presenceRejectedFrame))
    assertEquals(withoutPositions(next.page), Page.Home(HomeModel.init))
    assertEquals(next.error, None)
    assert(next.lastPresenceRejectMs > 0d)

  test("initPage waits for the whole authorized view and runs once"):
    val app = new TestApp()
    val closed = model(hasConfirmedView = false)
    assertEquals(app.reached, Nil)
    val (opened, _) = receiveSnapshot(app, closed, AuthorizedViewer.Admitted(ada, ()))
    assertEquals(app.reached, List(Reached.InitPage(Page.Home(HomeModel.init))))
    val (_, _) = receiveSnapshot(app, opened, AuthorizedViewer.Admitted(ada, ()))
    assertEquals(app.reached, List(Reached.InitPage(Page.Home(HomeModel.init))))

  test("an initPage redirect from a route change pushes only its final URL"):
    val app = new TestApp():
      override def initPage(
          page: Page[Any]
      ): PageEffect[PageMsg, Any, Unit] =
        reached = reached :+ Reached.InitPage(page)
        page match
          case Page.Room(roomId, _, _) =>
            PageEffect.Navigate(routes.urlFor[Page.RoomPreview](roomId))
          case _ => PageEffect.None

    val (next, command) = app.update(model())(Msg.RouteChanged("rooms/room-9/player-2"))
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.RoomPreview("room-9", RoomModel("preview")))
        assertEquals(next.pageEpoch, 2)
        assertEquals(pushedUrls, List("./room-previews/room-9"))
        assertEquals(
          app.reached.collect { case entry: Reached.InitPage => entry },
          List(
            Reached.InitPage(Page.Room("room-9", "player-2", RoomModel("room"))),
            Reached.InitPage(Page.RoomPreview("room-9", RoomModel("preview")))
          )
        )
      }
      .unsafeToFuture()

  test("a route change guards an entity missing after initPage redirects"):
    val app = new MissingSubjectInitApp()
    val (next, command) = app.update(model())(Msg.RouteChanged("rooms/room-9/player-2"))
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.RoomPreview("fallback", RoomModel("preview")))
        assertEquals(next.pageEpoch, 3)
        assertEquals(pushedUrls, List("./room-previews/fallback"))
      }
      .unsafeToFuture()

  private val profile: Page[Any] = Page.Profile(ProfileModel("overview"))

  private def initPages(app: TestApp): List[Page[Any]] =
    app.reached.collect { case Reached.InitPage(page) => withoutPositions(page) }

  test("a #/ page URL moves to its path at boot, keeping the query"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      browser.openedAt("/?ref=mail#/room-previews/room-9")
      browser
        .boot(app)
        .map(_ =>
          assertEquals(
            (browser.pathname, browser.search, browser.fragment),
            ("/room-previews/room-9", "?ref=mail", "")
          )
        )

  test("a #/ page URL with its own query merges both queries at boot"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      browser.openedAt("/?ref=mail#/checkout/success?session_id=cs_1")
      browser
        .boot(app)
        .map(_ =>
          assertEquals(
            (browser.pathname, browser.search, browser.fragment),
            ("/checkout/success", "?session_id=cs_1&ref=mail", "")
          )
        )

  test("a #/ page URL reads a plus in its path as the space it encoded"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      browser.openedAt("/#/rooms/new+york/player+2?q=a+b")
      for
        (booted, startupMsgs) <- browser.boot(app)
        (routed, _) <- browser.deliver(app, booted, List(browser.routerMessage(app)))
        (connected, syncMsgs) <- browser.deliver(app, routed, startupMsgs)
        (started, _) <- browser.deliver(app, connected, syncMsgs)
      yield
        assertEquals(
          (browser.pathname, browser.search),
          ("/rooms/new%20york/player%202", "?q=a+b")
        )
        assertEquals(started.page, Page.Room("new york", "player 2", RoomModel("room")))

  List("." -> "...", ".." -> "....", "..." -> ".....").foreach: (arg, pathSegment) =>
    test(s"a #/ page URL keeps the dots-only String arg $arg at boot"):
      val app = new TestApp()
      BootBrowser.run(None): browser =>
        browser.openedAt(s"/#/rooms/$arg/player-2")
        for
          (booted, startupMsgs) <- browser.boot(app)
          (routed, _) <- browser.deliver(app, booted, List(browser.routerMessage(app)))
          (connected, syncMsgs) <- browser.deliver(app, routed, startupMsgs)
          (started, _) <- browser.deliver(app, connected, syncMsgs)
        yield
          assertEquals(browser.pathname, s"/rooms/$pathSegment/player-2")
          assertEquals(started.page, Page.Room(arg, "player-2", RoomModel("room")))

  test("a boot outside the app base shows the framework 404 without reloading"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      browser.servedUnder("/apps/shop/")
      browser.openedAt("/apps/app-123/orders")
      for
        (booted, _) <- browser.boot(app)
        (routed, _) <- browser.deliver(app, booted, List(browser.routerMessage(app)))
      yield
        assertEquals(routed.notFound, Some("/apps/app-123/orders"))
        assertEquals(browser.replacedDocuments, Nil)

  test("a boot 404 stays through startup when the initial page's initializer redirects"):
    val app = new TestApp():
      override def initPage(
          page: Page[Any]
      ): PageEffect[PageMsg, Any, Unit] =
        reached = reached :+ Reached.InitPage(page)
        page match
          case Page.Home(_) => PageEffect.Navigate(routes.urlFor[Page.About.type])
          case _ => PageEffect.None
    BootBrowser.run(None): browser =>
      browser.servedUnder("/apps/shop/")
      browser.openedAt("/apps/app-123/orders")
      for
        (booted, startupMsgs) <- browser.boot(app)
        (routed, _) <- browser.deliver(app, booted, List(browser.routerMessage(app)))
        (connected, syncMsgs) <- browser.deliver(app, routed, startupMsgs)
        (started, _) <- browser.deliver(app, connected, syncMsgs)
      yield
        assert(started.hasConfirmedView && started.i18nReady)
        assertEquals(
          (withoutPositions(started.page), started.notFound),
          (Page.Home(HomeModel.init), Some("/apps/app-123/orders"))
        )
        assertEquals(initPages(app), Nil)
        assertEquals(browser.pathname, "/apps/app-123/orders")

  test("a boot 404 stays through startup when auth answers for a protected initial page"):
    val app = new TestApp(initialPage = profile)
    BootBrowser.run(Some("user-ada")): browser =>
      browser.servedUnder("/apps/shop/")
      browser.openedAt("/apps/app-123/orders")
      for
        (booted, startupMsgs) <- browser.boot(app)
        (routed, _) <- browser.deliver(app, booted, List(browser.routerMessage(app)))
        (connected, syncMsgs) <- browser.deliver(app, routed, startupMsgs)
        (started, _) <- browser.deliver(app, connected, syncMsgs)
      yield
        assert(started.hasConfirmedView && started.i18nReady)
        assertEquals(started.actor, Some(ada))
        assertEquals((started.page, started.notFound), (profile, Some("/apps/app-123/orders")))
        assertEquals(initPages(app), Nil)
        assertEquals(browser.pathname, "/apps/app-123/orders")

  test("a boot at a server document path with a trailing slash shows the 404 without reloading"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      browser.openedAt("/auth/login/")
      for
        (booted, _) <- browser.boot(app)
        (routed, _) <- browser.deliver(app, booted, List(browser.routerMessage(app)))
      yield
        assertEquals(routed.notFound, Some("/auth/login/"))
        assertEquals(browser.replacedDocuments, Nil)

  test("a fragment that is not a page URL stays at boot"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      browser.openedAt("/#token=abc")
      browser
        .boot(app)
        .map(_ => assertEquals((browser.pathname, browser.fragment), ("/", "#token=abc")))

  test("protected boot waits for one authorized view and never fetches auth/me"):
    val app = new TestApp(initialPage = profile)
    BootBrowser.run(Some("user-ada")): browser =>
      for
        (booted, messages) <- browser.boot(app)
        before = initPages(app)
        resolved <- browser.deliverAll(app, booted, messages)
        authRequests <- browser.authRequests
        dbRequests <- browser.dbRequests
      yield
        assert(!booted.hasConfirmedView)
        assertEquals(before, Nil)
        assertEquals(authRequests, 0)
        assertEquals(dbRequests, 1)
        assertEquals(resolved.actor, Some(ada))
        assertEquals(resolved.authContext, Some(()))
        assertEquals(resolved.page, profile)
        assertEquals(initPages(app), List(profile))

  for identity <- List(None, Some("user-ada")) do
    test(s"public boot installs a whole current viewer for identity=$identity"):
      val app = new TestApp()
      BootBrowser.run(identity): browser =>
        for
          (booted, messages) <- browser.boot(app)
          resolved <- browser.deliverAll(app, booted, messages)
          authRequests <- browser.authRequests
          dbRequests <- browser.dbRequests
        yield
          assertEquals(authRequests, 0)
          assertEquals(dbRequests, 1)
          assertEquals(resolved.actor, identity.map(_ => ada))
          assertEquals(resolved.authContext, Some(()))
          assertEquals(initPages(app), List(Page.Home(HomeModel.init)))

  test("an anonymous current view redirects a protected route to native entry"):
    val app = new TestApp(initialPage = profile)
    BootBrowser.run(None): browser =>
      for
        (booted, messages) <- browser.boot(app)
        resolved <- browser.deliverAll(app, booted, messages)
      yield
        assertEquals(resolved.actor, None)
        assertEquals(browser.href, "http://app.test/auth/login")
        assertEquals(initPages(app), Nil)

  test("an anonymous view of a protected deep link returns there after sign-in"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      browser.servedUnder("/apps/app-123/")
      browser.openedAt("/apps/app-123/profile?tab=history")
      for
        (booted, messages) <- browser.boot(app)
        (routed, routedMessages) <- browser.deliver(app, booted, List(browser.routerMessage(app)))
        resolved <- browser.deliverAll(app, routed, messages ++ routedMessages)
      yield
        assertEquals(resolved.actor, None)
        assertEquals(
          browser.href,
          "http://app.test/apps/app-123/auth/login?next=.%2Fprofile%3Ftab%3Dhistory"
        )
        assertEquals(initPages(app), Nil)

  private val board = NavigationSubject(
    RefTo[NavigationSubject]("board-1"),
    Instant.EPOCH,
    Instant.EPOCH,
    "Roadmap"
  )

  for (route, fallback) <- List(
      "boards" -> Option.empty[Page[Any]],
      "boards-with-fallback" -> Some[Page[Any]](Page.About),
      "boards-with-fallback" -> Some[Page[Any]](profile)
    )
  do
    test(s"an anonymous protected entity deep link signs in before using fallback=$fallback"):
      val app = new TestApp(missingBoardFallback = _ => fallback.getOrElse(Page.About))
      BootBrowser.run(None): browser =>
        browser.servedUnder("/apps/app-123/")
        browser.openedAt(s"/apps/app-123/$route/board-1?tab=history")
        for
          (booted, messages) <- browser.boot(app)
          (routed, routedMessages) <- browser.deliver(app, booted, List(browser.routerMessage(app)))
          resolved <- browser.deliverAll(app, routed, messages ++ routedMessages)
        yield
          assertEquals(
            browser.href,
            s"http://app.test/apps/app-123/auth/login?next=.%2F$route%2Fboard-1%3Ftab%3Dhistory"
          )
          assertEquals(resolved.notFound, None)
          assertEquals(withoutPositions(resolved.page), Page.Home(HomeModel.init))
          assertEquals(initPages(app), Nil)

  for hasFallback <- List(false, true) do
    test(
      s"anonymous navigation to a protected entity signs in toward its destination, fallback=$hasFallback"
    ):
      val app = new TestApp()
      val route = if hasFallback then "boards-with-fallback" else "boards"
      BootBrowser.run(None): browser =>
        browser.servedUnder("/apps/app-123/")
        for
          current <- browser.bootSynced(app)
          (next, _) <- browser.deliver(
            app,
            current,
            List(Msg.Page(current.pageEpoch, PageMsg.GoToBoard(hasFallback)))
          )
        yield
          assertEquals(
            browser.href,
            s"http://app.test/apps/app-123/auth/login?next=.%2F$route%2Fboard-1"
          )
          assertEquals(withoutPositions(next.page), Page.Home(HomeModel.init))
          assertEquals(next.notFound, None)

  test("a public entity route still applies its fallback without sign-in"):
    val app = new TestApp(missingSubjectFallback = _ => Page.About)
    BootBrowser.run(None): browser =>
      browser.openedAt("/subjects/board-1")
      for
        (booted, messages) <- browser.boot(app)
        (routed, routedMessages) <- browser.deliver(app, booted, List(browser.routerMessage(app)))
        resolved <- browser.deliverAll(app, routed, messages ++ routedMessages)
      yield
        assertEquals(resolved.page, Page.About)
        assertEquals(resolved.notFound, None)
        assertEquals(browser.href, "http://app.test/subjects/board-1")

  test("a public entity route opens a row visible to an anonymous viewer"):
    val app = new TestApp()
    val snapshot = bootstrapView(List(board), AuthorizedViewer.Anonymous(()))
    BootBrowser.run(None, bootstrapReply = Some(snapshot)): browser =>
      browser.openedAt("/subjects/board-1")
      for
        (booted, messages) <- browser.boot(app)
        (routed, routedMessages) <- browser.deliver(app, booted, List(browser.routerMessage(app)))
        resolved <- browser.deliverAll(app, routed, messages ++ routedMessages)
      yield
        assertEquals(resolved.actor, None)
        assertEquals(resolved.page, Page.Subject(board.id, RoomModel("Roadmap")))
        assertEquals(resolved.notFound, None)
        assertEquals(browser.href, "http://app.test/subjects/board-1")

  private def bootstrapView(
      rows: List[NavigationSubject],
      viewer: AuthorizedViewer[Unit]
  ): SyncBootstrap[Unit] =
    SyncBootstrap.FullSnapshot(
      AuthorizedSnapshot(
        PublishedPosition("boot", PublishedRevision.zero.next),
        EventId("evt-1"),
        Map(
          MarcelEntity.of[NavigationSubject].name ->
            rows.map(row => row.id.toRef -> row.asJson.asObject.get.toMap).toMap
        ),
        viewer,
        CoverState.empty,
        LiveQueryResults.empty,
        Nil
      )
    )

  private def bootAtRequestedBoard(rows: List[NavigationSubject], hasFallback: Boolean = false) =
    val app = new TestApp()
    val route = if hasFallback then "boards-with-fallback" else "boards"
    BootBrowser.use(
      Some("user-ada"),
      i18n = BootI18n(),
      bootstrapReply = Some(bootstrapView(rows, AuthorizedViewer.Admitted(ada, ())))
    ): browser =>
      browser.servedUnder("/apps/app-123/")
      browser.openedAt(s"/apps/app-123/$route/board-1?aba=x")
      for
        (booted, messages) <- browser.boot(app)
        (routed, routedMessages) <- browser.deliver(app, booted, List(browser.routerMessage(app)))
        resolved <- browser.deliverAll(app, routed, messages ++ routedMessages)
      yield (app, resolved, browser.href)

  test("the requested protected row opens after sign-in for an actor who can see it"):
    bootAtRequestedBoard(List(board))
      .map: (app, resolved, href) =>
        val expected: Page[Any] = Page.Board(board.id, RoomModel("Roadmap"))
        assertEquals(resolved.actor, Some(ada))
        assertEquals(resolved.page, expected)
        assertEquals(resolved.notFound, None)
        assertEquals(initPages(app), List(expected))
        assertEquals(href, "http://app.test/apps/app-123/boards/board-1?aba=x")
      .unsafeToFuture()

  test("the requested protected row is not found after sign-in for an actor who cannot see it"):
    bootAtRequestedBoard(Nil)
      .map: (app, resolved, href) =>
        assertEquals(resolved.actor, Some(ada))
        assertEquals(resolved.notFound, Some("/boards/board-1"))
        assertEquals(initPages(app), Nil)
        assertEquals(href, "http://app.test/apps/app-123/boards/board-1?aba=x")
      .unsafeToFuture()

  test("the requested row with a public fallback opens after sign-in when visible"):
    bootAtRequestedBoard(List(board), hasFallback = true)
      .map: (app, resolved, href) =>
        val expected: Page[Any] = Page.BoardWithFallback(board.id, RoomModel("Roadmap"))
        assertEquals(resolved.actor, Some(ada))
        assertEquals(resolved.page, expected)
        assertEquals(resolved.notFound, None)
        assertEquals(initPages(app), List(expected))
        assertEquals(href, "http://app.test/apps/app-123/boards-with-fallback/board-1?aba=x")
      .unsafeToFuture()

  test("the requested row uses its public fallback after sign-in when still unavailable"):
    bootAtRequestedBoard(Nil, hasFallback = true)
      .map: (app, resolved, href) =>
        assertEquals(resolved.actor, Some(ada))
        assertEquals(resolved.page, Page.About)
        assertEquals(resolved.notFound, None)
        assertEquals(initPages(app), List(Page.About))
        assertEquals(href, "http://app.test/apps/app-123/boards-with-fallback/board-1?aba=x")
      .unsafeToFuture()

  test("a valid credential with no membership retains its hint for native entry"):
    val app = new TestApp(initialPage = profile)
    BootBrowser.run(Some("user-ada"), snapshotStatus = 204): browser =>
      for
        (booted, messages) <- browser.boot(app)
        resolved <- browser.deliverAll(app, booted, messages)
      yield
        assertEquals(resolved.actor, None)
        assertEquals(browser.storedIdentity, Some("user-ada"))
        assertEquals(browser.href, "http://app.test/auth/login")
        assertEquals(initPages(app), Nil)

  test("an actual unauthorized snapshot response clears the credential hint"):
    val app = new TestApp(initialPage = profile)
    BootBrowser.run(Some("user-ada"), snapshotStatus = 401): browser =>
      for
        (booted, messages) <- browser.boot(app)
        resolved <- browser.deliverAll(app, booted, messages)
      yield
        assertEquals(resolved.actor, None)
        assertEquals(browser.storedIdentity, None)
        assertEquals(browser.href, "http://app.test/auth/login")
        assertEquals(initPages(app), Nil)

  test("Unit context follows admission removal and restoration without a separate auth fetch"):
    val app = new TestApp()
    val admitted = model(actor = Some(ada))
    val (removed, _) = receiveSnapshot(app, admitted, AuthorizedViewer.Anonymous(()))
    val changedUser = ada.copy(scopes = PermissionScopes.empty)
    val (restored, _) = receiveSnapshot(app, removed, AuthorizedViewer.Admitted(changedUser, ()))
    assertEquals(removed.actor, None)
    assertEquals(removed.authContext, Some(()))
    assertEquals(restored.actor, Some(changedUser))
    assertEquals(restored.authContext, Some(()))

  test("session-tagged app and query callbacks cannot affect a replacement identity"):
    val app = new TestApp()
    val before = model()
    val reset = before.copy(
      sync = ClientSync
        .transition(
          before.sync,
          before.sync.session,
          ClientSync.Event.SessionChanged(SyncIdentity.of(None))
        )
        .state,
      pageEpoch = before.pageEpoch + 1
    )
    val (afterApp, _) =
      app.update(reset)(Msg.Session(before.sync.session, Msg.App(AppMsg.Increment)))
    val (afterQuery, _) = app.update(afterApp)(Msg.QueryResolved(before.pageEpoch, _ => Page.About))
    val (afterUnauthorized, _) =
      app.update(afterQuery)(Msg.Session(before.sync.session, Msg.Unauthorized()))
    assertEquals(afterUnauthorized.sync, afterQuery.sync)
    assertEquals(afterApp.appState, before.appState)
    assertEquals(afterQuery.page, before.page)

  test("logout clears the whole projection and rejects in-flight callbacks"):
    val app = new TestApp(initialPage = profile)
    BootBrowser.run(Some("user-ada")): browser =>
      for
        (booted, messages) <- browser.boot(app)
        signedIn <- browser.deliverAll(app, booted, messages)
        _ = browser.openedAt("/profile?tab=history")
        (loggedOut, logoutMessages) <- browser.deliver(
          app,
          signedIn.copy(appState = 4),
          List(Msg.Page(signedIn.pageEpoch, PageMsg.SignOut))
        )
        settled <- browser.deliverAll(app, loggedOut, logoutMessages)
        (late, _) <- browser.deliver(
          app,
          settled,
          List(
            Msg.Session(signedIn.sync.session, Msg.App(AppMsg.Increment)),
            Msg.Session(
              signedIn.sync.session,
              Msg.Sync(
                ClientSync.Event.Succeeded(
                  SyncCommandResponse(
                    AuthorizedUpdate.Snapshot(signedIn.sync.confirmed.get),
                    CommandReceipt(
                      ClientReqId("late"),
                      TxnId("late"),
                      DbPatch.empty(EventId("cursor")),
                      Nil
                    )
                  )
                )
              )
            )
          )
        )
      yield
        assertEquals(browser.storedIdentity, None)
        assertEquals(browser.href, "http://app.test/auth/login")
        assertEquals(late.sync.confirmed, None)
        assertEquals(late.sync.requests.size, 0)
        assertEquals(late.actor, None)
        assertEquals(late.appState, 0)

  test("socket loss during rebase executes the reducer's HTTP fallback"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      for
        (booted, messages) <- browser.boot(app)
        synced <- browser.deliverAll(app, booted, messages)
        socket <- inertSocket()
        generation = synced.sync.generation.next
        attempt = synced.socketAttempt
        recovering = synced.copy(
          link = open(attempt.value, socket, Heartbeat.AwaitingPong(Instant.EPOCH)),
          sync = synced.sync.copy(
            socket = Some(
              ClientSync.ActiveSocket
                .Connected(attempt, CoverState.empty, Set.empty, Set.empty)
            ),
            generation = generation,
            phase = ClientSync.Phase.Recovering(
              generation,
              ClientSync.RecoveryChannel.Socket(attempt),
              Vector.empty,
              ClientSync.RecoveryRequest(Set.empty, Set.empty, Set.empty)
            )
          )
        )
        (restarted, produced) <- browser.deliver(
          app,
          recovering,
          List(Msg.Link(ServerLink.TimerFired(pongDeadline(attempt.value))))
        )
        recovered <- browser.deliverAll(app, restarted, produced)
        requests <- browser.dbRequests
      yield
        assertEquals(requests, 2)
        assertEquals(recovered.sync.phase, ClientSync.Phase.Ready)
        assertEquals(recovered.sync.confirmed.get.viewer, AuthorizedViewer.Anonymous(()))
        assert(recovered.hasConfirmedView)

  private val revisionA = ContentRevision.parse("a" * 64).get
  private val revisionB = ContentRevision.parse("b" * 64).get

  private def ptBrPayload(connecting: String): I18nPayload =
    I18nPayload(
      Locale.PtBr,
      Catalog(
        Locale.PtBr,
        Map(FrameworkCopy.connecting.key -> CatalogEntry.Text(connecting)),
        Map.empty
      )
    )

  private def mismatchedPlaceholder(payload: I18nPayload): I18nPayload =
    payload.copy(catalog =
      payload.catalog.copy(messages =
        payload.catalog.messages.updated("Hello {name}", CatalogEntry.Text("Olá {other}"))
      )
    )

  private def storedBody(revision: ContentRevision, payload: I18nPayload): String =
    StoredI18nPayload(revision, payload).asJson.noSpaces

  private def storedPayload(browser: BootBrowser): Option[StoredI18nPayload] =
    browser.storedI18n.flatMap(body => io.circe.parser.decode[StoredI18nPayload](body).toOption)

  test("a protected boot with the stored catalog the index declares opens without fetching it"):
    val app = new TestApp(initialPage = profile)
    val i18n = BootI18n(
      served = Some(I18nBootstrap(Locale.PtBr, revisionA)),
      stored = Some(storedBody(revisionA, ptBrPayload("Conectando (salvo)"))),
      answer = I18nAnswer.Serves(ptBrPayload("Conectando (rede)"), Some(s"\"${revisionA.value}\""))
    )
    BootBrowser.run(Some("user-ada"), i18n = i18n): browser =>
      for
        (booted, bootMsgs) <- browser.boot(app)
        bootText = t(FrameworkCopy.connecting)
        synced <- browser.deliverAll(app, booted, bootMsgs)
        initsBeforeAuth = initPages(app)
        isLoadingBeforeAuth = isLoadingView(app, synced)
        (resolved, _) <- browser.deliver(app, synced, Nil)
        i18nRequests <- browser.i18nRequests
        authRequests <- browser.authRequests
      yield
        assert(booted.i18nReady)
        assertEquals(bootText, "Conectando (salvo)")
        assertEquals(bootMsgs.filter(isI18nAnswer), Nil)
        assert(synced.hasConfirmedView)
        assertEquals(synced.actor, Some(ada))
        assertEquals(initsBeforeAuth, List(profile))
        assert(!isLoadingBeforeAuth)
        assertEquals(i18nRequests, 0)
        assertEquals(authRequests, 0)
        assertEquals(resolved.actor, Some(ada))
        assertEquals(resolved.page, profile)
        assertEquals(initPages(app), List(profile))
        assert(render(app.view(resolved)).contains("overview"))

  test("a cold boot opens once the fetched catalog settles and stores it under its ETag"):
    val app = new TestApp(initialPage = profile)
    val fetched = ptBrPayload("Conectando (rede)")
    val i18n = BootI18n(
      served = Some(I18nBootstrap(Locale.PtBr, revisionB)),
      answer = I18nAnswer.Serves(fetched, Some(s"\"${revisionB.value}\""))
    )
    BootBrowser.run(Some("user-ada"), i18n = i18n): browser =>
      for
        (booted, bootMsgs) <- browser.boot(app)
        (i18nAnswers, others) = bootMsgs.partition(isI18nAnswer)
        synced <- browser.deliverAll(app, booted, others)
        initsBeforeCatalog = initPages(app)
        isLoadingBeforeCatalog = isLoadingView(app, synced)
        (opened, _) <- browser.deliver(app, synced, i18nAnswers)
        i18nRequests <- browser.i18nRequests
      yield
        assert(!booted.i18nReady)
        assert(synced.hasConfirmedView && !synced.i18nReady)
        assertEquals(synced.actor, Some(ada))
        assertEquals(initsBeforeCatalog, Nil)
        assert(isLoadingBeforeCatalog)
        assertEquals(i18nRequests, 1)
        assert(opened.i18nReady)
        assertEquals(opened.page, profile)
        assertEquals(initPages(app), List(profile))
        assertEquals(t(FrameworkCopy.connecting), "Conectando (rede)")
        assertEquals(storedPayload(browser), Some(StoredI18nPayload(revisionB, fetched)))

  test("an older stored catalog of the served locale opens the page while the current one loads"):
    val app = new TestApp():
      override def viewApp(
          appState: Int,
          db: TypedDb[Any],
          viewer: Viewer,
          authContext: Unit,
          currentUrl: Option[InternalUrl],
          pageContent: Html[AppViewMsg[PageMsg, AppMsg]]
      ): Html[AppViewMsg[PageMsg, AppMsg]] =
        div(text(t(FrameworkCopy.connecting)), pageContent)
    val fetched = ptBrPayload("Conectando (nova)")
    val i18n = BootI18n(
      served = Some(I18nBootstrap(Locale.PtBr, revisionB)),
      stored = Some(storedBody(revisionA, ptBrPayload("Conectando (antiga)"))),
      answer = I18nAnswer.Serves(fetched, Some(s"\"${revisionB.value}-gzip\""))
    )
    BootBrowser.run(None, i18n = i18n): browser =>
      browser.holdI18n()
      for
        (booted, bootMsgs, awaitCatalog) <- browser.bootAwaitingLast(app)
        synced <- browser.deliverAll(app, booted, bootMsgs)
        pageBeforeCatalog = render(app.view(synced))
        initsBeforeCatalog = initPages(app)
        _ <- browser.releaseI18n
        i18nAnswers <- awaitCatalog
        (updated, _) <- browser.deliver(app, synced, i18nAnswers)
      yield
        assert(booted.i18nReady)
        assertEquals(initsBeforeCatalog, List(app.initialPage))
        assert(!isLoadingView(app, synced))
        assert(pageBeforeCatalog.contains("Conectando (antiga)"), pageBeforeCatalog)
        assertEquals(i18nAnswers, List(Msg.I18nLoaded()))
        val pageAfterCatalog = render(app.view(updated))
        assert(pageAfterCatalog.contains("Conectando (nova)"), pageAfterCatalog)
        assert(!pageAfterCatalog.contains("Conectando (antiga)"), pageAfterCatalog)
        assertEquals(initPages(app), List(app.initialPage))
        assertEquals(storedPayload(browser), Some(StoredI18nPayload(revisionB, fetched)))

  test("a stored catalog unusable for the served locale is fetched before the page opens"):
    val fetched = ptBrPayload("Conectando (nova)")
    val older = ptBrPayload("Conectando (antiga)")
    val cases = List(
      "a changed default locale" ->
        BootI18n(Some(I18nBootstrap(Locale.En, revisionA)), Some(storedBody(revisionA, older))),
      "an index without metadata" ->
        BootI18n(None, Some(storedBody(revisionA, older))),
      "a stored catalog naming another locale" ->
        BootI18n(
          Some(I18nBootstrap(Locale.PtBr, revisionA)),
          Some(
            storedBody(revisionA, older.copy(catalog = older.catalog.copy(locale = Locale.En)))
          )
        ),
      "a body stored without a revision" ->
        BootI18n(Some(I18nBootstrap(Locale.PtBr, revisionA)), Some(older.asJson.noSpaces)),
      "an unreadable stored body" ->
        BootI18n(Some(I18nBootstrap(Locale.PtBr, revisionA)), Some("{not json")),
      "a stored catalog with a placeholder its source lacks" ->
        BootI18n(
          Some(I18nBootstrap(Locale.PtBr, revisionA)),
          Some(storedBody(revisionA, mismatchedPlaceholder(older)))
        )
    )
    cases
      .traverse: (situation, i18n) =>
        val app = new TestApp()
        val answered =
          i18n.copy(answer = I18nAnswer.Serves(fetched, Some(s"W/\"${revisionB.value}\"")))
        BootBrowser.use(None, i18n = answered): browser =>
          for
            (booted, bootMsgs) <- browser.boot(app)
            (i18nAnswers, others) = bootMsgs.partition(isI18nAnswer)
            (connected, snapshots) <- browser.deliver(app, booted, others)
            (synced, _) <- browser.deliver(app, connected, snapshots)
            initsBeforeCatalog = initPages(app)
            (opened, _) <- browser.deliver(app, synced, i18nAnswers)
            i18nRequests <- browser.i18nRequests
          yield
            assert(!booted.i18nReady, situation)
            assert(synced.hasConfirmedView && !synced.i18nReady, situation)
            assertEquals(initsBeforeCatalog, Nil, situation)
            assertEquals(i18nRequests, 1, situation)
            assert(opened.i18nReady, situation)
            assertEquals(initPages(app), List(app.initialPage), situation)
            assertEquals(t(FrameworkCopy.connecting), "Conectando (nova)", situation)
            assertEquals(
              storedPayload(browser),
              Some(StoredI18nPayload(revisionB, fetched)),
              situation
            )
      .void
      .unsafeToFuture()

  test("a failed fetch keeps the stored catalog of the served locale, else English"):
    val older = ptBrPayload("Conectando (antiga)")
    val source = FrameworkCopy.connecting.source
    val stale = storedBody(revisionA, older)
    val legacy = older.asJson.noSpaces
    val antiga = "Conectando (antiga)"
    val cases = List(
      ("an unreachable catalog", Locale.PtBr, stale, I18nAnswer.Unreachable, antiga, antiga),
      ("a failing catalog response", Locale.PtBr, stale, I18nAnswer.Missing, antiga, antiga),
      (
        "a stored catalog of another locale",
        Locale.En,
        stale,
        I18nAnswer.Unreachable,
        source,
        source
      ),
      (
        "an invalid stored catalog",
        Locale.PtBr,
        storedBody(revisionA, mismatchedPlaceholder(older)),
        I18nAnswer.Missing,
        source,
        source
      ),
      (
        "a catalog stored without a revision",
        Locale.PtBr,
        legacy,
        I18nAnswer.Unreachable,
        source,
        antiga
      ),
      (
        "a catalog of another locale stored without a revision",
        Locale.En,
        legacy,
        I18nAnswer.Unreachable,
        source,
        source
      ),
      (
        "an invalid catalog stored without a revision",
        Locale.PtBr,
        mismatchedPlaceholder(older).asJson.noSpaces,
        I18nAnswer.Unreachable,
        source,
        source
      )
    )
    cases
      .traverse: (situation, servedLocale, body, answer, whileFetching, expected) =>
        val app = new TestApp()
        val i18n = BootI18n(Some(I18nBootstrap(servedLocale, revisionB)), Some(body), answer)
        BootBrowser.use(None, i18n = i18n): browser =>
          for
            synced <- browser.bootSynced(app)
            copyWhileFetching <- browser.copyWhileI18nFetches
          yield
            assertEquals(copyWhileFetching, List(whileFetching), situation)
            assert(synced.i18nReady, situation)
            assertEquals(t(FrameworkCopy.connecting), expected, situation)
            assertEquals(browser.storedI18n, Some(body), situation)
            assertEquals(initPages(app), List(app.initialPage), situation)
      .void
      .unsafeToFuture()

  test("a failed fetch behind an index without metadata opens in English"):
    val app = new TestApp()
    val i18n = BootI18n(
      served = None,
      stored = Some(ptBrPayload("Conectando (antiga)").asJson.noSpaces),
      answer = I18nAnswer.Unreachable
    )
    BootBrowser.run(None, i18n = i18n): browser =>
      for
        synced <- browser.bootSynced(app)
        i18nRequests <- browser.i18nRequests
      yield
        assertEquals(i18nRequests, 1)
        assert(synced.i18nReady)
        assertEquals(t(FrameworkCopy.connecting), FrameworkCopy.connecting.source)

  test("a current stored catalog with pending translations opens without fetching it"):
    val app = new TestApp()
    val saved = ptBrPayload("Conectando (salvo)")
    val withPending = saved.copy(catalog =
      saved.catalog.copy(messages =
        saved.catalog.messages ++ Map(
          "Save" -> CatalogEntry.Pending,
          "Delete" -> CatalogEntry.Text("")
        )
      )
    )
    val i18n = BootI18n(
      served = Some(I18nBootstrap(Locale.PtBr, revisionA)),
      stored = Some(storedBody(revisionA, withPending)),
      answer = I18nAnswer.Unreachable
    )
    BootBrowser.run(None, i18n = i18n): browser =>
      for
        (booted, _) <- browser.boot(app)
        i18nRequests <- browser.i18nRequests
      yield
        assert(booted.i18nReady)
        assertEquals(i18nRequests, 0)
        assertEquals(t(FrameworkCopy.connecting), "Conectando (salvo)")

  test("a fetched catalog without an ETag is installed but not stored"):
    val app = new TestApp()
    val i18n = BootI18n(
      served = Some(I18nBootstrap(Locale.PtBr, revisionB)),
      answer = I18nAnswer.Serves(ptBrPayload("Conectando (rede)"), None)
    )
    BootBrowser.run(None, i18n = i18n): browser =>
      browser
        .bootSynced(app)
        .map: synced =>
          assert(synced.i18nReady)
          assertEquals(t(FrameworkCopy.connecting), "Conectando (rede)")
          assertEquals(browser.storedI18n, None)
          assertEquals(initPages(app), List(app.initialPage))

  test("failing storage boots from the fetched catalog"):
    val app = new TestApp(initialPage = profile)
    val i18n = BootI18n(
      served = Some(I18nBootstrap(Locale.PtBr, revisionA)),
      stored = Some(storedBody(revisionA, ptBrPayload("Conectando (salvo)"))),
      answer = I18nAnswer.Serves(ptBrPayload("Conectando (rede)"), Some(s"\"${revisionA.value}\"")),
      isStorageFailing = true
    )
    BootBrowser.run(Some("user-ada"), i18n = i18n): browser =>
      for
        synced <- browser.bootSynced(app)
        (resolved, _) <- browser.deliver(app, synced, Nil)
        i18nRequests <- browser.i18nRequests
        authRequests <- browser.authRequests
      yield
        assertEquals(i18nRequests, 1)
        assertEquals(authRequests, 0)
        assert(synced.i18nReady)
        assertEquals(t(FrameworkCopy.connecting), "Conectando (rede)")
        assertEquals(resolved.page, profile)
        assertEquals(initPages(app), List(profile))

  test("I18nLoaded guards an entity missing after deferred initPage redirects"):
    val app = new MissingSubjectInitApp()
    val before = model(
      page = Page.Room("room-9", "player-2", RoomModel("room"))
    ).copy(i18nReady = false)
    val (next, command) = app.update(before)(Msg.I18nLoaded())
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.RoomPreview("fallback", RoomModel("preview")))
        assertEquals(next.pageEpoch, 2)
        assertEquals(pushedUrls, List("./room-previews/fallback"))
      }
      .unsafeToFuture()

  test("presence recovery guards an entity missing after its navigation initializes"):
    val app = new MissingSubjectInitApp():
      override def presenceRejected[M](page: Page[M]): Option[Out[M]] = page match
        case Page.Home(pageModel) =>
          Some(
            (
              pageModel,
              PageEffect.Navigate(routes.urlFor[Page.Room]("room-9", "player-2"))
            )
          )
        case _ => None
    val (next, command) =
      app.update(model())(Msg.WsMessage(socketAttempt(0), presenceRejectedFrame))
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.RoomPreview("fallback", RoomModel("preview")))
        assertEquals(next.pageEpoch, 3)
        assertEquals(pushedUrls, List("./room-previews/fallback"))
      }
      .unsafeToFuture()

  test("an entity fallback preserves a pending NativePage navigation"):
    val missingSubject = RefTo[NavigationSubject]("missing-subject")
    val app = new TestApp():
      override def presenceRejected[M](page: Page[M]): Option[Out[M]] = page match
        case Page.Subject(_, pageModel) =>
          Some((pageModel, PageEffect.Navigate(NativePage.People)))
        case _ => None
    val before = model(page = Page.Subject(missingSubject, RoomModel("missing")))
    val (next, command) =
      app.update(before)(Msg.WsMessage(socketAttempt(0), presenceRejectedFrame))

    executeWithBrowserNavigation("/apps/app-123/", command)
      .map { navigation =>
        assertEquals(next.page, Page.Room("fallback", "system", RoomModel("fallback")))
        assertEquals(navigation.pushedUrls, Nil)
        assertEquals(navigation.assignedUrls, List("/apps/app-123/auth/people"))
      }
      .unsafeToFuture()

  test("an update navigation followed by an initPage redirect pushes only its final URL"):
    val app = new TestApp():
      override def initPage(
          page: Page[Any]
      ): PageEffect[PageMsg, Any, Unit] =
        reached = reached :+ Reached.InitPage(page)
        page match
          case Page.Room(roomId, _, _) =>
            PageEffect.Navigate(routes.urlFor[Page.RoomPreview](roomId))
          case _ => PageEffect.None

    val (next, command) = app.update(model(pageEpoch = 4))(Msg.Page(4, PageMsg.GoToRoom))
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.RoomPreview("room-9", RoomModel("preview")))
        assertEquals(next.pageEpoch, 6)
        assertEquals(pushedUrls, List("./room-previews/room-9"))
      }
      .unsafeToFuture()

  test("an initPage redirect to an unrouted link pushes only the 404 URL"):
    val app = new TestApp():
      override def initPage(page: Page[Any]): PageEffect[PageMsg, Any, Unit] = page match
        case Page.Room(_, _, _) =>
          PageEffect.Navigate(foreignRoutes.urlFor[ForeignPage.Elsewhere]("nowhere"))
        case _ => PageEffect.None

    val (next, command) = app.update(model(pageEpoch = 4))(Msg.Page(4, PageMsg.GoToRoom))
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.notFound, Some("/elsewhere/nowhere"))
        assertEquals(pushedUrls, List("./elsewhere/nowhere"))
      }
      .unsafeToFuture()

  test("cyclic initPage redirects stop on the last distinct page and push it once"):
    val app = new TestApp():
      override def initPage(
          page: Page[Any]
      ): PageEffect[PageMsg, Any, Unit] =
        reached = reached :+ Reached.InitPage(page)
        page match
          case Page.Room(roomId, _, _) =>
            PageEffect.Navigate(routes.urlFor[Page.RoomPreview](roomId))
          case Page.RoomPreview(roomId, _) =>
            PageEffect.Navigate(routes.urlFor[Page.Room](roomId, "player-2"))
          case _ => PageEffect.None

    val (next, command) = app.update(model())(Msg.Page(0, PageMsg.GoToRoom))
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.RoomPreview("room-9", RoomModel("preview")))
        assertEquals(next.pageEpoch, 2)
        assertEquals(pushedUrls, List("./room-previews/room-9"))
        assertEquals(
          app.reached.collect { case entry: Reached.InitPage => entry },
          List(
            Reached.InitPage(Page.Room("room-9", "player-2", RoomModel("room"))),
            Reached.InitPage(Page.RoomPreview("room-9", RoomModel("preview")))
          )
        )
      }
      .unsafeToFuture()

  test("an entity fallback and its initPage redirect push only the final URL"):
    val app = new TestApp():
      override def initPage(
          page: Page[Any]
      ): PageEffect[PageMsg, Any, Unit] = page match
        case Page.Room(roomId, _, _) =>
          PageEffect.Navigate(routes.urlFor[Page.RoomPreview](roomId))
        case _ => PageEffect.None

    val missingSubject = RefTo[NavigationSubject]("missing-subject")
    val before = model(
      page = Page.Subject(missingSubject, RoomModel("missing")),
      pageEpoch = 4
    )
    val errors = List(OperationError.Form("GONE", TestMessages.text("gone")))
    val (next, command) =
      app.update(withPending(before, ClientReqId("unknown").value))(
        commandRejected(ClientReqId("unknown").value, errors)
      )
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.RoomPreview("fallback", RoomModel("preview")))
        assertEquals(next.pageEpoch, 6)
        assertEquals(pushedUrls, List("./room-previews/fallback"))
      }
      .unsafeToFuture()

  test("an initPage redirect to a missing entity defers history until its fallback settles"):
    val missingSubject = RefTo[NavigationSubject]("missing-subject")
    val app = new TestApp():
      override def initPage(
          page: Page[Any]
      ): PageEffect[PageMsg, Any, Unit] = page match
        case Page.Room("room-9", _, _) =>
          PageEffect.Navigate(routes.urlFor[Page.Subject](missingSubject))
        case Page.Room("fallback", _, _) =>
          PageEffect.Navigate(routes.urlFor[Page.RoomPreview]("fallback"))
        case _ => PageEffect.None

    val (next, command) = app.update(model())(Msg.Page(0, PageMsg.GoToRoom))
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.RoomPreview("fallback", RoomModel("preview")))
        assertEquals(next.pageEpoch, 3)
        assertEquals(pushedUrls, List("./room-previews/fallback"))
      }
      .unsafeToFuture()

  test("an entity fallback guards a second missing entity reached during initialization"):
    val firstMissingSubject = RefTo[NavigationSubject]("first-missing")
    val secondMissingSubject = RefTo[NavigationSubject]("second-missing")
    val app = new TestApp(
      missingSubjectFallback = ref => Page.Room(ref.value, "system", RoomModel("fallback"))
    ):
      override def initPage(
          page: Page[Any]
      ): PageEffect[PageMsg, Any, Unit] =
        reached = reached :+ Reached.InitPage(page)
        page match
          case Page.Room(roomId, _, _) if roomId == firstMissingSubject.value =>
            PageEffect.Navigate(routes.urlFor[Page.Subject](secondMissingSubject))
          case _ => PageEffect.None

    val before = model(
      page = Page.Subject(firstMissingSubject, RoomModel("missing")),
      pageEpoch = 4
    )
    val errors = List(OperationError.Form("GONE", TestMessages.text("gone")))
    val (next, command) =
      app.update(withPending(before, ClientReqId("unknown").value))(
        commandRejected(ClientReqId("unknown").value, errors)
      )
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(
          next.page,
          Page.Room(secondMissingSubject.value, "system", RoomModel("fallback"))
        )
        assertEquals(next.pageEpoch, 6)
        assertEquals(pushedUrls, List("./rooms/second-missing/system"))
        assertEquals(
          app.reached.collect { case entry: Reached.InitPage => entry },
          List(
            Reached.InitPage(
              Page.Room(firstMissingSubject.value, "system", RoomModel("fallback"))
            ),
            Reached.InitPage(
              Page.Room(secondMissingSubject.value, "system", RoomModel("fallback"))
            )
          )
        )
      }
      .unsafeToFuture()

  test("an entity fallback initialization cycle stops at the last distinct page"):
    val missingSubject = RefTo[NavigationSubject]("cycle")
    val app = new TestApp(
      missingSubjectFallback = ref => Page.Room(ref.value, "system", RoomModel("fallback"))
    ):
      override def initPage(
          page: Page[Any]
      ): PageEffect[PageMsg, Any, Unit] =
        reached = reached :+ Reached.InitPage(page)
        page match
          case Page.Room(roomId, _, _) =>
            PageEffect.Navigate(routes.urlFor[Page.Subject](RefTo[NavigationSubject](roomId)))
          case _ => PageEffect.None

    val before = model(page = Page.Subject(missingSubject, RoomModel("missing")), pageEpoch = 4)
    val errors = List(OperationError.Form("GONE", TestMessages.text("gone")))
    val (next, command) =
      app.update(withPending(before, ClientReqId("unknown").value))(
        commandRejected(ClientReqId("unknown").value, errors)
      )
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.Room("cycle", "system", RoomModel("fallback")))
        assertEquals(next.pageEpoch, 5)
        assertEquals(pushedUrls, List("./rooms/cycle/system"))
        assertEquals(
          app.reached.collect { case entry: Reached.InitPage => entry },
          List(Reached.InitPage(Page.Room("cycle", "system", RoomModel("fallback"))))
        )
      }
      .unsafeToFuture()

  test("a direct route change without an initPage redirect does not push history"):
    val app = new TestApp()
    val (next, command) = app.update(model())(Msg.RouteChanged("room-previews/room-9"))
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.RoomPreview("room-9", RoomModel("preview")))
        assertEquals(next.pageEpoch, 1)
        assertEquals(pushedUrls, Nil)
      }
      .unsafeToFuture()

  test("a route change before the first snapshot is parked, not resolved against an empty db"):
    val app = new TestApp()
    val (next, cmd) = app.update(model(hasConfirmedView = false))(Msg.RouteChanged("profile"))
    assertEquals(next.pendingRoute, Some("profile"))
    assertEquals(withoutPositions(next.page), Page.Home(HomeModel.init))
    assertEquals(cmd, Cmd.None)

  test("a route change after the snapshot enters the matching page and bumps the epoch"):
    val app = new TestApp()
    val (next, _) =
      app.update(authedModel(Page.Home(HomeModel.init)))(Msg.RouteChanged("profile"))
    assertEquals(next.page, Page.Profile(ProfileModel("overview")))
    assertEquals(next.pageEpoch, 1)

  test("a URL no route owns flips the framework 404 with the offending path"):
    val app = new TestApp()
    val (next, _) = app.update(model())(Msg.RouteChanged("nowhere"))
    assertEquals(next.notFound, Some("/nowhere"))
    assertEquals(next.pageEpoch, 1, "the 404 is a navigation too — stale page Cmds must be dropped")

  test("a refusal body's errors array decodes into the server's typed errors"):
    val body =
      """{"errors":[{"kind":"field","field":"body","code":"TOO_LONG",""" +
        """"message":{"kind":"text","source":"Note is too long"}}]}"""
    assertEquals(
      MarcelTyrianApp.decodeRejection(body, 422).errors,
      List(
        OperationError.Field(
          "body",
          "TOO_LONG",
          TestMessages.text("Note is too long")
        )
      )
    )

  test("a refusal body tells an outdated page, and one without the fact does not"):
    def isOutdatedPage(fact: String) =
      MarcelTyrianApp
        .decodeRejection(s"""{"errors":[{"kind":"defect","code":"INVALID_ARGS"}]$fact}""", 422)
        .isOutdatedPage
    assert(isOutdatedPage(""","isOutdatedPage":true"""))
    assert(!isOutdatedPage(""))

  test("a refusal body with nothing readable falls back to the status as a Message, not text"):
    // The fallback must be a locale-independent value: a string rendered here would freeze the
    // shell's locale into the error and hand the presentation boundary a source no catalog knows.
    val fallback = MarcelTyrianApp.decodeRejection("<html>502 Bad Gateway</html>", 502)
    assertEquals(
      fallback.errors,
      List(
        OperationError.Form(
          "COMMAND_HTTP_ERROR",
          Message(FrameworkCopy.httpStatus, "status" -> 502)
        )
      )
    )

  test("an empty errors array is not a usable refusal — it falls back to the status too"):
    assertEquals(
      MarcelTyrianApp.decodeRejection("""{"errors":[]}""", 503).errors,
      List(
        OperationError
          .Form("COMMAND_HTTP_ERROR", Message(FrameworkCopy.httpStatus, "status" -> 503))
      )
    )

  test("the status fallback renders through the reader's catalog"):
    val messages = marcel.i18n.Messages.of(
      marcel.i18n.Locale.PtBr,
      marcel.i18n.Catalog(
        marcel.i18n.Locale.PtBr,
        Map(FrameworkCopy.httpStatus.key -> marcel.i18n.CatalogEntry.Text("HTTP {status}")),
        Map.empty
      )
    )
    val fallback = MarcelTyrianApp.decodeRejection("not json", 500).errors.head
    assertEquals(messages.render(fallback.message), "HTTP 500")

  test("an unreadable query result carries the decoder's reason as an argument"):
    assertEquals(
      MarcelTyrianApp.badQueryResponse("missing or malformed `result`"),
      OperationError.Form(
        "BAD_QUERY_RESPONSE",
        Message(
          FrameworkCopy.queryResultUnreadable,
          "reason" -> "missing or malformed `result`"
        )
      )
    )

  test("an unreadable query result renders in the reader's language"):
    val messages = marcel.i18n.Messages.of(
      marcel.i18n.Locale.PtBr,
      marcel.i18n.Catalog(
        marcel.i18n.Locale.PtBr,
        Map(
          FrameworkCopy.queryResultUnreadable.key -> marcel.i18n.CatalogEntry
            .Text("Não foi possível ler o resultado da consulta: {reason}")
        ),
        Map.empty
      )
    )
    assertEquals(
      messages(MarcelTyrianApp.badQueryResponse("boom").message),
      "Não foi possível ler o resultado da consulta: boom"
    )

  test("PageModel.replace changes only the model field and preserves every identity field"):
    val room = Page.Room("room-7", "player-3", RoomModel("before"))
    val replaced = PageModel.derived[Page].replace(room, RoomModel("after"))
    assertEquals(replaced, Page.Room("room-7", "player-3", RoomModel("after")))

  test("PageModel.replace preserves the page variant when variants share a model type"):
    val preview = Page.RoomPreview("room-7", RoomModel("before"))
    val replaced = PageModel.derived[Page].replace(preview, RoomModel("after"))
    assertEquals(replaced, Page.RoomPreview("room-7", RoomModel("after")))

  test("PageModel derives stateless Page[Nothing] cases without a synthetic model"):
    assertEquals(Page.About: Page[Any], Page.About)

  test("PageModel derivation rejects a stateful case without a model field"):
    val errors = compileErrors("""
      case class HomeModel(value: String)
      enum Page[+M]:
        case Home(state: HomeModel) extends Page[HomeModel]
      val pageModel = PageModel.derived[Page]
      """)
    assert(errors.contains("has no `model` field"), errors)

  test("PageModel derivation rejects a model field that disagrees with Page[M]"):
    val errors = compileErrors("""
      case class HomeModel(value: String)
      case class RoomModel(value: String)
      enum Page[+M]:
        case Home(model: RoomModel) extends Page[HomeModel]
      val pageModel = PageModel.derived[Page]
      """)
    assert(errors.contains("but its `model` field has type"), errors)

  test("an update cannot return another model type"):
    val errors = compileErrors("""
      case class HomeModel(value: String)
      case class RoomModel(value: String)
      enum Page[+M]:
        case Home(model: HomeModel) extends Page[HomeModel], PublicPage
        case Room(model: RoomModel) extends Page[RoomModel], PublicPage
      enum Msg:
        case Change
      def update[M](page: Page[M] & PublicPage, msg: Msg): M = (page, msg) match
        case (Page.Home(_), Msg.Change) => RoomModel("wrong")
        case (Page.Room(model), Msg.Change) => model
      """)
    assert(errors.contains("Required: M"), errors)

  test("an update cannot return a Page value"):
    val errors = compileErrors("""
      case class HomeModel(value: String)
      enum Page[+M]:
        case Home(model: HomeModel) extends Page[HomeModel], PublicPage
      enum Msg:
        case Change
      def update[M](page: Page[M] & PublicPage, msg: Msg): M = (page, msg) match
        case (Page.Home(model), Msg.Change) => Page.Home(model)
      """)
    assert(errors.contains("Required: M"), errors)

  test("a confirmation cannot return another model type"):
    val errors = compileErrors("""
      case class HomeModel(value: String)
      case class RoomModel(value: String)
      enum Page[+M]:
        case Home(model: HomeModel) extends Page[HomeModel]
        case Room(model: RoomModel) extends Page[RoomModel]
      def commandConfirmed[M](page: Page[M]): Option[M] = page match
        case Page.Home(_) => Some(RoomModel("wrong"))
        case Page.Room(model) => Some(model)
      """)
    assert(errors.contains("Required: M"), errors)

  test("a confirmation cannot return a Page value"):
    val errors = compileErrors("""
      case class HomeModel(value: String)
      enum Page[+M]:
        case Home(model: HomeModel) extends Page[HomeModel]
      def commandConfirmed[M](page: Page[M]): Option[M] = page match
        case Page.Home(model) => Some(Page.Home(model))
      """)
    assert(errors.contains("Required: M"), errors)

  test("navigation rejects a page value at compile time"):
    val errors = compileErrors("""
      case class HomeModel(value: String)
      enum Page[+M]:
        case Home(model: HomeModel) extends Page[HomeModel]
      val out: PageEffect[PageMsg, Any, Unit] = PageEffect.Navigate(Page.Home(HomeModel("x")))
      """)
    assert(
      errors.contains("PageEffect.Navigate takes AppRoutes.table.urlFor[Page.X]"),
      errors
    )

  test("PageEffect.Run rejects a command with the wrong page message type"):
    val errors = compileErrors("""
      import cats.effect.IO
      import tyrian.Cmd
      enum LocalMsg:
        case Loaded
      enum OtherMsg:
        case Finished
      val command: Cmd[IO, OtherMsg] = Cmd.emit(OtherMsg.Finished)
      val effect: PageEffect[LocalMsg, Any, Unit] = PageEffect.Run(command)
      """)
    assert(errors.nonEmpty, errors)

  test("PageEffect.Navigate to an entity route whose row is missing lands on onMissing"):
    val missingSubject = RefTo[NavigationSubject]("gone")
    val app = new TestApp(
      missingSubjectFallback = ref => Page.Room(ref.value, "system", RoomModel("fallback"))
    ):
      override def initPage(page: Page[Any]): PageEffect[PageMsg, Any, Unit] = page match
        case Page.About => PageEffect.Navigate(routes.urlFor[Page.Subject](missingSubject))
        case _ => PageEffect.None

    val (next, command) = app.update(model())(Msg.RouteChanged("about"))
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.page, Page.Room("gone", "system", RoomModel("fallback")))
        assertEquals(pushedUrls, List("./rooms/gone/system"))
      }
      .unsafeToFuture()

  enum ForeignPage:
    case Elsewhere(slug: String)
    case Pair(first: String, second: String)

  private val foreignRoutes = Routes[ForeignPage](
    Route[ForeignPage.Elsewhere]("/elsewhere" / arg[String])(ForeignPage.Elsewhere(_))(_.slug),
    Route[ForeignPage.Pair]("/" / arg[String] / arg[String])(ForeignPage.Pair(_, _))(pair =>
      (pair.first, pair.second)
    )
  )

  private val serverPathUrl: InternalUrl = foreignRoutes.urlFor[ForeignPage.Pair]("auth", "login")

  test("PageEffect.Navigate to a typed URL under a server path loads that document"):
    val app = new TestApp():
      override def initPage(page: Page[Any]): PageEffect[PageMsg, Any, Unit] = page match
        case Page.About => PageEffect.Navigate(serverPathUrl)
        case _ => PageEffect.None

    val (next, command) = app.update(model())(Msg.RouteChanged("about"))
    executeWithBrowserNavigation("/apps/app-123/", command)
      .map { navigation =>
        assertEquals(next.page, Page.About)
        assertEquals(navigation.pushedUrls, Nil)
        assertEquals(navigation.assignedUrls, List("/apps/app-123/auth/login"))
      }
      .unsafeToFuture()

  test("a typed link under a server path is followed by the browser"):
    val serverPathLink: Html[Unit] = Link(serverPathUrl)(text("Entrar"))
    assertEquals(anchorsOf(render(serverPathLink)), List("""href="auth/login">Entrar</a>"""))
    assertEquals(eventsOf(serverPathLink), Set.empty[String])

  test("PageEffect.Navigate to a link no route of the app opens shows the 404 at its URL"):
    val app = new TestApp():
      override def initPage(page: Page[Any]): PageEffect[PageMsg, Any, Unit] = page match
        case Page.About =>
          PageEffect.Navigate(foreignRoutes.urlFor[ForeignPage.Elsewhere]("nowhere"))
        case _ => PageEffect.None

    val (next, command) = app.update(model())(Msg.RouteChanged("about"))
    executeWithBrowserHistory(command)
      .map { pushedUrls =>
        assertEquals(next.notFound, Some("/elsewhere/nowhere"))
        assertEquals(pushedUrls, List("./elsewhere/nowhere"))
      }
      .unsafeToFuture()

  private class NavMenuApp extends TestApp():
    override def viewApp(
        appState: Int,
        db: TypedDb[Any],
        viewer: Viewer,
        authContext: Unit,
        currentUrl: Option[InternalUrl],
        pageContent: Html[AppViewMsg[PageMsg, AppMsg]]
    ): Html[AppViewMsg[PageMsg, AppMsg]] =
      val signedInEntries = viewer match
        case Viewer.LoggedIn(_) =>
          List(NavLink(routes.urlFor[Page.Profile], currentUrl)(text("profile")))
        case Viewer.Anonymous => Nil
      div(
        (List(
          NavLink(routes.urlFor[Page.RoomPreview]("room-9"), currentUrl, activeCls = "is-active")(
            text("preview nine")
          ),
          NavLink(routes.urlFor[Page.RoomPreview]("room-1"), currentUrl)(text("preview one")),
          NavLink(
            routes.urlFor[Page.Home],
            currentUrl,
            alsoActiveOn = List(routes.pageCase[Page.RoomPreview])
          )(text("home section")),
          NavLink(routes.urlFor[Page.About.type], currentUrl)(text("about"))
        ) ++ signedInEntries :+ pageContent)*
      )

  private def anchorsOf(rendered: String): List[String] =
    rendered.split("<a ").toList.drop(1)

  test("NavLink marks exactly the current destination, and alsoActiveOn its sections"):
    val app = new NavMenuApp
    val anchors =
      anchorsOf(render(app.view(model(page = Page.RoomPreview("room-9", RoomModel("edited"))))))
    def anchorFor(label: String): String = anchors.find(_.contains(label)).getOrElse(fail(label))
    assert(anchorFor("preview nine").contains("""aria-current="page""""), anchorFor("preview nine"))
    assert(anchorFor("preview nine").contains("is-active"), anchorFor("preview nine"))
    assert(anchorFor("preview nine").contains("""href="./room-previews/room-9""""))
    assert(!anchorFor("preview one").contains("aria-current"), anchorFor("preview one"))
    assert(anchorFor("home section").contains("""aria-current="page""""), anchorFor("home section"))
    assert(!anchorFor("about").contains("aria-current"), anchorFor("about"))

  test("Link renders an internal link as its page path and an absolute URL as written"):
    val app = new TestApp()
    val internal = render(Link(app.routes.urlFor[Page.RoomPreview]("room-9"))(text("room")))
    val external = render(Link(UrlString("https://wa.me/5511999999999"))(text("chat")))
    assert(internal.contains("""href="./room-previews/room-9""""), internal)
    assert(external.contains("""href="https://wa.me/5511999999999""""), external)

  private def eventsOf(link: Html[Unit]): Set[String] =
    Rendering.toVNode(link, _ => (), _ => ()) match
      case VNode.Element(_, data, _) => data.on.keySet
      case other => fail(s"expected an anchor, got $other")

  test("the browser follows an external link itself, so its target and modifier keys apply"):
    val app = new TestApp()
    val external: Html[Unit] = Link(
      UrlString("https://wa.me/5511999999999"),
      attrs = List(target := "_blank")
    )(text("chat"))
    val internal: Html[Unit] = Link(app.routes.urlFor[Page.RoomPreview]("room-9"))(text("room"))
    assertEquals(eventsOf(external), Set.empty[String])
    assertEquals(eventsOf(internal), Set("click"))
    assert(render(external).contains("""target="_blank""""), render(external))

  test("an href in a link's attrs never replaces its destination"):
    val app = new TestApp()
    val internal = render(
      Link(app.routes.urlFor[Page.RoomPreview]("room-9"), attrs = List(href := "/recipes"))(
        text("room")
      )
    )
    val external = render(
      Link(UrlString("https://wa.me/1"), attrs = List(property("href", "/recipes")))(text("chat"))
    )
    assertEquals(anchorsOf(internal), List("""href="./room-previews/room-9">room</a>"""))
    assertEquals(anchorsOf(external), List("""href="https://wa.me/1">chat</a>"""))

  test("an email link opens mailto: and a phone link tel:, both followed by the browser"):
    val email: Html[Unit] = Link(Email.unsafe("Maria%Silva@Example.com"))(text("email"))
    val phone: Html[Unit] = Link(PhoneNumber.unsafe("+55 (11) 99999-9999"))(text("call"))
    assertEquals(
      anchorsOf(render(email)),
      List("""href="mailto:maria%25silva@example.com">email</a>""")
    )
    assertEquals(anchorsOf(render(phone)), List("""href="tel:+5511999999999">call</a>"""))
    assertEquals(eventsOf(email) ++ eventsOf(phone), Set.empty[String])

  test("a download link saves its file under its name, without a click handler"):
    val calendarFile = DownloadFile(
      NonEmptyString.unsafe("agendamento.ics"),
      DownloadContent.Text("BEGIN:VCALENDAR\r\nSUMMARY:Corte & Barba\r\n", TextMediaType.Calendar)
    )
    val download: Html[Unit] = Link(calendarFile)(text("Baixar .ics"))
    assertEquals(
      anchorsOf(render(download)),
      List(
        "href=\"data:text/calendar;charset=utf-8," +
          "BEGIN%3AVCALENDAR%0D%0ASUMMARY%3ACorte%20%26%20Barba%0D%0A\" " +
          "download=\"agendamento.ics\">Baixar .ics</a>"
      )
    )
    assertEquals(eventsOf(download), Set.empty[String])

  test("a text download replaces a lone surrogate instead of failing the render"):
    val cutEmoji = DownloadFile(
      NonEmptyString.unsafe("nota.txt"),
      DownloadContent.Text("ok \uD83D", TextMediaType.PlainText)
    )
    assertEquals(
      anchorsOf(render(Link(cutEmoji)(text("nota")))),
      List("href=\"data:text/plain;charset=utf-8,ok%20%3F\" download=\"nota.txt\">nota</a>")
    )

  test("a binary download carries its bytes base64-encoded under its media type"):
    val pdfFile = DownloadFile(
      NonEmptyString.unsafe("recibo.pdf"),
      DownloadContent.Bytes(IArray[Byte](0x25, 0x50, 0x44, 0x46, -1), BinaryMediaType.Pdf)
    )
    assertEquals(
      anchorsOf(render(Link(pdfFile)(text("recibo")))),
      List("href=\"data:application/pdf;base64,JVBERv8=\" download=\"recibo.pdf\">recibo</a>")
    )

  test("a stored file reference links to the route that serves it, followed by the browser"):
    val receipt = io.circe.parser
      .decode[StoredFileRef]("\"marcel-uploads/nota fiscal#1.pdf\"")
      .getOrElse(fail("expected a stored file key"))
    val link: Html[Unit] = Link(receipt)(text("nota"))
    assertEquals(
      anchorsOf(render(link)),
      List("href=\"__marcel/files/content/marcel-uploads/nota%20fiscal%231.pdf\">nota</a>")
    )
    assertEquals(eventsOf(link), Set.empty[String])

  test("browser code cannot declare an upload"):
    val errors = compiletime.testing.typeCheckErrors(
      "StoredFileRef.upload(FileContent(\"a.png\", None, Vector.empty))"
    )
    assert(errors.exists(_.message.contains("upload")), errors.toString)

  test("a framework page link loads its document below the app, followed by the browser"):
    val staticHome: Html[Unit] = Link(StaticUrl("/"))(text("Início"))
    val signIn: Html[Unit] = Link(NativePage.Login)(text("Entrar"))
    assertEquals(anchorsOf(render(signIn)), List("""href="auth/login">Entrar</a>"""))
    assertEquals(anchorsOf(render(staticHome)), List("""href="./">Início</a>"""))
    assertEquals(List(signIn, staticHome).flatMap(eventsOf), Nil)

  test("a link to a string URL fails compilation, naming every kind of link"):
    val errors = compiletime.testing.typeCheckErrors("""Link("/recipes")(text("recipes"))""")
    assertEquals(
      errors.map(_.message),
      List(
        "Link takes AppRoutes.table.urlFor[Page.X], StaticUrl(AppPaths.x), UrlString(\"https://...\"), an Email, a PhoneNumber, a NativePage, a StoredFileRef or a DownloadFile, not String."
      )
    )

  test("an external link click loads the URL instead of being dropped"):
    val app = new TestApp()
    val location = Location.External(LocationDetails.fromUrl("https://wa.me/5511999999999"))
    assertEquals(app.router(location), Msg.HardNavigate("https://wa.me/5511999999999"))

  test("on the framework 404 no NavLink is current"):
    val app = new NavMenuApp
    val anchors = anchorsOf(render(app.view(model(notFound = Some("/nope")))))
    assert(anchors.forall(!_.contains("aria-current")), anchors)

  test("the framework 404 links back home to the app's initial page"):
    val app = new TestApp(initialPage = Page.Profile(ProfileModel("overview")))
    val anchors = anchorsOf(render(app.view(model(notFound = Some("/nope")))))
    val homeLink = anchors.find(_.contains("Back to home")).getOrElse(fail(anchors.mkString))
    assert(homeLink.contains("""href="./profile""""), homeLink)

  test("viewApp receives the viewer, so a menu entry can depend on who is signed in"):
    val app = new NavMenuApp
    def labelsFor(appModel: Model[Page[Any], Int, Unit]): List[String] =
      anchorsOf(render(app.view(appModel))).map(_.takeWhile(_ != '<').dropWhile(_ != '>').drop(1))
    val signedIn = model(actor = Some(ada))
    assert(!labelsFor(model()).contains("profile"), labelsFor(model()))
    assert(labelsFor(signedIn).contains("profile"), labelsFor(signedIn))
    assert(labelsFor(signedIn.copy(notFound = Some("/nope"))).contains("profile"))

  for outcome <- List("rejection", "unknown outcome", "dispatch") do
    test(s"$outcome executes recovery effects for another command's waiting receipt"):
      val app = new TestApp():
        override def commandConfirmed[M](
            page: Page[M],
            confirmed: ConfirmedCommand
        ): Option[Out[M]] =
          page match
            case Page.Home(home) =>
              Some((home.copy(greeting = confirmed.clientReqId.value), PageEffect.None))
            case _ => None
      BootBrowser.run(None): browser =>
        for
          (booted, messages) <- browser.boot(app)
          synced <- browser.deliverAll(app, booted, messages)
          pending = overdue(
            withPending(withPending(synced, "first"), "second"),
            ClientReqId("second")
          )
          snapshot = synced.sync.confirmed.get
            .copy(position = PublishedPosition("new-runtime", PublishedRevision.zero.next))
          response = SyncCommandResponse(
            AuthorizedUpdate.Snapshot(snapshot),
            CommandReceipt(ClientReqId("first"), TxnId("first"), DbPatch.empty(EventId("")), Nil)
          )
          waiting = app.update(pending)(Msg.Sync(ClientSync.Event.Succeeded(response)))._1
          ClientSync.Phase.Recovering(generation, _, _, _) = waiting.sync.phase: @unchecked
          failed = app.update(waiting)(Msg.SyncTransportFailed(generation, "unreachable"))._1
          trigger: ShellMsg = outcome match
            case "rejection" => commandRejected("second", List(OperationError.offline))
            case "unknown outcome" =>
              commandAnswered("second", CommandOutbox.Answer.Uncertain)
            case _ => Msg.Page(failed.pageEpoch, PageMsg.SubmitNote("next"))
          (retried, produced) <- browser.deliver(app, failed, List(trigger))
          recovered <- browser.deliverAll(app, retried, produced)
          requests <- browser.dbRequests
        yield
          assertEquals(requests, 2)
          assertEquals(recovered.sync.phase, ClientSync.Phase.Ready)
          assertEquals(greetingOf(recovered.page), "first")
          assertEquals(recovered.sync.requests.contains(ClientReqId("first")), false)

  test("admission loss suppresses protected confirmation navigation and browser work"):
    val hooks = new AtomicReference(List.empty[String])
    val runs = new AtomicReference(List.empty[String])
    val app = new TestApp():
      override def commandConfirmed[M](page: Page[M], confirmed: ConfirmedCommand): Option[Out[M]] =
        page match
          case Page.Profile(value) =>
            hooks.set(hooks.get() :+ confirmed.clientReqId.value)
            Some(
              (
                value,
                PageEffect.Batch(
                  PageEffect.Run(Cmd.SideEffect(IO { runs.set(runs.get() :+ "ran") })),
                  PageEffect.Navigate(routes.urlFor[Page.About.type])
                )
              )
            )
          case _ => None
    BootBrowser.run(Some("user-ada")): browser =>
      for
        (booted, messages) <- browser.boot(app)
        synced <- browser.deliverAll(app, booted, messages)
        _ = browser.openedAt("/profile?tab=history")
        pending = withPending(synced.copy(page = profile), "revoked")
        snapshot = pending.sync.confirmed.get
          .copy(
            position = pending.sync.confirmed.get.position
              .copy(revision = pending.sync.confirmed.get.position.revision.next),
            viewer = AuthorizedViewer.Anonymous(())
          )
        response = SyncCommandResponse(
          AuthorizedUpdate.Snapshot(snapshot),
          CommandReceipt(ClientReqId("revoked"), TxnId("revoked"), DbPatch.empty(EventId("")), Nil)
        )
        (removed, produced) <- browser.deliver(
          app,
          pending,
          List(Msg.Sync(ClientSync.Event.Succeeded(response)))
        )
        settled <- browser.deliverAll(app, removed, produced)
      yield
        assertEquals(hooks.get(), Nil)
        assertEquals(runs.get(), Nil)
        assertEquals(settled.page, profile)
        assertEquals(settled.sync.requests.size, 0)
        assertEquals(browser.href, "http://app.test/auth/login?next=.%2Fprofile%3Ftab%3Dhistory")
        assertEquals(browser.storedIdentity, Some("user-ada"))
        assert(isLoadingView(app, settled))

  test("a queued message before logout side effects cannot restore the old identity"):
    val app = new TestApp(initialPage = profile)
    BootBrowser.run(Some("user-ada")): browser =>
      for
        (booted, messages) <- browser.boot(app)
        synced <- browser.deliverAll(app, booted, messages)
        (loggedOut, logout) = app.update(synced)(Msg.Page(synced.pageEpoch, PageMsg.SignOut))
        queued = app.update(loggedOut)(Msg.NoOp())._1
        produced <- browser.execute(logout)
        settled <- browser.deliverAll(app, queued, produced)
      yield
        assertEquals(queued.sync.session, loggedOut.sync.session)
        assertEquals(queued.sync.identity, SyncIdentity.of(None))
        assertEquals(settled.sync.confirmed, None)
        assertEquals(browser.href, "http://app.test/auth/login")

  for staleSession <- List(true, false) do
    test(s"a discarded allocated socket is disconnected when staleSession=$staleSession"):
      val app = new TestApp()
      BootBrowser.run(None): browser =>
        for
          (booted, messages) <- browser.boot(app)
          synced <- browser.deliverAll(app, booted, messages)
          closes = new AtomicInteger()
          socket <- inertSocket(closes)
          closedBefore = closes.get()
          _ = if !staleSession then browser.setIdentity("replacement")
          current = if staleSession then synced else app.update(synced)(Msg.IdentityChanged())._1
          message: ShellMsg = Msg.Session(
            if staleSession then synced.sync.session.next else synced.sync.session,
            Msg.Link(ServerLink.SocketEvent.Allocated(synced.socketAttempt, socket))
          )
          (next, command) = app.update(current)(message)
          _ <- browser.execute(command)
        yield
          assertEquals(closes.get(), closedBefore + 1)
          assertEquals(
            next.sync.identity,
            if staleSession then synced.sync.identity else SyncIdentity.of(Some("replacement"))
          )
          assertEquals(next.ws, if staleSession then synced.ws else None)

  for reset <- List("identity", "logout", "unauthorized") do
    test(s"$reset removes the prior session's rendered toast"):
      val app = new TestApp()
      BootBrowser.run(Some("user-ada")): browser =>
        for
          (booted, messages) <- browser.boot(app)
          synced <- browser.deliverAll(app, booted, messages)
          toasted = app.update(synced)(Msg.Page(synced.pageEpoch, PageMsg.Celebrate))._1
          _ = assert(render(app.view(toasted)).contains("Saved"))
          _ = if reset == "identity" then browser.setIdentity("replacement")
          message: ShellMsg = reset match
            case "identity" => Msg.IdentityChanged()
            case "logout" => Msg.Page(toasted.pageEpoch, PageMsg.SignOut)
            case _ => Msg.Unauthorized()
          current = if reset == "logout" then toasted.copy(page = profile) else toasted
          cleared = app.update(current)(message)._1
        yield
          assertEquals(render(app.view(cleared)).contains("Saved"), false)
          assertEquals(cleared.toasts, Nil)

  test("receipt bookkeeping does not claim that a replacement view was adopted"):
    val app = new TestApp()
    val pending = withPending(model(), "waiting")
    val snapshot = pending.sync.confirmed.get
      .copy(position = PublishedPosition("other", PublishedRevision.zero))
    val response = SyncCommandResponse(
      AuthorizedUpdate.Snapshot(snapshot),
      CommandReceipt(ClientReqId("waiting"), TxnId("waiting"), DbPatch.empty(EventId("")), Nil)
    )
    val waiting = app.update(pending)(Msg.Sync(ClientSync.Event.Succeeded(response)))._1
    assertEquals(waiting.sync.confirmed, pending.sync.confirmed)
    assertEquals(
      waiting.sync.requests(ClientReqId("waiting")).success.map(_.receipt.clientReqId),
      Some(ClientReqId("waiting"))
    )

  test("an already removed protected viewer does not repeat the page exit"):
    val app = new TestApp()
    val admitted = authedModel(profile)
    val (removed, _) = receiveSnapshot(app, admitted)
    val (unchanged, command) = app.update(removed)(Msg.Sync(ClientSync.Event.Demand(Set.empty)))
    assertEquals(removed.pageEpoch, admitted.pageEpoch + 1)
    assertEquals(unchanged.pageEpoch, removed.pageEpoch)
    assert(isLoadingView(app, unchanged))
    assertEquals(command, Cmd.None)

  test("only identity storage changes request a session replacement"):
    val app = new TestApp()
    val messages = new AtomicReference(List.empty[ShellMsg])
    val removed = new AtomicBoolean(false)
    val globalThis = js.Dynamic.global.globalThis
    val previousWindow = globalThis.selectDynamic("window")
    val ready = Deferred.unsafe[IO, js.Function1[js.Any, Unit]]
    val fakeWindow = js.Dynamic.literal(
      addEventListener = (
          (_: String, listener: js.Any) =>
            ready
              .complete(listener.asInstanceOf[js.Function1[js.Any, Unit]])
              .void
              .unsafeRunAndForget()
      ): js.Function2[String, js.Any, Unit],
      removeEventListener =
        ((_: String, _: js.Any) => removed.set(true)): js.Function2[String, js.Any, Unit]
    )
    globalThis.updateDynamic("window")(fakeWindow)
    val observe = SubHelper
      .flatten(app.subscriptions(model()))
      .find(_.id == "sync-identity")
      .get
      .asInstanceOf[Sub.Observe[IO, Any, ShellMsg]]
    SubHelper
      .runObserve(observe) {
        case Right(Some(message)) => messages.set(messages.get() :+ message)
        case _ => ()
      }
      .flatMap: (_, cancel) =>
        ready.get.flatMap: listener =>
          IO {
            listener(js.Dynamic.literal(key = "marcel-i18n:/"))
            assertEquals(messages.get(), Nil)
            listener(js.Dynamic.literal(key = "marcel-uid"))
            listener(js.Dynamic.literal(key = null))
            assertEquals(messages.get(), List(Msg.IdentityChanged(), Msg.IdentityChanged()))
          } *> cancel *> IO(assertEquals(removed.get(), true))
      .guarantee(IO(globalThis.updateDynamic("window")(previousWindow)))
      .unsafeToFuture()

  test("shell coverage exposes installed covers and pending hydration until session teardown"):
    val app = new TestApp()
    val confirmedCover: CoveringKey.Row =
      CoveringKey.Row(EntityName("note"), EntityRef("confirmed"))
    val desiredCover: CoveringKey.Row = CoveringKey.Row(EntityName("note"), EntityRef("desired"))
    val hydrationCover: CoveringKey.Row =
      CoveringKey.Row(EntityName("note"), EntityRef("hydrating"))
    val before = model()
    val current = before.copy(sync =
      before.sync.copy(
        confirmed =
          before.sync.confirmed.map(_.copy(covers = CoverState.empty.add(confirmedCover, false))),
        desired = Set(confirmedCover, desiredCover),
        hydration = Map(hydrationCover -> ClientSync.Generation(3))
      )
    )
    assertEquals(current.covers.keys, Set[CoveringKey.Slice](confirmedCover))
    assertEquals(current.hydratingCovers, Set[CoveringKey](hydrationCover))
    val (cleared, _) = app.update(current)(Msg.Unauthorized())
    assertEquals(cleared.covers, CoverState.empty)
    assertEquals(cleared.hydratingCovers, Set.empty[CoveringKey])

  test("an unauthorized response releases the current socket before document navigation"):
    val app = new TestApp()
    BootBrowser.run(Some("user-ada")): browser =>
      for
        (booted, messages) <- browser.boot(app)
        synced <- browser.deliverAll(app, booted, messages)
        closes = new AtomicInteger()
        socket <- inertSocket(closes)
        closedBefore = closes.get()
        current = streaming(synced, synced.socketAttempt.value, socket)
        _ = browser.openedAt("/rooms/r1/p2?tab=chat")
        (cleared, _) <- browser.deliver(app, current, List(Msg.Unauthorized()))
      yield
        assertEquals(closes.get(), closedBefore + 1)
        assertEquals(cleared.ws, None)
        assertEquals(cleared.socketAttempt, current.socketAttempt.next)
        assertEquals(cleared.sync.confirmed, None)
        assertEquals(browser.storedIdentity, None)
        assertEquals(
          browser.href,
          "http://app.test/auth/login?next=.%2Frooms%2Fr1%2Fp2%3Ftab%3Dchat"
        )

  for (location, signIn) <- List(
      "/?tab=history" -> "http://app.test/auth/login?next=.%2F%3Ftab%3Dhistory",
      "/help:faq" -> "http://app.test/auth/login?next=.%2Fhelp%3Afaq",
      "/" -> "http://app.test/auth/login"
    )
  do
    test(s"an unauthorized response at $location signs in toward $signIn"):
      val app = new TestApp()
      BootBrowser.run(Some("user-ada")): browser =>
        for
          (booted, messages) <- browser.boot(app)
          synced <- browser.deliverAll(app, booted, messages)
          _ = browser.openedAt(location)
          _ <- browser.deliver(app, synced, List(Msg.Unauthorized()))
        yield assertEquals(browser.href, signIn)

  test("an unreadable successful command response recovers state without inventing confirmation"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      for
        (booted, messages) <- browser.boot(app)
        synced <- browser.deliverAll(app, booted, messages)
        _ = browser.replyToCommands("{")
        (dispatched, replies) <- browser.deliver(
          app,
          synced,
          List(Msg.Page(synced.pageEpoch, PageMsg.SubmitNote("submitted")))
        )
        id = dispatched.sync.requests.keys.head
        snapshot = withoutLiveResults(dispatched.sync.confirmed.get)
          .copy(commandOutcomes = List(RecoveredCommand.Unknown(id)))
        _ = browser.answerNextWith(
          "__marcel/db",
          200,
          (SyncBootstrap.FullSnapshot(snapshot): SyncBootstrap[Unit]).asJson.noSpaces
        )
        (recovering, recoveryReplies) <- browser.deliver(app, dispatched, replies)
        requestsBefore <- browser.commandRequests
        requests <- browser.dbRequests
        settled <- browser.deliverAll(app, recovering, recoveryReplies)
        requestsAfter <- browser.commandRequests
      yield
        assertEquals(requestsBefore, List(s"__marcel/commands/${AddNoteCommand.name.value}"))
        assertEquals(requestsAfter, requestsBefore)
        assertEquals(requests, 2)
        assertEquals(recovering.link.reachability, Reachability.Reached)
        assertEquals(settled.sync.phase, ClientSync.Phase.Ready)
        assertEquals(
          formOf(recovering.page).formErrors.map(_.message),
          List(Message(FrameworkCopy.commandVerifying))
        )
        assertEquals(formOf(settled.page).submitting, false)
        assertEquals(formOf(settled.page).confirmed, false)
        assert(render(app.view(settled)).contains("hello"))
        assertEquals(
          formOf(settled.page).formErrors.map(error => t(error.message)),
          List(
            t(FrameworkCopy.commandRetryOriginal)
          )
        )

  for operation <- List("command", "query") do
    test(s"a successful in-flight $operation restores the rendered HTTP connection"):
      val app = new TestApp()
      val (form, requestId) = submittedForm
      val offline = unreachable(model(page = Page.Home(HomeModel("retained", form))))
      assert(render(app.view(offline)).contains(t(FrameworkCopy.serverUnavailable)))
      val recovered = operation match
        case "command" => complete(app, offline, requestId.value, DbPatch.empty(EventId("")))._1
        case _ =>
          app
            .update(offline)(
              Msg.QueryResolved(
                offline.pageEpoch,
                _ => Page.Home(HomeModel("query recovered", form))
              )
            )
            ._1
      assertEquals(recovered.status.refusal, None)
      val output = render(app.view(recovered))
      assertEquals(output.contains(t(FrameworkCopy.serverUnavailable)), false)
      assert(output.contains(if operation == "command" then "retained" else "query recovered"))
      if operation == "command" then assertEquals(formOf(recovered.page).confirmed, true)

  test("leaving the originating page fences its successful confirmation hook"):
    val seen = new AtomicReference(List.empty[ClientReqId])
    val app = new TestApp():
      override def commandConfirmed[M](page: Page[M], confirmed: ConfirmedCommand): Option[Out[M]] =
        seen.set(seen.get() :+ confirmed.clientReqId)
        None
    val pending = withPending(model(), "origin")
    val navigated = app.update(pending)(Msg.RouteChanged("about"))._1
    val (settled, _) = complete(app, navigated, "origin", DbPatch.empty(EventId("")))
    assertEquals(settled.page, Page.About)
    assertEquals(settled.sync.requests.size, 0)
    assertEquals(seen.get(), Nil)
    assert(render(app.view(settled)).contains("about"))

  for succeeds <- List(true, false) do
    test(
      s"pending logout fences productive recovery until its owned completion succeeds=$succeeds"
    ):
      val initializations = new AtomicInteger()
      val app = new TestApp(initialPage = profile):
        override def initPage(page: Page[Any]): PageEffect[PageMsg, Any, Unit] =
          val _ = initializations.incrementAndGet()
          PageEffect.None
      BootBrowser.run(Some("user-ada")): browser =>
        for
          (booted, messages) <- browser.boot(app)
          synced <- browser.deliverAll(app, booted, messages)
          beforeRequests <- browser.dbRequests
          beforeInit = initializations.get()
          _ = browser.delayLogout()
          (exiting, logout) = app.update(synced)(Msg.Page(synced.pageEpoch, PageMsg.SignOut))
          pending <- browser.execute(logout).start
          _ <- browser.awaitLogout
          (attempted, recovery) <- browser.deliver(
            app,
            exiting,
            List(
              Msg.Link(ServerLink.Evidence.HttpReached),
              Msg.Session(exiting.sync.session, Msg.Link(ServerLink.Evidence.HttpReached)),
              Msg.Link(ServerLink.Evidence.BrowserWentOffline),
              Msg.Link(ServerLink.Evidence.BrowserWentOnline),
              Msg.Link(ServerLink.TimerFired(pongDeadline(exiting.socketAttempt.value))),
              Msg.Session(
                exiting.sync.session,
                Msg.Link(ServerLink.SocketEvent.Closed(exiting.socketAttempt))
              ),
              Msg.Sync(ClientSync.Event.Recover),
              Msg.IdentityChanged(),
              Msg.I18nLoaded(),
              Msg.Session(exiting.sync.session, Msg.App(AppMsg.Increment)),
              Msg.Page(exiting.pageEpoch, PageMsg.SignOut)
            )
          )
          settled <- browser.deliverAll(app, attempted, recovery)
          afterRequests <- browser.dbRequests
          _ <- browser.finishLogout(succeeds)
          completed <- pending.joinWithNever
          finished <- browser.deliverAll(app, settled, completed)
        yield
          assertEquals(afterRequests, beforeRequests)
          assertEquals(initializations.get(), beforeInit)
          assertEquals(settled.sync.confirmed, None)
          assertEquals(settled.ws, None)
          assertEquals(settled.appState, app.initialAppState)
          assert(isLoadingView(app, settled))
          assertEquals(finished.sync.confirmed, None)
          assertEquals(browser.href, "http://app.test/auth/login")

  test("ordinary errors retain a fixed viewport owner"):
    val app = new TestApp()
    val output = render(app.view(model().copy(error = Some("Action failed"))))
    assert(output.contains("fixed top-0 left-0 right-0 z-50"))
    assert(output.contains("Action failed"))

  test("HTTP recovery keeps the opening socket attempt and drops a late allocation"):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      for
        (booted, messages) <- browser.boot(app)
        synced <- browser.deliverAll(app, booted, messages)
        closes = new AtomicInteger()
        allocated <- inertSocket(closes)
        closedBefore = closes.get()
        generation = ClientSync.Generation(42)
        current = synced.copy(
          link = opening(8, Some(allocated)),
          sync = synced.sync.copy(
            socket = None,
            phase = ClientSync.Phase
              .Recovering(
                generation,
                ClientSync.RecoveryChannel.Http,
                Vector.empty,
                ClientSync.RecoveryRequest(Set.empty, Set.empty, Set.empty)
              )
          )
        )
        (recovered, command) = app.update(current)(
          Msg.Sync(
            ClientSync.Event.Snapshot(
              ClientSync.RecoverySource.Http(generation),
              withoutLiveResults(synced.sync.confirmed.get)
            )
          )
        )
        produced <- browser.execute(command)
        settled <- browser.deliverAll(app, recovered, produced)
        late <- inertSocket(closes)
        beforeLate = closes.get()
        (_, cleanup) = app.update(settled)(
          Msg.Link(ServerLink.SocketEvent.Allocated(socketAttempt(8), late))
        )
        _ <- browser.execute(cleanup)
      yield
        assertEquals(closedBefore, beforeLate)
        assertEquals(closes.get(), beforeLate + 1)
        assertEquals(recovered.link, current.link)
        assertEquals(settled.ws, Some(allocated))

  test("terminal teardown clears presentation and parked page state once"):
    val app = new TestApp()
    val current = model().copy(
      error = Some("old error"),
      pendingProtectedPage = Some(profile),
      pendingRoute = Some("/profile"),
      appState = 9,
      presenceSecret = Some("secret"),
      presenceOnline = Set("subject"),
      lastPresenceRejectMs = 99d
    )
    val (cleared, _) = app.update(current)(Msg.Unauthorized())
    val (again, command) = app.update(cleared)(Msg.Unauthorized())
    assertEquals(cleared.error, None)
    assertEquals(cleared.pendingProtectedPage, None)
    assertEquals(cleared.pendingRoute, None)
    assertEquals(cleared.appState, app.initialAppState)
    assertEquals(cleared.presenceSecret, None)
    assertEquals(cleared.presenceOnline, Set.empty[String])
    assertEquals(cleared.lastPresenceRejectMs, 0d)
    assertEquals(again, cleared)
    assertEquals(command, Cmd.None)

  test("presence rejection cannot call an unavailable protected page after admission removal"):
    val calls = new AtomicInteger()
    val app = new TestApp():
      override def presenceRejected[M](page: Page[M]): Option[Out[M]] =
        val _ = calls.incrementAndGet()
        None
    val (removed, _) =
      receiveSnapshot(app, authedModel(profile).copy(presenceSecret = Some("expired")))
    val (after, command) =
      app.update(removed)(Msg.WsMessage(removed.socketAttempt, presenceRejectedFrame))
    assertEquals(calls.get(), 0)
    assertEquals(after, removed)
    assertEquals(command, Cmd.None)

  test("offline retains the rendered page and online reconnects while accepting writes"):
    inertSocket()
      .map: socket =>
        val app = new TestApp()
        val before = streaming(
          model(page = Page.Home(HomeModel("retained offline", AddNoteCommand.form))),
          0,
          socket
        )
        val offline = withNetworkWindow:
          app.update(before)(Msg.Link(ServerLink.Evidence.BrowserWentOffline))._1
        assert(render(app.view(offline)).contains("retained offline"))
        assert(clue(renderedShellBanner(app, offline)).contains(t(FrameworkCopy.offline)))
        assertEquals(offline.status, ServerLink.Status.Unreachable(ServerLink.Cause.BrowserOffline))
        val online = withNetworkWindow:
          app.update(offline)(Msg.Link(ServerLink.Evidence.BrowserWentOnline))._1
        assert(render(app.view(online)).contains("retained offline"))
        assertEquals(online.status, ServerLink.Status.Reconnecting)
        assertEquals(renderedShellBanner(app, online), "<template></template>")
        val ClientSync.Phase.Recovering(generation, _, _, _) = online.sync.phase: @unchecked
        val recovered = app
          .update(online)(
            Msg.Sync(
              ClientSync.Event.Snapshot(
                ClientSync.RecoverySource.Http(generation),
                withoutLiveResults(before.sync.confirmed.get)
              )
            )
          )
          ._1
        assertEquals(recovered.link.reachability, Reachability.Reached)
        assert(render(app.view(recovered)).contains("retained offline"))
      .unsafeToFuture()

  test("the connection status stays quiet through offline startup and first sync"):
    BootBrowser.run(None): browser =>
      val app = new TestApp()
      for
        _ <- IO(browser.setOnline(false))
        (booted, messages) <- browser.boot(app)
        offline <- browser.deliverAll(app, booted, messages)
        socket <- inertSocket()
        _ <- IO(browser.setOnline(true))
      yield
        assert(!booted.hasConfirmedView)
        assert(clue(renderedShellBanner(app, booted)).contains(t(FrameworkCopy.offline)))
        assertConnectionStatus(app, booted)
        assertConnectionStatus(app, offline)
        val online = app.update(offline)(Msg.Link(ServerLink.Evidence.BrowserWentOnline))._1
        val attempt = online.socketAttempt
        val allocated =
          app.update(online)(Msg.Link(ServerLink.SocketEvent.Allocated(attempt, socket)))._1
        val opened = app.update(allocated)(Msg.Link(ServerLink.SocketEvent.Opened(attempt)))._1
        val snapshot = withoutLiveResults(model().sync.confirmed.get)
        val synced = app
          .update(opened)(
            Msg.WsMessage(attempt, SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(snapshot)))
          )
          ._1
        assertEquals(synced.status, ServerLink.Status.Live)
        assertConnectionStatus(app, synced)
        val lost = app.update(synced)(Msg.Link(ServerLink.Evidence.BrowserWentOffline))._1
        assertConnectionStatus(app, lost, t(FrameworkCopy.connectionLost))

  test("connection loss stays quiet while the first catalog is pending"):
    val app = new TestApp()
    val i18n = BootI18n(served = Some(I18nBootstrap(Locale.PtBr, revisionA)))
    BootBrowser.run(None, i18n = i18n): browser =>
      browser.holdI18n()
      for
        (booted, early, awaitCatalog) <- browser.bootAwaitingLast(app)
        synced <- browser.deliverAll(app, booted, early)
        offline = app.update(synced)(Msg.Link(ServerLink.Evidence.BrowserWentOffline))._1
        _ <- browser.releaseI18n
        i18nAnswers <- awaitCatalog
        (updated, _) <- browser.deliver(app, offline, i18nAnswers)
      yield
        assert(synced.hasConfirmedView)
        assert(isLoadingView(app, synced))
        assertConnectionStatus(app, offline)
        assert(!isLoadingView(app, updated))
        assertConnectionStatus(app, updated)

  test("refreshing an older catalog preserves the announced loss and localizes the restoration"):
    val app = new TestApp()
    val older = ptBrPayload("Conectando (antiga)")
    val newLoss = "Conexão perdida."
    val newRestoration = "Conexão restabelecida."
    val fetched = older.copy(catalog =
      older.catalog.copy(messages =
        older.catalog.messages ++ Map(
          FrameworkCopy.connectionLost.key -> CatalogEntry.Text(newLoss),
          FrameworkCopy.connectionRestored.key -> CatalogEntry.Text(newRestoration)
        )
      )
    )
    val i18n = BootI18n(
      served = Some(I18nBootstrap(Locale.PtBr, revisionB)),
      stored = Some(storedBody(revisionA, older)),
      answer = I18nAnswer.Serves(fetched, Some(s"\"${revisionB.value}\""))
    )
    BootBrowser.run(None, i18n = i18n): browser =>
      browser.holdI18n()
      for
        (booted, early, awaitCatalog) <- browser.bootAwaitingLast(app)
        synced <- browser.deliverAll(app, booted, early)
        offline = app.update(synced)(Msg.Link(ServerLink.Evidence.BrowserWentOffline))._1
        fallback = t(FrameworkCopy.connectionLost)
        _ = assertConnectionStatus(app, offline, fallback)
        _ <- browser.releaseI18n
        i18nAnswers <- awaitCatalog
        (translated, _) <- browser.deliver(app, offline, i18nAnswers)
        socket <- inertSocket()
      yield
        assertEquals(t(FrameworkCopy.connectionLost), newLoss)
        assertNotEquals(fallback, newLoss)
        assertConnectionStatus(app, translated, fallback)
        val reconnecting =
          app.update(translated)(Msg.Link(ServerLink.Evidence.BrowserWentOnline))._1
        val attempt = reconnecting.socketAttempt
        val allocated =
          app.update(reconnecting)(Msg.Link(ServerLink.SocketEvent.Allocated(attempt, socket)))._1
        val opened = app.update(allocated)(Msg.Link(ServerLink.SocketEvent.Opened(attempt)))._1
        val snapshot = withoutLiveResults(synced.sync.confirmed.get)
        val bootstrapped = app
          .update(opened)(
            Msg.WsMessage(attempt, SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(snapshot)))
          )
          ._1
        assertConnectionStatus(app, bootstrapped, fallback)
        val restored = app.update(bootstrapped)(Msg.WsMessage(attempt, SyncServerFrame.Pong))._1
        assertConnectionStatus(app, restored, newRestoration)

  test("the connection status announces one loss and waits for synchronized recovery"):
    inertSocket()
      .map { socket =>
        val app = new TestApp()
        val before = streaming(model(), 0, socket)
        val loss = t(FrameworkCopy.connectionLost)
        val restoration = t(FrameworkCopy.connectionRestored)
        assertConnectionStatus(app, before)
        withNetworkWindow:
          val offline = app.update(before)(Msg.Link(ServerLink.Evidence.BrowserWentOffline))._1
          assertConnectionStatus(app, offline, loss)
          val repeated = app.update(offline)(Msg.Link(ServerLink.Evidence.BrowserWentOffline))._1
          assertConnectionStatus(app, repeated, loss)
          val reconnecting =
            app.update(repeated)(Msg.Link(ServerLink.Evidence.BrowserWentOnline))._1
          assertConnectionStatus(app, reconnecting, loss)
          val attempt = reconnecting.socketAttempt
          val allocated =
            app.update(reconnecting)(Msg.Link(ServerLink.SocketEvent.Allocated(attempt, socket)))._1
          val opened = app.update(allocated)(Msg.Link(ServerLink.SocketEvent.Opened(attempt)))._1
          assertConnectionStatus(app, opened, loss)
          val answered = app.update(opened)(Msg.WsMessage(attempt, SyncServerFrame.Pong))._1
          assertConnectionStatus(app, answered, loss)
          val restored = app
            .update(answered)(
              Msg.WsMessage(
                attempt,
                SyncServerFrame.Bootstrap(
                  SyncBootstrap.FullSnapshot(withoutLiveResults(before.sync.confirmed.get))
                )
              )
            )
            ._1
          assertConnectionStatus(app, restored, restoration)
          assertEquals(connectionStatusKey(app, offline), connectionStatusKey(app, before))
          assertEquals(connectionStatusKey(app, restored), connectionStatusKey(app, before))
          val rerendered = app.update(restored)(Msg.Page(0, PageMsg.SetGreeting("welcome")))._1
          assertConnectionStatus(app, rerendered, restoration)
          val lostAgain =
            app.update(rerendered)(Msg.Link(ServerLink.Evidence.BrowserWentOffline))._1
          assertConnectionStatus(app, lostAgain, loss)
      }
      .unsafeToFuture()

  test("the loss announcement persists until the current stream is confirmed and synchronized"):
    inertSocket()
      .map { socket =>
        val app = new TestApp()
        val before = streaming(model(), 0, socket)
        val graceEnd = ServerLink.Timer(ServerLink.Purpose.GraceEnd, Instant.EPOCH.plusSeconds(20))
        val loss = t(FrameworkCopy.connectionLost)
        withNetworkWindow:
          val grace = withWallClockAt(Instant.EPOCH):
            app.update(before)(Msg.Link(ServerLink.Evidence.HttpFailed))._1
          assertConnectionStatus(app, grace)
          val lost = withWallClockAt(graceEnd.due):
            app.update(grace)(Msg.Link(ServerLink.TimerFired(graceEnd)))._1
          assertConnectionStatus(app, lost, loss)
          assert(clue(renderedShellBanner(app, lost)).contains(t(FrameworkCopy.serverUnavailable)))

          assertEquals(lost.sync.phase, ClientSync.Phase.Ready)
          val earlyAnswer = app.update(lost)(Msg.Link(ServerLink.Evidence.HttpReached))._1
          assertEquals(earlyAnswer.status, ServerLink.Status.Live)
          assertConnectionStatus(app, earlyAnswer, loss)
          val otherAttemptPong = app
            .update(earlyAnswer)(Msg.WsMessage(before.socketAttempt.next, SyncServerFrame.Pong))
            ._1
          assertConnectionStatus(app, otherAttemptPong, loss)
          val currentPong = app
            .update(otherAttemptPong)(Msg.WsMessage(before.socketAttempt, SyncServerFrame.Pong))
            ._1
          assertConnectionStatus(app, currentPong, t(FrameworkCopy.connectionRestored))

          val browserOffline = app.update(lost)(Msg.Link(ServerLink.Evidence.BrowserWentOffline))._1
          assertConnectionStatus(app, browserOffline, loss)
          assert(clue(renderedShellBanner(app, browserOffline)).contains(t(FrameworkCopy.offline)))

          val wakeAt = graceEnd.due.plusSeconds(10)
          val woke = withWallClockAt(wakeAt):
            app.update(lost)(Msg.Link(ServerLink.Evidence.Woke(isBrowserOnline = true)))._1
          assertEquals(woke.status, ServerLink.Status.Live)
          assertConnectionStatus(app, woke, loss)
          assertEquals(renderedShellBanner(app, woke), "<template></template>")

          val retryGraceEnd = ServerLink.Timer(ServerLink.Purpose.GraceEnd, wakeAt.plusSeconds(20))
          val retryLost = withWallClockAt(retryGraceEnd.due):
            app.update(woke)(Msg.Link(ServerLink.TimerFired(retryGraceEnd)))._1
          assertEquals(retryLost.status, lost.status)
          assertConnectionStatus(app, retryLost, loss)

          val rebasing = app.update(retryLost)(Msg.Sync(ClientSync.Event.Recover))._1
          val ClientSync.Phase.Recovering(generation, _, _, _) = rebasing.sync.phase: @unchecked
          val httpReached = app.update(rebasing)(Msg.Link(ServerLink.Evidence.HttpReached))._1
          assertEquals(httpReached.status, ServerLink.Status.Live)
          assertConnectionStatus(app, httpReached, loss)
          val pong = withWallClockAt(retryGraceEnd.due.plusSeconds(1)):
            app.update(rebasing)(Msg.WsMessage(rebasing.socketAttempt, SyncServerFrame.Pong))._1
          assertEquals(pong.status, ServerLink.Status.Live)
          assertConnectionStatus(app, pong, loss)
          val snapshot = withoutLiveResults(before.sync.confirmed.get)
          val restored = app
            .update(pong)(
              Msg.WsMessage(pong.socketAttempt, SyncServerFrame.Rebase(generation.value, snapshot))
            )
            ._1
          assertEquals(restored.sync.phase, ClientSync.Phase.Ready)
          assertConnectionStatus(app, restored, t(FrameworkCopy.connectionRestored))
      }
      .unsafeToFuture()

  test(
    "a cross-tab identity change leaves the outage announced until the replacement view streams"
  ):
    val app = new TestApp()
    BootBrowser.run(None): browser =>
      for socket <- inertSocket()
      yield
        val before = streaming(model(), 0, socket)
        val offline = app.update(before)(Msg.Link(ServerLink.Evidence.BrowserWentOffline))._1
        val loss = t(FrameworkCopy.connectionLost)
        assertConnectionStatus(app, offline, loss)
        browser.setIdentity("replacement")
        val reset = app.update(offline)(Msg.IdentityChanged())._1
        assertEquals(reset.sync.identity, SyncIdentity.of(Some("replacement")))
        assert(!reset.hasConfirmedView)
        assertConnectionStatus(app, reset, loss)
        val reconnecting = app.update(reset)(Msg.Link(ServerLink.Evidence.BrowserWentOnline))._1
        val attempt = reconnecting.socketAttempt
        val allocated =
          app.update(reconnecting)(Msg.Link(ServerLink.SocketEvent.Allocated(attempt, socket)))._1
        val opened = app.update(allocated)(Msg.Link(ServerLink.SocketEvent.Opened(attempt)))._1
        val snapshot = withoutLiveResults(before.sync.confirmed.get)
        val answered = app.update(opened)(Msg.WsMessage(attempt, SyncServerFrame.Pong))._1
        assertConnectionStatus(app, answered, loss)
        val restored = app
          .update(answered)(
            Msg.WsMessage(attempt, SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(snapshot)))
          )
          ._1
        assertConnectionStatus(app, restored, t(FrameworkCopy.connectionRestored))

  test("old HTTP recovery and socket callbacks cannot recover a newer generation"):
    val app = new TestApp()
    val (recovering, _) =
      app.update(model().copy(link = opening(0, None)))(Msg.Sync(ClientSync.Event.Recover))
    val ClientSync.Phase.Recovering(oldGeneration, _, _, _) = recovering.sync.phase: @unchecked
    val (failed, _) = app.update(recovering)(Msg.SyncTransportFailed(oldGeneration, "unreachable"))
    val current = withNetworkWindow:
      val offline = app.update(failed)(Msg.Link(ServerLink.Evidence.BrowserWentOffline))._1
      app.update(offline)(Msg.Link(ServerLink.Evidence.BrowserWentOnline))._1
    assert(current.socketAttempt != recovering.socketAttempt)
    val oldSnapshot = withoutLiveResults(
      recovering.sync.confirmed.get.copy(cursor = EventId("obsolete"))
    )
    val afterHttp = app
      .update(current)(
        Msg.Sync(
          ClientSync.Event.Snapshot(
            ClientSync.RecoverySource.Http(oldGeneration),
            oldSnapshot
          )
        )
      )
      ._1
    val afterSocket =
      app.update(afterHttp)(Msg.WsMessage(recovering.socketAttempt, SyncServerFrame.Pong))._1
    assertEquals(afterSocket.sync.confirmed, current.sync.confirmed)
    assertEquals(afterSocket.sync.phase, current.sync.phase)
    assertEquals(afterSocket.link, current.link)
    assert(render(app.view(afterSocket)).contains("hello"))
    val ClientSync.Phase.Recovering(currentGeneration, _, _, _) = current.sync.phase: @unchecked
    val recovered = app
      .update(afterSocket)(
        Msg.Sync(
          ClientSync.Event.Snapshot(
            ClientSync.RecoverySource.Http(currentGeneration),
            oldSnapshot.copy(cursor = EventId("current"))
          )
        )
      )
      ._1
    assertEquals(recovered.sync.confirmed.get.cursor, EventId("current"))
    assertEquals(recovered.link.reachability, Reachability.Reached)

  for frame <- List("bootstrap", "rebase") do
    test(s"rejected current-attempt $frame preserves presence during a newer rebase"):
      inertSocket()
        .map: socket =>
          val app = new TestApp()
          val connecting = model().copy(link = opening(0, Some(socket)))
          val opened =
            app.update(connecting)(Msg.Link(ServerLink.SocketEvent.Opened(socketAttempt(0))))._1
          val snapshot = withoutLiveResults(opened.sync.confirmed.get)
          val ready = app
            .update(opened)(
              Msg.WsMessage(
                socketAttempt(0),
                SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(snapshot))
              )
            )
            ._1
          val present = app
            .update(ready)(
              Msg.WsMessage(socketAttempt(0), SyncServerFrame.PresenceSnapshot(Set("teammate")))
            )
            ._1
          val recovering = app.update(present)(Msg.Sync(ClientSync.Event.Recover))._1
          val ClientSync.Phase.Recovering(generation, _, _, _) = recovering.sync.phase: @unchecked
          val rejected: SyncServerFrame[Unit] = frame match
            case "bootstrap" => SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(snapshot))
            case _ => SyncServerFrame.Rebase(generation.value - 1, snapshot)
          val after = app.update(recovering)(Msg.WsMessage(socketAttempt(0), rejected))._1
          assertEquals(after.sync.confirmed, present.sync.confirmed)
          assertEquals(after.sync.phase, recovering.sync.phase)
          assertEquals(after.presenceOnline, Set("teammate"))
          assertEquals(after.status, recovering.status)
          assert(render(app.view(after)).contains("hello"))
          val accepted = app
            .update(after)(
              Msg.WsMessage(socketAttempt(0), SyncServerFrame.Rebase(generation.value, snapshot))
            )
            ._1
          assertEquals(accepted.sync.confirmed, Some(snapshot.held))
          assertEquals(accepted.sync.phase, ClientSync.Phase.Ready)
          assertEquals(accepted.presenceOnline, Set.empty[String])
        .unsafeToFuture()

  test("cross-tab logout invalidates the other shell after the cookie response"):
    val app = new TestApp(initialPage = profile)
    BootBrowser.run(Some("user-ada")): browser =>
      for
        (booted, messages) <- browser.boot(app)
        first <- browser.deliverAll(app, booted, messages)
        (otherBoot, otherMessages) <- browser.boot(app)
        other <- browser.deliverAll(app, otherBoot, otherMessages)
        _ = browser.delayLogout()
        (exiting, logout) = app.update(first)(Msg.Page(first.pageEpoch, PageMsg.SignOut))
        pending <- browser.execute(logout).start
        _ <- browser.awaitLogout
        earlyEvents = browser.identityStorageEvents
        during <-
          if earlyEvents > 0 then
            browser
              .deliver(app, other, List(Msg.IdentityChanged()))
              .flatMap((m, ms) => browser.deliverAll(app, m, ms))
          else IO.pure(other)
        _ <- browser.finishLogout(true)
        completed <- pending.joinWithNever
        finished <- browser.deliverAll(app, exiting, completed)
        afterEvents = browser.identityStorageEvents
        recovered <-
          if afterEvents > earlyEvents then
            browser
              .deliver(app, during, List(Msg.IdentityChanged()))
              .flatMap((m, ms) => browser.deliverAll(app, m, ms))
          else IO.pure(during)
      yield
        assertEquals(first.actor, Some(ada))
        assertEquals(other.actor, Some(ada))
        assertEquals(exiting.actor, None)
        assertEquals(finished.actor, None)
        assertEquals(recovered.actor, None)
        assertEquals(recovered.sync.identity, SyncIdentity.of(None))
        assert(recovered.hasConfirmedView)
        assertEquals(browser.storedIdentity, None)
        assertEquals(earlyEvents, 0)
        assertEquals(afterEvents, 1)

  test("obsolete HTTP recovery cannot clear a later rendered offline state"):
    val app = new TestApp()
    withNetworkWindow:
      val initial = model(hasConfirmedView = false)
      val (cold, _) = app.update(initial)(Msg.Sync(ClientSync.Event.Recover))
      val oldest = cold.sync.generation
      val attempt = SocketAttempt.initial
      val (opened, _) = app.update(cold)(Msg.Sync(ClientSync.Event.SocketOpened(attempt)))
      val snapshot = withoutLiveResults(model().sync.confirmed.get)
      val (bootstrapped, _) = app.update(opened)(
        Msg.Sync(ClientSync.Event.Snapshot(ClientSync.RecoverySource.Bootstrap(attempt), snapshot))
      )
      val (closed, _) = app.update(bootstrapped)(Msg.Sync(ClientSync.Event.SocketClosed(attempt)))
      val (second, _) = app.update(closed)(Msg.Sync(ClientSync.Event.Recover))
      val (settled, _) = app.update(second)(
        Msg.Sync(
          ClientSync.Event
            .Snapshot(ClientSync.RecoverySource.Http(second.sync.generation), snapshot)
        )
      )
      val (third, _) = app.update(settled)(Msg.Sync(ClientSync.Event.Recover))
      val failed = unreachable(
        app.update(third)(Msg.SyncTransportFailed(third.sync.generation, "unreachable"))._1
      )
      assert(render(app.view(failed)).contains(t(FrameworkCopy.serverUnavailable)))
      val (obsolete, _) = app.update(failed)(
        Msg.Sync(ClientSync.Event.Snapshot(ClientSync.RecoverySource.Http(oldest), snapshot))
      )
      assertEquals(obsolete.sync.confirmed, failed.sync.confirmed)
      assertEquals(obsolete.link, failed.link)
      assert(render(app.view(obsolete)).contains(t(FrameworkCopy.serverUnavailable)))
      val (retrying, _) = app.update(obsolete)(Msg.Sync(ClientSync.Event.Recover))
      val (recovered, _) = app.update(retrying)(
        Msg.Sync(
          ClientSync.Event
            .Snapshot(ClientSync.RecoverySource.Http(retrying.sync.generation), snapshot)
        )
      )
      assertEquals(recovered.link.reachability, Reachability.Reached)
      assertEquals(recovered.status.refusal, None)
      assert(render(app.view(recovered)).contains("hello"))

  test("old slice demand and delayed drain cannot consume a replacement session's misses"):
    val app = new TestApp(entities = List(summon[EntityDef[DemandNote]]))
    val oldKey: CoveringKey.ByRef =
      CoveringKey.ByRef(EntityName("DemandNote"), "owner", EntityRef("old"))
    val newKey: CoveringKey.ByRef =
      CoveringKey.ByRef(EntityName("DemandNote"), "owner", EntityRef("new"))
    BootBrowser.run(Some("user-ada")): browser =>
      for
        current <- IO(model(actor = Some(ada)))
        _ = app.view(current)
        _ = ClientSlices.recordMiss(oldKey)
        delivered <- browser.execute(app.update(current)(Msg.DrainPageReads())._2)
        _ = ClientSlices.recordMiss(oldKey)
        delayed = app.update(current)(Msg.DrainPageReads())._2
        _ = browser.setIdentity("replacement")
        reset = app.update(current)(Msg.IdentityChanged())._1
        recovered = receiveSnapshot(app, reset)._1
        _ = app.view(recovered)
        _ = ClientSlices.recordMiss(newKey)
        stale <- browser.execute(delayed)
        ignored = (delivered ++ stale).foldLeft(recovered)((state, message) =>
          app.update(state)(message)._1
        )
        _ = assertEquals(ignored.sync.desired, Set.empty[CoveringKey])
        fresh <- browser.execute(app.update(ignored)(Msg.DrainPageReads())._2)
        demanded = fresh.foldLeft(ignored)((state, message) => app.update(state)(message)._1)
      yield
        assertEquals(demanded.sync.desired, Set[CoveringKey](newKey))
        assertEquals(demanded.sync.confirmed.map(_.viewer), recovered.sync.confirmed.map(_.viewer))
        assert(render(app.view(demanded)).contains("hello"))

  test("a page's history read stays pending once its drain demands it"):
    val subject = RefTo[NavigationSubject]("subject-1")
    val app = new TestApp(
      entities = List(summon[EntityDef[NavigationSubject]]),
      historyOf = List(subject)
    )
    val key = CoveringKey.History(summon[EntityDef[NavigationSubject]].name, subject.toRef)
    BootBrowser.run(Some("user-ada")): browser =>
      for
        current <- IO(model(actor = Some(ada)))
        _ = ClientSlices.reset(current.sync.session)
        _ = assert(render(app.view(current)).contains("hello Pending"))
        delivered <- browser.execute(app.update(current)(Msg.DrainPageReads())._2)
        demanded = delivered.foldLeft(current)((state, message) => app.update(state)(message)._1)
      yield
        assertEquals(demanded.sync.desired, Set[CoveringKey](key))
        assert(render(app.view(demanded)).contains("hello Pending"))
        assertEquals(ClientSlices.drain(demanded.sync.session).misses, Nil)

  test("a history the server could not read renders absent with one notice"):
    val subjectDef = summon[EntityDef[NavigationSubject]]
    val failing = RefTo[NavigationSubject]("subject-1")
    val readable = RefTo[NavigationSubject]("subject-2")
    val app = new TestApp(entities = List(subjectDef), historyOf = List(failing, readable))
    def key(ref: RefTo[NavigationSubject]): CoveringKey.History =
      CoveringKey.History(subjectDef.name, ref.toRef)
    val created = HistoryEntry(
      EventId("event-1"),
      TxnId("txn-1"),
      Instant.EPOCH,
      ChangeOrigin.DirectAppend,
      EntityChange.Created(NavigationSubject(readable, Instant.EPOCH, Instant.EPOCH, "kept")),
      Nil
    )
    val position = PublishedPosition("shell", PublishedRevision.zero)
    def holding(current: ShellModel) = current.copy(sync =
      current.sync.copy(histories =
        Map(
          key(failing) -> ClientSync.PositionedHistory(position, HistoryOutcome.Failed),
          key(readable) -> ClientSync.PositionedHistory(
            position,
            HistoryOutcome.Entries(List(HistoryEntryRow.of(subjectDef, created)))
          )
        )
      )
    )
    def drained(current: ShellModel): IO[ShellModel] =
      CmdHelper
        .cmdToTaskList(app.update(current)(Msg.DrainPageReads())._2)
        .sequence
        .map(_.flatten.foldLeft(current)((state, message) => app.update(state)(message)._1))
    def notices(current: ShellModel) =
      current.toasts.filter(_.title == t(FrameworkCopy.pageReadUnavailable))
    val current = holding(model(actor = Some(ada)))
    ClientSlices.reset(current.sync.session)
    val shown = render(app.view(current))
    val scenario = for
      noticed <- drained(current)
      _ = render(app.view(noticed))
      again <- drained(noticed)
    yield
      assert(shown.contains(s"hello Absent ${SliceOne.Found(NonEmptyList.one(created))}"), shown)
      assertEquals(notices(noticed).size, 1)
      assertEquals(again.toasts, noticed.toasts)
      assertEquals(ClientSlices.drain(again.sync.session), ClientSlices.Drained(Nil, Map.empty))
    scenario.unsafeToFuture()

  test("a page read that misses while the socket backs off is fetched over HTTP"):
    val subjectDef = summon[EntityDef[NavigationSubject]]
    val subject = RefTo[NavigationSubject]("subject-1")
    val key: CoveringKey = CoveringKey.History(subjectDef.name, subject.toRef)
    val app = new TestApp(entities = List(subjectDef), historyOf = List(subject))
    BootBrowser.run(None): browser =>
      browser.failNextSnapshots(1)
      for
        failed <- browser.bootSynced(app)
        refusal: ShellMsg = Msg.Session(
          failed.sync.session,
          Msg.Link(ServerLink.SocketEvent.Closed(failed.socketAttempt))
        )
        loaded <- browser.deliverAll(app, failed, List(refusal))
        stranded = loaded.copy(link =
          ServerLink.State(
            Socket.BackingOff(loaded.socketAttempt.next, 2, Instant.EPOCH, BackoffReason.Failed),
            Reachability.Unreachable(ServerLink.Cause.ServerUnreachable)
          )
        )
        before <- browser.bootstrapRequests
        (shown, drains) <- listenForPageReads(app, stranded): received =>
          IO(render(app.view(stranded))).map(_ -> received())
        _ <- browser.deliverAll(app, stranded, drains)
        after <- browser.bootstrapRequests
      yield
        assert(shown.contains("hello Pending"), shown)
        assertEquals(drains, List(Msg.Session(stranded.sync.session, Msg.DrainPageReads())))
        assertEquals(after.drop(before.size).map(_.covers), List(Set(key)))

  test("a page that misses nothing schedules no slice drain"):
    val app = new TestApp(entities = List(summon[EntityDef[NavigationSubject]]))
    observeMisses(app) { (current, received) =>
      IO {
        assert(render(app.view(current)).contains("hello"))
        assertEquals(app.update(current)(Msg.App(AppMsg.Increment))._2, Cmd.None)
        assertEquals(received(), Nil)
      }
    }.unsafeToFuture()

  test("several misses before a drain share one drain and one demand"):
    val app = new TestApp(entities = List(summon[EntityDef[DemandNote]]))
    val keys = List("ada", "grace", "linus").map(owner =>
      CoveringKey.ByRef(EntityName("DemandNote"), "owner", EntityRef(owner))
    )
    observeMisses(app) { (current, received) =>
      for
        _ <- IO(keys.foreach(ClientSlices.recordMiss))
        drains = received()
        _ = assertEquals(drains, List(Msg.Session(current.sync.session, Msg.DrainPageReads())))
        demands <- CmdHelper
          .cmdToTaskList(app.update(current)(drains.head)._2)
          .sequence
          .map(_.flatten)
        demanded = demands.foldLeft(current)((state, message) => app.update(state)(message)._1)
      yield
        assertEquals(demands.size, 1)
        assertEquals(demanded.sync.desired, keys.toSet[CoveringKey])
    }.unsafeToFuture()

  test("a warm cache offers its exact position and installs one HTTP reuse response"):
    val app = new TestApp()
    val position = PublishedPosition("warm", PublishedRevision.zero.next)
    val snapshot = HeldSnapshot(
      position,
      EventId("saved"),
      Map.empty,
      AuthorizedViewer.Anonymous(()),
      CoverState.empty
    )
    val record = SyncCacheRecordV2(
      2,
      SyncIdentity.of(None),
      SyncSchema.hash(Map.empty),
      snapshot,
      CachedPrincipal.Anonymous
    )
    val response: SyncBootstrap[Unit] = SyncBootstrap.ReuseCache(
      position,
      EventId("saved"),
      AuthorizedViewer.Anonymous(()),
      CoverState.empty,
      Map.empty,
      LiveQueryResults.empty,
      Nil
    )
    BootBrowser.run(None, bootstrapReply = Some(response)): browser =>
      for
        (booted, messages) <- browser.boot(app)
        staged: List[ShellMsg] = messages.map {
          case Msg.Session(session, Msg.CacheChecked(_)) =>
            Msg.Session(session, Msg.CacheChecked(Some(record)))
          case other => other
        }
        resolved <- browser.deliverAll(app, booted, staged)
        requests <- browser.dbRequests
        offers <- browser.bootstrapRequests
      yield
        assertEquals(requests, 1)
        assertEquals(offers.map(_.cache), List(Some(SyncCacheProjection.offer(record))))
        assertEquals(resolved.sync.confirmed.get, snapshot)
        assertEquals(resolved.sync.phase, ClientSync.Phase.Ready)
        assertEquals(initPages(app), List(Page.Home(HomeModel.init)))

  test("a stalled cache read releases one authoritative HTTP bootstrap after its bound"):
    val app = new TestApp()
    val globalThis = js.Dynamic.global.globalThis
    val previous = globalThis.selectDynamic("indexedDB")
    val pendingOpen = js.Dynamic.literal()
    val closedConnections = new AtomicInteger()
    val openedTransactions = new AtomicInteger()
    val lateDatabase = js.Dynamic.literal(
      close = (() =>
        val _ = closedConnections.incrementAndGet()
      ): js.Function0[Unit],
      transaction = (
          (_: String, _: String) =>
            val _ = openedTransactions.incrementAndGet()
            throw IllegalStateException("a cancelled read must not start a transaction")
      ): js.Function2[String, String, js.Dynamic]
    )
    val stalled = js.Dynamic.literal(
      open = ((_: String, _: Int) => pendingOpen): js.Function2[String, Int, js.Dynamic]
    )
    (IO(globalThis.updateDynamic("indexedDB")(stalled)) *> BootBrowser.use(
      None,
      i18n = BootI18n()
    ) { browser =>
      for
        (booted, messages) <- browser.boot(app)
        resolved <- browser.deliverAll(app, booted, messages)
        requests <- browser.dbRequests
      yield
        pendingOpen.updateDynamic("result")(lateDatabase)
        val _ = pendingOpen.onsuccess(js.undefined)
        assertEquals(closedConnections.get(), 1)
        assertEquals(openedTransactions.get(), 0)
        assertEquals(requests, 1)
        assertEquals(resolved.cache, MarcelTyrianApp.CachePhase.Settled(None))
        assertEquals(resolved.sync.confirmed.map(_.viewer), Some(AuthorizedViewer.Anonymous(())))
        assertEquals(initPages(app), List(Page.Home(HomeModel.init)))
    }).guarantee(IO {
      SyncCacheRepo.clear()
      globalThis.updateDynamic("indexedDB")(previous)
    }).unsafeToFuture()

  test("recovery offers the current confirmed durable view instead of the historical boot record"):
    val app = new TestApp()
    val old = model().sync.confirmed.get
    val current = old.copy(
      position = old.position.copy(revision = old.position.revision.next),
      cursor = EventId("current")
    )
    val identity = SyncIdentity.of(None)
    val schema = SyncSchema.hash(Map.empty)
    val historical = SyncCacheRecordV2(2, identity, schema, old, CachedPrincipal.Anonymous)
    val expected = SyncCacheRecordV2(2, identity, schema, current, CachedPrincipal.Anonymous)
    val before = model().copy(
      sync = model().sync.copy(confirmed = Some(current)),
      cache = MarcelTyrianApp.CachePhase.Settled(Some(historical))
    )
    BootBrowser.run(None): browser =>
      for
        dispatched <- IO(app.update(before)(Msg.Sync(ClientSync.Event.Recover)))
        _ <- browser.execute(dispatched._2)
        requests <- browser.dbRequests
        offers <- browser.bootstrapRequests
      yield
        assertEquals(requests, 1)
        assertEquals(offers.map(_.cache), List(Some(SyncCacheProjection.offer(expected))))

  test("historical public painting defers app callbacks until a current view is adopted"):
    val app = new TestApp()
    val snapshot = model().sync.confirmed.get
    val record = SyncCacheRecordV2(
      2,
      SyncIdentity.of(None),
      SyncSchema.hash(Map.empty),
      snapshot,
      CachedPrincipal.Anonymous
    )
    val before =
      model(hasConfirmedView = false).copy(cache = MarcelTyrianApp.CachePhase.Settled(Some(record)))
    assert(render(app.view(before)).contains("increment"))
    val (waiting, discarded) = app.update(before)(Msg.App(AppMsg.Increment))
    assertEquals(waiting.appState, 0)
    assertEquals(discarded, Cmd.None)
    assertEquals(initPages(app), Nil)
    val (current, _) = receiveSnapshot(app, waiting)
    val (updated, _) = app.update(current)(Msg.App(AppMsg.Increment))
    assertEquals(updated.appState, 1)

  test("an own team-creation outcome makes its previously missing guarded page reachable"):
    val team = NavigationSubject(
      RefTo[NavigationSubject]("team-created"),
      Instant.EPOCH,
      Instant.EPOCH,
      "Created team"
    )
    val expected: Page[Any] = Page.Subject(team.id, RoomModel("Created team"))
    val app = new TestApp():
      override def commandConfirmed[M](page: Page[M], confirmed: ConfirmedCommand): Option[Out[M]] =
        page match
          case Page.Home(home) =>
            Some((home, PageEffect.Navigate(routes.urlFor[Page.Subject](team.id))))
          case _ => None
    val before = model(actor = Some(ada))
    val (missing, _) = app.update(before)(Msg.RouteChanged("subjects/team-created"))
    assertEquals(missing.page, Page.Room("fallback", "system", RoomModel("fallback")))
    app.reached = Nil
    val row = team.asJson.asObject.get.toMap
    val patch = DbPatch(
      before.sync.confirmed.get.cursor,
      EventId("team-created"),
      Map(MarcelEntity.of[NavigationSubject].name -> Map(team.id.toRef -> row)),
      Map.empty
    )
    val (created, command) = complete(app, before, "create-team", patch)
    executeWithBrowserHistory(command)
      .map { urls =>
        assertEquals(created.page, expected)
        assertEquals(created.actor, Some(ada))
        assertEquals(created.notFound, None)
        assertEquals(created.sync.requests.size, 0)
        assertEquals(initPages(app), List(expected))
        assertEquals(urls, List("./subjects/team-created"))
        assert(render(app.view(created)).contains("Created team"))
      }
      .unsafeToFuture()

  test("joining a team through another session immediately opens its guarded page"):
    val team = NavigationSubject(
      RefTo[NavigationSubject]("team-joined"),
      Instant.EPOCH,
      Instant.EPOCH,
      "Joined team"
    )
    val app = new TestApp()
    val before = model(actor = Some(ada))
    val (missing, _) = app.update(before)(Msg.RouteChanged("subjects/team-joined"))
    assertEquals(missing.page, Page.Room("fallback", "system", RoomModel("fallback")))
    val position = before.sync.confirmed.get.position
    val current = before.copy(sync =
      before.sync.copy(socket =
        Some(
          ClientSync.ActiveSocket
            .Connected(ClientSync.SocketAttempt(0), CoverState.empty, Set.empty, Set.empty)
        )
      )
    )
    val row = team.asJson.asObject.get.toMap
    val update = AuthorizedDelta(
      position,
      position.copy(revision = position.revision.next),
      DbPatch(
        before.sync.confirmed.get.cursor,
        EventId("team-joined"),
        Map(MarcelEntity.of[NavigationSubject].name -> Map(team.id.toRef -> row)),
        Map.empty
      ),
      AuthorizedViewer.Admitted(ada, ()),
      CoverState.empty,
      LiveQueryResults.empty,
      Nil
    )
    val (joined, _) =
      app.update(current)(Msg.WsMessage(SocketAttempt.initial, SyncServerFrame.Update(update)))
    app.reached = Nil
    val (opened, _) = app.update(joined)(Msg.RouteChanged("subjects/team-joined"))
    val expected: Page[Any] = Page.Subject(team.id, RoomModel("Joined team"))
    assertEquals(opened.page, expected)
    assertEquals(opened.actor, Some(ada))
    assertEquals(opened.notFound, None)
    assertEquals(initPages(app), List(expected))
    assert(render(app.view(opened)).contains("Joined team"))

  test("socket reuse retains its offered projection across an own HTTP completion"):
    inertSocket()
      .map { socket =>
        withNetworkWindow {
          val confirmations = new AtomicInteger()
          val app = new TestApp():
            override def commandConfirmed[M](
                page: Page[M],
                confirmed: ConfirmedCommand
            ): Option[Out[M]] =
              val _ = confirmations.incrementAndGet()
              None
          val initial = model(actor = Some(ada))
          val offered = initial.sync.confirmed.get.copy(
            position = PublishedPosition(
              "reuse-race",
              (1 to 10).foldLeft(PublishedRevision.zero)((revision, _) => revision.next)
            )
          )
          val before = initial.copy(
            sync = initial.sync.copy(confirmed = Some(offered)),
            link = opening(0, Some(socket))
          )
          val opened =
            app.update(before)(Msg.Link(ServerLink.SocketEvent.Opened(SocketAttempt.initial)))._1
          val subject =
            NavigationSubject(
              RefTo[NavigationSubject]("newer-row"),
              Instant.ofEpochMilli(1L),
              Instant.ofEpochMilli(1L),
              "newer value"
            )
          val rows = Map(
            MarcelEntity.of[NavigationSubject].name -> Map(
              subject.id.toRef -> subject.asJson.asObject.get.toMap
            )
          )
          val patch = DbPatch(offered.cursor, EventId("own-command"), rows, Map.empty)
          val pending = withPending(opened, "reuse-command")
          val newerPosition = offered.position.copy(revision = offered.position.revision.next)
          val delta = AuthorizedDelta(
            offered.position,
            newerPosition,
            patch,
            AuthorizedViewer.Anonymous(()),
            CoverState.empty,
            LiveQueryResults.empty,
            Nil
          )
          val receipt =
            CommandReceipt(ClientReqId("reuse-command"), TxnId("reuse-command"), patch, Nil)
          val completion: ShellMsg = Msg.Sync(
            ClientSync.Event.Succeeded(SyncCommandResponse(AuthorizedUpdate.Delta(delta), receipt))
          )
          val advanced = app.update(pending)(completion)._1
          assertEquals(confirmations.get(), 1)
          val newer = advanced.sync.confirmed.get
          assertEquals(newer.position, newerPosition)
          assertEquals(newer.rows, rows)
          assertEquals(newer.viewer, AuthorizedViewer.Anonymous(()))
          val reuse: SyncBootstrap[Unit] = SyncBootstrap.ReuseCache(
            offered.position,
            offered.cursor,
            offered.viewer,
            offered.covers,
            Map.empty,
            LiveQueryResults.empty,
            Nil
          )
          val response: ShellMsg =
            Msg.WsMessage(SocketAttempt.initial, SyncServerFrame.Bootstrap(reuse))
          val accepted = app.update(advanced)(response)._1
          assertEquals(accepted.socketAttempt, SocketAttempt.initial)
          assertEquals(accepted.sync.confirmed, Some(newer))
          assertEquals(
            accepted.sync.socket,
            Some(
              ClientSync.ActiveSocket
                .Connected(SocketAttempt.initial, offered.covers, Set.empty, Set.empty)
            )
          )
          assertEquals(accepted.sync.phase, ClientSync.Phase.Ready)
          assertEquals(confirmations.get(), 1)
          assertEquals(accepted.sync.requests.size, 0)
          assert(render(app.view(accepted)).contains("hello"))
          val next = newer.position.copy(revision = newer.position.revision.next)
          val streamedDelta = AuthorizedDelta(
            newer.position,
            next,
            DbPatch.empty(EventId("stream")),
            newer.viewer,
            newer.covers,
            LiveQueryResults.empty,
            Nil
          )
          val streamed = app
            .update(accepted)(
              Msg.WsMessage(SocketAttempt.initial, SyncServerFrame.Update(streamedDelta))
            )
            ._1
          assertEquals(streamed.sync.confirmed.map(_.position), Some(next))
          assertEquals(streamed.sync.confirmed.map(_.rows), Some(rows))
          assertEquals(streamed.actor, None)
          val duplicate = app.update(app.update(streamed)(completion)._1)(response)._1
          assertEquals(duplicate.sync.confirmed, streamed.sync.confirmed)
          assertEquals(duplicate.link, streamed.link)
          assertEquals(confirmations.get(), 1)
        }
      }
      .unsafeToFuture()

  test(
    "anonymous historical unbounded rows render latest and referencing before network validation"
  ):
    val owner = RefTo[NavigationSubject]("historical-owner")
    val note = DemandNote(
      RefTo[DemandNote]("historical-note"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      "cached note",
      owner
    )
    val definition = summon[EntityDef[DemandNote]]
    val app = new TestApp(entities = List(definition)):
      override def viewPublic[M](
          page: Page[M] & PublicPage,
          state: Int,
          db: TypedDb[Any],
          viewer: Viewer,
          context: Unit
      ): Html[PageMsg] =
        val notes = new PartialEntityView[DemandNote](db, definition)
        def label(slice: Slice[DemandNote]): String = slice match
          case Slice.Pending => "pending"
          case Slice.Ready(rows) => rows.map(_.body).mkString(",")
        div(
          text(
            s"latest=${label(notes.latest(1))}; referencing=${label(notes.referencing(_.ownerId, owner))}"
          )
        )
    val cold = model(hasConfirmedView = false).copy(link =
      ServerLink.State(
        Socket.Idle(SocketAttempt.initial),
        Reachability.Unreachable(ServerLink.Cause.BrowserOffline)
      )
    )
    ClientSlices.reset(cold.sync.session)
    val covers = CoverState(
      Set(
        CoveringKey.Latest(definition.name, 1),
        CoveringKey.ByRef(definition.name, "ownerId", owner.toRef)
      )
    )
    val snapshot = HeldSnapshot(
      PublishedPosition("historical", PublishedRevision.zero),
      EventId("saved"),
      Map(definition.name -> Map(note.id.toRef -> note.asJson.asObject.get.toMap)),
      AuthorizedViewer.Anonymous(()),
      covers
    )
    val record = SyncCacheRecordV2(
      2,
      cold.sync.identity,
      SyncSchema.hash(Map(definition.name -> definition)),
      snapshot,
      CachedPrincipal.Anonymous
    )
    val staged = app
      .update(cold.copy(cache = MarcelTyrianApp.CachePhase.Pending))(Msg.CacheChecked(Some(record)))
      ._1
    val output = render(app.view(staged))
    assert(output.contains("latest=cached note; referencing=cached note"), output)
    assertEquals(staged.sync.confirmed, None)
    assertEquals(staged.actor, None)
    assertEquals(initPages(app), Nil)
    val ignored = app.update(staged)(Msg.App(AppMsg.Increment))._1
    assertEquals(ignored.appState, 0)

  test("identity replacement bootstraps without rereading the cleared cache"):
    BootBrowser.run(Some("replacement")): browser =>
      val app = new TestApp()
      val previous = model(actor = Some(ada))
      val old = previous.copy(sync = previous.sync.copy(identity = SyncIdentity.of(Some("prior"))))
      for
        reset <- IO(app.update(old)(Msg.IdentityChanged()))
        messages <- browser.execute(reset._2)
        requests <- browser.dbRequests
        settled <- browser.deliverAll(app, reset._1, messages)
      yield
        assertEquals(reset._1.cache, MarcelTyrianApp.CachePhase.Settled(None))
        assertEquals(reset._1.sync.session, old.sync.session.next)
        assertEquals(messages.collect { case Msg.Session(_, Msg.CacheChecked(_)) => "read" }, Nil)
        assertEquals(requests, 1)
        assertEquals(settled.sync.identity, SyncIdentity.of(Some("replacement")))
        assertEquals(settled.sync.phase, ClientSync.Phase.Ready)

  test("pending cache blocks direct recovery and socket bootstrap until one cache result"):
    inertSocket()
      .flatMap { socket =>
        BootBrowser.use(None, i18n = BootI18n()) { browser =>
          val app = new TestApp()
          val cold = model(hasConfirmedView = false).copy(
            cache = MarcelTyrianApp.CachePhase.Pending,
            link = opening(0, Some(socket))
          )
          val recovering = app.update(cold)(Msg.Sync(ClientSync.Event.Recover))
          val opened =
            app.update(recovering._1)(
              Msg.Link(ServerLink.SocketEvent.Opened(SocketAttempt.initial))
            )
          for
            _ <- browser.execute(recovering._2)
            _ <- browser.execute(opened._2)
            pendingRequests <- browser.dbRequests
            checked <- IO(app.update(opened._1)(Msg.CacheChecked(None)))
            messages <- browser.execute(checked._2)
            settled <- browser.deliverAll(app, checked._1, messages)
            requests <- browser.dbRequests
          yield
            assertEquals(pendingRequests, 0)
            assertEquals(opened._1.sync.socket, None)
            assertEquals(recovering._1.sync.phase, cold.sync.phase)
            assertEquals(requests, 1)
            assertEquals(settled.sync.confirmed.map(_.viewer), Some(AuthorizedViewer.Anonymous(())))
        }
      }
      .unsafeToFuture()

  final case class StockArgs(day: String) derives MarcelCodec
  final case class Stock(count: Int) derives MarcelCodec

  object StockLevel extends LiveQuerySpec[Any, Unit, StockArgs, Unit, Stock]:
    def access: AccessRule[Any, Unit, StockArgs, Unit] = AccessRule.public[Any, StockArgs]

  private val hello = StockLevel.key(StockArgs("hello"))
  private val tuesday = StockLevel.key(StockArgs("tuesday"))
  private val noStockGreeting = ""
  private val crashingGreeting = "boom"

  private class WatchingApp extends TestApp():
    override def viewPublic[M](
        page: Page[M] & PublicPage,
        appState: Int,
        db: TypedDb[Any],
        viewer: Viewer,
        authContext: Unit
    ): Html[PageMsg] =
      page match
        case Page.Home(HomeModel(`crashingGreeting`, _, _, _)) =>
          throw IllegalStateException("page view failed")
        case Page.Home(pageModel) if pageModel.greeting != noStockGreeting =>
          val stock = StockLevel
            .watch(StockArgs(pageModel.greeting))
            .fold("stock pending")(held => s"stock=${held.count}")
          Html.div()(Html.text(stock))
        case _ => Html.div()(Html.text("no stock"))

  private final case class SteppedShell(
      app: WatchingApp,
      model: ShellModel,
      // The Sub pushes through a callback, so steps drain this sink.
      emitted: AtomicReference[List[ShellMsg]],
      queue: List[ShellMsg] = Nil,
      commands: List[Cmd[IO, ShellMsg]] = Nil
  ):
    def update(message: ShellMsg): SteppedShell =
      val (next, command) = app.update(model)(message)
      copy(model = next, commands = commands :+ command).collected

    def replace(next: ShellModel): SteppedShell = copy(model = next)

    def rendered: (SteppedShell, String) =
      val html = render(app.view(model))
      (collected, html)

    def runCommands: IO[SteppedShell] =
      commands
        .flatMap(CmdHelper.cmdToTaskList)
        .sequence
        .map(produced => copy(queue = queue ++ produced.flatten, commands = Nil).collected)

    def deliverQueue: IO[SteppedShell] =
      queue.foldLeft(copy(queue = Nil))(_.update(_)).runCommands

    private def collected: SteppedShell = copy(queue = queue ++ emitted.getAndSet(Nil))

  private def withSteppedShell(
      scenario: (SteppedShell, IO[List[SyncClientFrame]], BootBrowser) => IO[Unit]
  ): Future[Unit] =
    val sentFrames = new AtomicReference(List.empty[String])
    inertSocket(sentFrames = sentFrames)
      .flatMap { socket =>
        BootBrowser.use(None, i18n = BootI18n()) { browser =>
          val app = new WatchingApp
          val start = streaming(model(), 0, socket)
          val emitted = new AtomicReference(List.empty[ShellMsg])
          val observe = SubHelper
            .flatten(app.subscriptions(start))
            .find(_.id == "live-query-reads")
            .get
            .asInstanceOf[Sub.Observe[IO, Any, ShellMsg]]
          observe.observable
            .flatMap(run =>
              run(
                _.toOption
                  .flatMap(observe.toMsg)
                  .foreach(message => emitted.updateAndGet(_ :+ message))
              )
            )
            .flatMap(release =>
              scenario(
                SteppedShell(app, start, emitted),
                IO(decodedFrames(sentFrames.get())),
                browser
              ).guarantee(release.getOrElse(IO.unit))
            )
        }
      }
      .unsafeToFuture()

  private def liveReads(
      readKeys: Set[LiveQueryKey],
      unavailableKeys: Map[LiveQueryKey, LiveQueryUnavailability] = Map.empty,
      session: ClientSync.SessionGeneration = ClientSync.SessionGeneration(0)
  ): ShellMsg =
    Msg.Session(session, Msg.LiveQueryReads(readKeys, unavailableKeys))

  private def setGreeting(greeting: String): ShellMsg = Msg.Page(0, PageMsg.SetGreeting(greeting))

  private def stockUpdate(
      current: ShellModel,
      outcomes: (LiveQueryKey, LiveQueryOutcome)*
  ): ShellMsg =
    val confirmed = current.sync.confirmed.get
    val target = confirmed.position.copy(revision = confirmed.position.revision.next)
    Msg.WsMessage(
      current.socketAttempt,
      SyncServerFrame.Update(
        AuthorizedDelta(
          confirmed.position,
          target,
          DbPatch(confirmed.cursor, EventId(target.revision.toString), Map.empty, Map.empty),
          confirmed.viewer,
          CoverState.empty,
          LiveQueryResults(outcomes.toMap),
          Nil
        )
      )
    )

  private def stockReady(key: LiveQueryKey, count: Int): (LiveQueryKey, LiveQueryOutcome) =
    key -> LiveQueryOutcome.Ready(Stock(count).asJson)

  private def stockFailure(
      key: LiveQueryKey,
      reason: LiveQueryFailure
  ): (LiveQueryKey, LiveQueryOutcome) =
    key -> LiveQueryOutcome.Failure(reason)

  private def watchingWithStock(start: SteppedShell, count: Int): IO[(SteppedShell, String)] =
    start.rendered._1.deliverQueue.map(watched =>
      watched.update(stockUpdate(watched.model, stockReady(hello, count))).rendered
    )

  private def dismissNotice(current: SteppedShell): SteppedShell =
    current.update(Msg.DismissToast(current.model.toasts.head.id))

  private val unavailable = "Part of this page could not be loaded."

  private def notices(rendered: String): Int =
    rendered.split(java.util.regex.Pattern.quote(unavailable), -1).length - 1

  test("a live query reads Pending on its first read and Ready once its result arrives"):
    withSteppedShell: (start, _, _) =>
      val (reported, pending) = start.rendered
      for
        watched <- reported.deliverQueue
        (_, ready) = watched.update(stockUpdate(watched.model, stockReady(hello, 3))).rendered
      yield
        assert(pending.contains("stock pending"), pending)
        assertEquals(reported.queue, List(liveReads(Set(hello))))
        assert(ready.contains("stock=3"), ready)

  test("an app with no @unbounded entity sends Watch for the key its page reads"):
    withSteppedShell: (start, sentFrames, _) =>
      for
        watched <- start.rendered._1.deliverQueue
        frames <- sentFrames
      yield
        assertEquals(frames, List[SyncClientFrame](SyncClientFrame.Watch(hello)))
        assertEquals(watched.model.sync.watchedKeys, Set(hello))

  test("a render after every message and command settled still sends Watch, with no poll"):
    withSteppedShell: (start, sentFrames, _) =>
      for
        ran <- start.update(Msg.App(AppMsg.Increment)).runCommands
        settled <- ran.deliverQueue
        framesBeforeRender <- sentFrames
        (reported, _) = settled.rendered
        _ <- reported.deliverQueue
        frames <- sentFrames
      yield
        assertEquals(settled.queue, Nil)
        assertEquals(framesBeforeRender, Nil)
        assertEquals(reported.queue, List(liveReads(Set(hello))))
        assertEquals(frames, List[SyncClientFrame](SyncClientFrame.Watch(hello)))

  test("an argument change reads Pending until its result and sends Unwatch for the old key"):
    withSteppedShell: (start, sentFrames, _) =>
      for
        (watching, ready) <- watchingWithStock(start, 3)
        (changed, pending) = watching.update(setGreeting("tuesday")).rendered
        rewatched <- changed.deliverQueue
        frames <- sentFrames
        (_, answered) = rewatched
          .update(stockUpdate(rewatched.model, stockReady(tuesday, 5)))
          .rendered
      yield
        assert(ready.contains("stock=3"), ready)
        assert(pending.contains("stock pending"), pending)
        assertEquals(
          frames,
          List[SyncClientFrame](
            SyncClientFrame.Watch(hello),
            SyncClientFrame.Watch(tuesday),
            SyncClientFrame.Unwatch(hello)
          )
        )
        assert(answered.contains("stock=5"), answered)

  test("a key the page stops reading gets Unwatch and reads Pending when it returns"):
    withSteppedShell: (start, sentFrames, _) =>
      for
        (watching, _) <- watchingWithStock(start, 3)
        (hidden, hiddenView) = watching.update(setGreeting(noStockGreeting)).rendered
        unwatched <- hidden.deliverQueue
        hiddenFrames <- sentFrames
        (returned, returnedView) = unwatched.update(setGreeting("hello")).rendered
        _ <- returned.deliverQueue
        frames <- sentFrames
      yield
        assert(hiddenView.contains("no stock"), hiddenView)
        assertEquals(unwatched.model.sync.watchedKeys, Set.empty[LiveQueryKey])
        assertEquals(
          hiddenFrames,
          List[SyncClientFrame](SyncClientFrame.Watch(hello), SyncClientFrame.Unwatch(hello))
        )
        assert(returnedView.contains("stock pending"), returnedView)
        assertEquals(frames, hiddenFrames :+ SyncClientFrame.Watch(hello))

  test("a key omitted by one of two passes completed before their report reads Pending"):
    withSteppedShell: (start, sentFrames, _) =>
      for
        (watching, _) <- watchingWithStock(start, 3)
        (hidden, hiddenView) = watching.update(setGreeting(noStockGreeting)).rendered
        (returned, returnedView) = hidden.update(setGreeting("hello")).rendered
        omitted <- returned.deliverQueue
        omittedFrames <- sentFrames
        (afterUnwatch, afterUnwatchView) = omitted.rendered
        rewatched <- afterUnwatch.deliverQueue
        frames <- sentFrames
        (_, answered) = rewatched
          .update(stockUpdate(rewatched.model, stockReady(hello, 4)))
          .rendered
      yield
        assert(hiddenView.contains("no stock"), hiddenView)
        assert(returnedView.contains("stock pending"), returnedView)
        assertEquals(returned.queue, List(liveReads(Set.empty)))
        assertEquals(
          omittedFrames,
          List[SyncClientFrame](SyncClientFrame.Watch(hello), SyncClientFrame.Unwatch(hello))
        )
        assert(afterUnwatchView.contains("stock pending"), afterUnwatchView)
        assertEquals(afterUnwatch.queue, List(liveReads(Set(hello))))
        assertEquals(frames, omittedFrames :+ SyncClientFrame.Watch(hello))
        assert(answered.contains("stock=4"), answered)

  test("a loading, not-found, missing-actor or crashed render sends no Unwatch"):
    withSteppedShell: (start, sentFrames, _) =>
      for
        watching <- start.rendered._1.deliverQueue
        withoutPageView = List(
          watching.model.copy(i18nReady = false),
          watching.model.copy(notFound = Some("/nope")),
          watching.model.copy(page = Page.Profile(ProfileModel("overview"))),
          watching.model.copy(page = Page.Home(HomeModel(crashingGreeting, AddNoteCommand.form)))
        )
        interrupted = withoutPageView.map(watching.replace(_).rendered)
        (restored, restoredView) = watching.rendered
        frames <- sentFrames
      yield
        assertEquals(interrupted.map(_._2.contains("stock")), List(false, false, false, false))
        assertEquals(interrupted.map(_._1.queue), List(Nil, Nil, Nil, Nil))
        assert(restoredView.contains("stock pending"), restoredView)
        assertEquals(restored.queue, Nil)
        assertEquals(frames, List[SyncClientFrame](SyncClientFrame.Watch(hello)))

  test("a denied live query stays Pending, shows the notice once and is not asked again"):
    withSteppedShell: (start, sentFrames, _) =>
      val denied = stockFailure(hello, LiveQueryFailure.Denied)
      for
        watching <- start.rendered._1.deliverQueue
        (deniedOnce, deniedView) = watching.update(stockUpdate(watching.model, denied)).rendered
        noticed <- deniedOnce.deliverQueue
        (_, noticedView) = noticed.rendered
        dismissed = dismissNotice(noticed)
        (deniedTwice, _) = dismissed.update(stockUpdate(dismissed.model, denied)).rendered
        settled <- deniedTwice.deliverQueue
        (_, settledView) = settled.rendered
        frames <- sentFrames
      yield
        assert(deniedView.contains("stock pending"), deniedView)
        assertEquals(
          deniedOnce.queue,
          List(liveReads(Set(hello), Map(hello -> LiveQueryUnavailability.Denied)))
        )
        assertEquals(notices(noticedView), 1)
        assertEquals(deniedTwice.queue, Nil)
        assert(settledView.contains("stock pending"), settledView)
        assertEquals(notices(settledView), 0)
        assertEquals(frames, List[SyncClientFrame](SyncClientFrame.Watch(hello)))

  test("a failed live query keeps its last result and shows the notice once while watched"):
    withSteppedShell: (start, _, _) =>
      val failed = stockFailure(hello, LiveQueryFailure.Failed)
      for
        (watching, readyView) <- watchingWithStock(start, 3)
        (failedOnce, failedView) = watching.update(stockUpdate(watching.model, failed)).rendered
        noticed <- failedOnce.deliverQueue
        (_, noticedView) = noticed.rendered
        dismissed = dismissNotice(noticed)
        (recovered, recoveredView) =
          dismissed.update(stockUpdate(dismissed.model, stockReady(hello, 4))).rendered
        (failedTwice, failedTwiceView) =
          recovered.update(stockUpdate(recovered.model, failed)).rendered
        settled <- failedTwice.deliverQueue
        (_, settledView) = settled.rendered
      yield
        assertEquals(notices(readyView), 0)
        assert(failedView.contains("stock=3"), failedView)
        assertEquals(
          failedOnce.queue,
          List(liveReads(Set(hello), Map(hello -> LiveQueryUnavailability.Failed)))
        )
        assertEquals(notices(noticedView), 1)
        assert(recoveredView.contains("stock=4"), recoveredView)
        assert(failedTwiceView.contains("stock=4"), failedTwiceView)
        assertEquals(failedTwice.queue, Nil)
        assertEquals(notices(settledView), 0)

  test("an undecodable live query result reads Pending and shows the notice once"):
    withSteppedShell: (start, _, _) =>
      val unreadable = Json.fromString("not a stock")
      val failure = StockLevel.resultDecoder.decodeJson(unreadable).swap.toOption.get
      for
        watching <- start.rendered._1.deliverQueue
        (undecodable, undecodableView) = watching
          .update(stockUpdate(watching.model, hello -> LiveQueryOutcome.Ready(unreadable)))
          .rendered
        noticed <- undecodable.deliverQueue
        (_, noticedView) = noticed.rendered
        (renderedAgain, againView) = dismissNotice(noticed).rendered
      yield
        assert(undecodableView.contains("stock pending"), undecodableView)
        assertEquals(
          undecodable.queue,
          List(liveReads(Set(hello), Map(hello -> LiveQueryUnavailability.Undecodable(failure))))
        )
        assertEquals(notices(noticedView), 1)
        assert(againView.contains("stock pending"), againView)
        assertEquals(renderedAgain.queue, Nil)
        assertEquals(notices(againView), 0)

  test("a failure of a key the page no longer reads shows no notice"):
    withSteppedShell: (start, sentFrames, _) =>
      for
        (watching, _) <- watchingWithStock(start, 3)
        (hidden, _) = watching.update(setGreeting(noStockGreeting)).rendered
        (failed, _) = hidden
          .update(stockUpdate(hidden.model, stockFailure(hello, LiveQueryFailure.Failed)))
          .rendered
        settled <- failed.deliverQueue
        (_, settledView) = settled.rendered
        frames <- sentFrames
      yield
        assertEquals(failed.queue, List(liveReads(Set.empty)))
        assertEquals(notices(settledView), 0)
        assertEquals(
          frames,
          List[SyncClientFrame](SyncClientFrame.Watch(hello), SyncClientFrame.Unwatch(hello))
        )

  test("the live-query notice shows beside an error the page already shows and outlasts it"):
    withSteppedShell: (start, _, _) =>
      for
        watching <- start.rendered._1.deliverQueue
        erred = watching.replace(watching.model.copy(error = Some("could not save")))
        (denied, _) = erred
          .update(stockUpdate(erred.model, stockFailure(hello, LiveQueryFailure.Denied)))
          .rendered
        noticed <- denied.deliverQueue
        (_, bothView) = noticed.rendered
        (_, clearedView) = noticed.update(Msg.ClearError()).rendered
      yield
        assert(bothView.contains("could not save"), bothView)
        assertEquals(notices(bothView), 1)
        assertEquals(clearedView.contains("could not save"), false)
        assertEquals(notices(clearedView), 1)

  test("a report from before a session reset sends nothing; the new session watches again"):
    withSteppedShell: (start, oldSocketFrames, browser) =>
      for
        watching <- start.rendered._1.deliverQueue
        (stale, _) = watching.update(setGreeting("tuesday")).rendered
        _ <- IO(browser.setIdentity("replacement"))
        reset = stale.update(Msg.IdentityChanged())
        reconnecting <- reset.deliverQueue
        oldFrames <- oldSocketFrames
        recovered <- reconnecting.deliverQueue
        attempt = recovered.model.socketAttempt
        opened <- recovered.update(Msg.Link(ServerLink.SocketEvent.Opened(attempt))).runCommands
        drained <- opened.deliverQueue
        bootstrapped = drained.update(
          Msg.WsMessage(
            attempt,
            SyncServerFrame.Bootstrap(
              SyncBootstrap.FullSnapshot(withoutLiveResults(drained.model.sync.confirmed.get))
            )
          )
        )
        (reported, reportedView) = bootstrapped.rendered
        _ <- reported.deliverQueue
        newFrames <- browser.sentSocketFrames
      yield
        assertEquals(stale.queue, List(liveReads(Set(tuesday))))
        assertEquals(oldFrames, List[SyncClientFrame](SyncClientFrame.Watch(hello)))
        assertEquals(reconnecting.model.sync.watchedKeys, Set.empty[LiveQueryKey])
        assert(reportedView.contains("stock pending"), reportedView)
        assertEquals(
          reported.queue,
          List(liveReads(Set(hello), session = reset.model.sync.session))
        )
        assertEquals(
          newFrames.collect { case SyncClientFrame.Bootstrap(request) => request.watchedKeys },
          List(Set.empty[LiveQueryKey])
        )
        assertEquals(
          newFrames.collect {
            case frame @ (_: SyncClientFrame.Watch | _: SyncClientFrame.Unwatch) =>
              frame
          },
          List[SyncClientFrame](SyncClientFrame.Watch(hello))
        )

  List(false, true).foreach { navigate =>
    test(s"a lost response verifies without resending and completes the form (navigate=$navigate)"):
      val output = RefTo[NavigationSubject]("created-output")
      val observed = new AtomicReference(List.empty[ConfirmedCommand])
      val app = new TestApp():
        override def commandConfirmed[M](
            page: Page[M],
            confirmed: ConfirmedCommand
        ): Option[Out[M]] =
          page match
            case Page.Home(home) =>
              val _ = observed.updateAndGet(_ :+ confirmed)
              val effect =
                if navigate then
                  val row =
                    confirmed.patch.upserts(MarcelEntity.of[NavigationSubject].name).keys.head
                  PageEffect.Navigate(
                    routes.urlFor[Page.Subject](RefTo[NavigationSubject](row.value))
                  )
                else PageEffect.None
              Some((home.copy(add = home.add.reset), effect))
            case _ => None
      BootBrowser.run(Some("user-ada")): browser =>
        browser.failNextCommandResponseBody()
        for
          synced <- browser.bootSynced(app)
          (dispatched, replies) <- browser.deliver(
            app,
            synced,
            List(Msg.Page(synced.pageEpoch, PageMsg.SubmitNote("one original note")))
          )
          id = dispatched.sync.requests.keys.head
          held = dispatched.sync.confirmed.get
          rows = Map(
            MarcelEntity.of[NavigationSubject].name -> Map(
              output.toRef -> NavigationSubject(
                output,
                Instant.EPOCH,
                Instant.EPOCH,
                "one original note"
              ).asJson.asObject.get.toMap
            )
          )
          patch = DbPatch(held.cursor, EventId("created-cursor"), rows, Map.empty, List(id))
          receipt = CommandReceipt(id, TxnId("original"), patch, Nil)
          recoveredSnapshot = withoutLiveResults(held).copy(
            position = held.position.copy(revision = held.position.revision.next),
            cursor = patch.cursor,
            rows = rows,
            commandOutcomes = List(RecoveredCommand.Confirmed(receipt, Set.empty))
          )
          _ = browser.answerNextWith(
            "__marcel/db",
            200,
            (SyncBootstrap.FullSnapshot(recoveredSnapshot): SyncBootstrap[Unit]).asJson.noSpaces
          )
          recovered <- browser.deliverAll(
            app,
            dispatched,
            replies ++ List(Msg.Link(ServerLink.Evidence.HttpReached), Msg.OutboxWoke())
          )
          commands <- browser.commandRequests
          bootstraps <- browser.bootstrapRequests
        yield
          assertEquals(
            replies,
            List(
              Msg.Session(
                dispatched.sync.session,
                commandAnswered(id.value, CommandOutbox.Answer.Uncertain)
              )
            )
          )
          assertEquals(commands, List("__marcel/commands/AddNoteCommand"))
          assertEquals(bootstraps.last.pendingCommandIds, Set(id))
          assertEquals(recovered.sync.confirmed.get.rows, rows)
          val List(confirmed) = observed.get(): @unchecked
          assertEquals(confirmed.clientReqId, id)
          assertEquals(confirmed.patch, patch)
          if navigate then
            assertEquals(recovered.page, Page.Subject(output, RoomModel("one original note")))
            assertEquals(recovered.notFound, None)
          else
            assertEquals(formOf(recovered.page).valueOf("body"), "")
            assertEquals(formOf(recovered.page).formErrors, Nil)
          assertEquals(recovered.sync.requests.get(id), None)
          assertEquals(CommandOutbox.retryCommand(recovered.outbox, id), None)

  }

  test(
    "offline pre-server loss verifies on reconnect then submits exactly the original ID and body"
  ):
    val app = new TestApp()
    BootBrowser.run(Some("user-ada")): browser =>
      browser.answerNextCommandWith(502, "never reached the app")
      for
        synced <- browser.bootSynced(app)
        (dispatched, replies) <- browser.deliver(
          app,
          synced,
          List(Msg.Page(synced.pageEpoch, PageMsg.SubmitNote("original text")))
        )
        id = dispatched.sync.requests.keys.head
        bodies <- browser.commandBodies
        before <- browser.dbRequests
        (offline, _) <- browser.deliver(
          app,
          dispatched,
          Msg.Link(ServerLink.Evidence.BrowserWentOffline) :: replies
        )
        offlineRequests <- browser.dbRequests
        held = offline.sync.confirmed.get
        snapshot = withoutLiveResults(held).copy(commandOutcomes =
          List(RecoveredCommand.Unknown(id))
        )
        bootstrap = (SyncBootstrap.FullSnapshot(snapshot): SyncBootstrap[Unit]).asJson.noSpaces
        _ = browser.answerNextWith("__marcel/db", 200, bootstrap)
        retryable <- browser.deliverAll(
          app,
          offline,
          List(Msg.Link(ServerLink.Evidence.BrowserWentOnline))
        )
        next = held.copy(position = held.position.copy(revision = held.position.revision.next))
        receipt = CommandReceipt(id, TxnId("retried"), DbPatch.empty(held.cursor), Nil)
        _ = browser.replyToCommands(
          SyncCommandResponse[Unit](AuthorizedUpdate.Snapshot(next), receipt).asJson.noSpaces
        )
        (retrying, answers) <- browser.deliver(
          app,
          retryable,
          List(Msg.Page(retryable.pageEpoch, PageMsg.SubmitNote("different programmatic draft")))
        )
        recovered <- browser.deliverAll(app, retrying, answers)
        after <- browser.commandBodies
      yield
        assertEquals(offlineRequests, before)
        assertEquals(
          formOf(offline.page).formErrors.map(_.message),
          List(Message(FrameworkCopy.commandWaitingConnection))
        )
        assertEquals(
          formOf(retryable.page).formErrors.map(_.message),
          List(Message(FrameworkCopy.commandRetryOriginal))
        )
        assert(formOf(retrying.page).submitting)
        assertEquals(
          formOf(retrying.page).formErrors.map(_.message),
          List(Message(FrameworkCopy.commandRetrying))
        )
        assertEquals(after.map(_.command), List.fill(2)(bodies.head.command))
        assertEquals(formOf(recovered.page).valueOf("body"), "original text")
        assert(formOf(recovered.page).confirmed)

  test("an edit whose outcome is unknown is sent again with the position it rested on"):
    val definition = summon[EntityDef[NavigationSubject]]
    val app = new TestApp(entities = List(definition))
    val subject =
      NavigationSubject(RenameModel.subjectId, Instant.EPOCH, Instant.EPOCH, "before")
    BootBrowser.run(Some("user-ada")): browser =>
      browser.answerNextCommandWith(502, "never reached the app")
      for
        synced <- browser.bootSynced(app)
        held = synced.sync.confirmed.get
          .copy(rows = Map(definition.name -> Map(subject.id.toRef -> encodeAsMap(subject))))
        opened = synced.copy(
          sync = synced.sync.copy(confirmed = Some(held)),
          page = Page.Renaming(RenameModel.init)
        )
        (dispatched, replies) <- browser.deliver(
          app,
          opened,
          List(Msg.Page(opened.pageEpoch, PageMsg.Rename("after")))
        )
        id = dispatched.sync.requests.keys.head
        snapshot = withoutLiveResults(held).copy(
          commandOutcomes = List(RecoveredCommand.Unknown(id))
        )
        _ = browser.answerNextWith(
          "__marcel/db",
          200,
          (SyncBootstrap.FullSnapshot(snapshot): SyncBootstrap[Unit]).asJson.noSpaces
        )
        retryable <- browser.deliverAll(app, dispatched, replies)
        _ <- browser.deliver(
          app,
          retryable,
          List(Msg.Page(retryable.pageEpoch, PageMsg.Rename("after")))
        )
        sent <- browser.commandBodies
      yield
        assertEquals(
          sent.map(_.command.seen.map(_.arguments)),
          List.fill(2)(
            Some(Map("subject/name" -> SeenArgument(held.cursor, wasLeftAlone = false)))
          )
        )
        assertEquals(sent.last.command, sent.head.command)

  test("going offline during a socket rebase waits and checks the same ID when online"):
    inertSocket()
      .flatMap { socket =>
        BootBrowser.use(Some("user-ada"), i18n = BootI18n()) { browser =>
          val app = new TestApp()
          val (form, id) = submittedForm
          for
            synced <- browser.bootSynced(app)
            pending = withPending(
              streaming(synced.copy(page = Page.Home(HomeModel("hello", form))), 5, socket),
              id.value
            )
            (verifying, _) <- browser.deliver(
              app,
              pending,
              List(commandAnswered(id.value, CommandOutbox.Answer.OutcomeUnknown))
            )
            before <- browser.dbRequests
            (offline, _) <- browser.deliver(
              app,
              verifying,
              List(Msg.Link(ServerLink.Evidence.BrowserWentOffline))
            )
            during <- browser.dbRequests
            snapshot = withoutLiveResults(offline.sync.confirmed.get).copy(
              commandOutcomes = List(RecoveredCommand.Unknown(id))
            )
            _ = browser.answerNextWith(
              "__marcel/db",
              200,
              (SyncBootstrap.FullSnapshot(snapshot): SyncBootstrap[Unit]).asJson.noSpaces
            )
            retryable <- browser.deliverAll(
              app,
              offline,
              List(Msg.Link(ServerLink.Evidence.BrowserWentOnline))
            )
            bootstraps <- browser.bootstrapRequests
          yield
            val ClientSync.Phase.Recovering(_, ClientSync.RecoveryChannel.Socket(attempt), _, _) =
              verifying.sync.phase: @unchecked
            assertEquals(attempt, socketAttempt(5))
            assertEquals(during, before)
            assertEquals(
              formOf(offline.page).formErrors.map(_.message),
              List(Message(FrameworkCopy.commandWaitingConnection))
            )
            assertEquals(bootstraps.last.pendingCommandIds, Set(id))
            assertEquals(
              formOf(retryable.page).formErrors.map(_.message),
              List(Message(FrameworkCopy.commandRetryOriginal))
            )
        }
      }
      .unsafeToFuture()

  test("another row can send independently while the first row retains its original retry"):
    val confirmations = new AtomicReference(List.empty[ClientReqId])
    val app = new TestApp():
      override def commandConfirmed[M](
          page: Page[M],
          confirmed: ConfirmedCommand
      ): Option[Out[M]] =
        val _ = confirmations.updateAndGet(_ :+ confirmed.clientReqId)
        None
    BootBrowser.run(Some("user-ada")): browser =>
      browser.answerNextCommandWith(502, "dropped response")
      for
        synced <- browser.bootSynced(app)
        (dispatched, replies) <- browser.deliver(
          app,
          synced,
          List(Msg.Page(synced.pageEpoch, PageMsg.RunRowAction("row A")))
        )
        id = dispatched.sync.requests.keys.head
        held = dispatched.sync.confirmed.get
        snapshot = withoutLiveResults(held).copy(commandOutcomes =
          List(RecoveredCommand.Unknown(id))
        )
        _ = browser.answerNextWith(
          "__marcel/db",
          200,
          (SyncBootstrap.FullSnapshot(snapshot): SyncBootstrap[Unit]).asJson.noSpaces
        )
        retryable <- browser.deliverAll(app, dispatched, replies)
        otherError = OperationError.Form("REFUSED", Message(FrameworkCopy.actionRejected))
        _ = browser.answerNextCommandWith(
          422,
          OperationRejectedResponse(List(otherError)).asJson.noSpaces
        )
        (otherRow, otherAnswers) <- browser.deliver(
          app,
          retryable,
          List(Msg.Page(retryable.pageEpoch, PageMsg.RunRowAction("row B")))
        )
        next = held.copy(position = held.position.copy(revision = held.position.revision.next))
        receipt = CommandReceipt(id, TxnId("late-row-A"), DbPatch.empty(held.cursor), Nil)
        applied = SyncCommandResponse[Unit](AuthorizedUpdate.Snapshot(next), receipt)
        (settledInBackground, _) = app.update(otherRow)(
          commandAnswered(id.value, CommandOutbox.Answer.Decided(CommandResult.Applied(applied)))
        )
        staleCallbacks = confirmations.get()
        afterOther <- browser.deliverAll(app, otherRow, otherAnswers)
        _ = browser.replyToCommands(applied.asJson.noSpaces)
        retried <- browser.deliverAll(
          app,
          afterOther,
          List(Msg.Page(afterOther.pageEpoch, PageMsg.RunRowAction("row A")))
        )
        sent <- browser.commandBodies
      yield
        val Page.Home(waiting) = retryable.page: @unchecked
        assertEquals(waiting.rowAction.lastError, Some(t(FrameworkCopy.actionRetryOriginal)))
        assertEquals(
          sent.map(_.command.args),
          List(AddNote("row A").asJson, AddNote("row B").asJson, AddNote("row A").asJson)
        )
        assertEquals(sent.map(_.command.clientReqId).distinct.size, 2)
        assertEquals(sent.last.command, sent.head.command)
        val Page.Home(replacement) = otherRow.page: @unchecked
        assertEquals(
          replacement.rowAction.lastReqId.map(_.value),
          Some(sent(1).command.clientReqId)
        )
        val Page.Home(background) = settledInBackground.page: @unchecked
        assertEquals(background.rowAction.lastReqId, replacement.rowAction.lastReqId)
        assert(background.rowAction.pending)
        assertEquals(
          settledInBackground.sync.requests.keySet,
          Set(ClientReqId(sent(1).command.clientReqId))
        )
        assertEquals(staleCallbacks, Nil)
        val Page.Home(confirmed) = retried.page: @unchecked
        assert(confirmed.rowAction.confirmed)
        assertEquals(confirmations.get(), List(id))

  test("a command says what its form showed and which commands this tab sent last"):
    val app = new TestApp()
    val earlier = Vector.tabulate(SeenForm.MaxOwnCommands)(n => ClientReqId(s"earlier-$n"))
    BootBrowser.run(Some("user-ada")): browser =>
      def deliver(model: Model[Page[Any], Int, Unit], message: PageMsg) =
        browser.deliver(app, model, List(Msg.Page(model.pageEpoch, message))).map(_._1)
      for
        synced <- browser.bootSynced(app)
        acted <- deliver(synced.copy(ownCommands = earlier), PageMsg.RunRowAction("row A"))
        drafted <- deliver(acted, PageMsg.EditNoteDraft("mine"))
        _ <- deliver(drafted, PageMsg.SubmitDraft)
        sent <- browser.commandBodies
      yield
        val List(action, save) = sent.map(_.command): @unchecked
        assertEquals(action.seen, None)
        val body = SeenArgument(synced.sync.confirmed.get.cursor, wasLeftAlone = true)
        val own = earlier.toList.drop(1) :+ ClientReqId(action.clientReqId)
        assertEquals(save.seen, Some(SeenForm(Map("body" -> body), own)))

  test("a draft edited during sending survives an ambiguous reply and rejection"):
    val app = new TestApp()
    BootBrowser.run(Some("user-ada")): browser =>
      browser.failNextCommandResponseBody()
      for
        synced <- browser.bootSynced(app)
        (dispatched, replies) <- browser.deliver(
          app,
          synced,
          List(Msg.Page(synced.pageEpoch, PageMsg.SubmitNote("original text")))
        )
        id = dispatched.sync.requests.keys.head
        message = Message(FrameworkCopy.actionRejected)
        error = OperationError.Form("REJECTED", message)
        snapshot = withoutLiveResults(dispatched.sync.confirmed.get).copy(
          commandOutcomes = List(RecoveredCommand.Rejected(id, List(error)))
        )
        _ = browser.answerNextWith(
          "__marcel/db",
          200,
          (SyncBootstrap.FullSnapshot(snapshot): SyncBootstrap[Unit]).asJson.noSpaces
        )
        (verifying, responses) <- browser.deliver(
          app,
          dispatched,
          Msg.Page(dispatched.pageEpoch, PageMsg.EditNoteDraft("next draft")) :: replies
        )
        rejected <- browser.deliverAll(app, verifying, responses)
        bodies <- browser.commandBodies
      yield
        assertEquals(bodies.map(_.command.args), List(AddNote("original text").asJson))
        assertEquals(formOf(verifying.page).valueOf("body"), "next draft")
        assertEquals(formOf(rejected.page).valueOf("body"), "next draft")
        assertEquals(formOf(rejected.page).formErrors.map(_.message), List(message))

  test("a recovered rejection reaches only the original form"):
    val app = new TestApp()
    val (form, id) = submittedForm
    val original = model(page = Page.Home(HomeModel("hello", form)))
    val waiting = app
      .update(overdue(withPending(original, id.value), id))(
        commandAnswered(id.value, CommandOutbox.Answer.DeadlinePassed)
      )
      ._1
    val ClientSync.Phase.Recovering(generation, _, _, _) = waiting.sync.phase: @unchecked
    val message = Message(FrameworkCopy.actionRejected)
    val error = OperationError.Form("REJECTED", message)
    val snapshot = withoutLiveResults(waiting.sync.confirmed.get)
      .copy(commandOutcomes = List(RecoveredCommand.Rejected(id, List(error))))
    val answer: ShellMsg =
      Msg.Sync(ClientSync.Event.Snapshot(ClientSync.RecoverySource.Http(generation), snapshot))
    val rejected = app.update(waiting)(answer)._1
    val replaced =
      app.update(waiting)(Msg.Page(waiting.pageEpoch, PageMsg.ReplaceNoteDraft("replacement")))._1
    val ignored = app.update(replaced)(answer)._1
    assertEquals(formOf(rejected.page).formErrors.map(_.message), List(message))
    assertEquals(formOf(rejected.page).valueOf("body"), "buy milk")
    assertEquals(formOf(ignored.page).valueOf("body"), "replacement")
    assertEquals(formOf(ignored.page).formErrors, Nil)
    assertEquals(ignored.error, None)
    assertEquals(ignored.sync.requests.contains(id), false)
    assertEquals(CommandOutbox.retryCommand(ignored.outbox, id), None)
