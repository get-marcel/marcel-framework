package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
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
import marcel.page.*
import marcel.shell.*
import marcel.sync.ClientSync.SocketAttempt
import marcel.shell.MarcelTyrianApp.{Model, Msg}
import marcel.effects.Clock
import munit.FunSuite
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import tyrian.*
import tyrian.Html.*

class AuthorizedClientViewSpec extends FunSuite:
  final case class Permission(canManage: Boolean) derives MarcelCodec
  private val member = EntityName("membership")
  private val memberRef = Ref("member")
  private val definition =
    EntityDef[Json](member, Map("canManage" -> FieldDef.Bool(required = true)))
  private def rows(value: Boolean): RawDb = Map(
    member -> Map(memberRef -> Map("canManage" -> value.asJson))
  )
  private def dataAllows(db: RawDb): Boolean =
    db.get(member).flatMap(_.get(memberRef)).flatMap(_.get("canManage")).contains(Json.True)

  object ChangePermission extends CommandSpec[Any, Boolean, Permission, Unit]:
    override val name = CommandName("change_permission")
    def access: AccessRule[Any, Boolean, Permission, Unit] = AccessRule.public[Any, Permission]
    def validate(args: Permission, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Permission, db: TypedDb[Any]): List[EventDraft] =
      List(EventDraft.FieldUpdated(member, memberRef, Map("canManage" -> args.canManage.asJson)))

  case class Home(form: CommandFormHandle[Any, Boolean, Permission])
  enum Page[+M]:
    case Public(model: Home) extends Page[Home], PublicPage
    case Protected(model: Unit) extends Page[Unit], AuthedPage
  enum PageMsg:
    case Submit

  private val user =
    User(
      RefTo[User]("user"),
      Instant.EPOCH,
      Instant.EPOCH,
      Email.unsafe("qa@example.com"),
      true,
      PermissionScopes.empty
    )
  private def position(revision: Int): PublishedPosition =
    PublishedPosition(
      "runtime",
      (0 until revision).foldLeft(PublishedRevision.zero)((current, _) => current.next)
    )
  private val attempt = ClientSync.SocketAttempt(0)

  private class App
      extends MarcelTyrianApp[Page, PageMsg, Unit, Nothing, Any, Boolean](using
        new SchemaEntities[Any](List(definition)),
        Decoder[Boolean],
        Encoder[Boolean]
      ):
    private val initializedPages = new AtomicReference(List.empty[Page[Any]])
    private val readSubscriptions = new AtomicInteger()
    private val receivedPageMessages = new AtomicReference(List.empty[PageMsg])
    def initialized: List[Page[Any]] = initializedPages.get()
    def subscriptionReads: Int = readSubscriptions.get()
    def updateMessages: List[PageMsg] = receivedPageMessages.get()
    override def initPage(page: Page[Any]): PageEffect[PageMsg, Any, Boolean] =
      initializedPages.set(initializedPages.get() :+ page)
      PageEffect.None
    override def appSubscriptions(state: Unit): Sub[IO, Nothing] =
      val _ = readSubscriptions.incrementAndGet()
      Sub.None
    override def pageSubscriptions(page: Page[Any]): Sub[IO, PageMsg] =
      val _ = readSubscriptions.incrementAndGet()
      Sub.None
    val initialPage: Page[Any] = Page.Public(Home(ChangePermission.form))
    val initialAppState: Unit = ()
    val readPolicy: ReadPolicy.Aux[Any, Boolean] = new ReadPolicy[Any]:
      type AuthContext = Boolean
      def rules: ReadRules[Any, Boolean] = ReadRules.unsafeAllowAll[Any, Boolean]
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Boolean = dataAllows(
        db.rawDb
      )
    val invariants: InvariantSet = InvariantSet.empty
    val pageTiers: PageTiers[Page[Any]] = PageTiers.unsafe[Page[Any]]()
    val handleLifecycle: HandleScan[Page[Any]] = HandleScan.derived
    val routes = Routes[Page[Any]](
      Route.static[Page.Public]("/")(Page.Public(Home(ChangePermission.form))),
      Route.static[Page.Protected]("/protected")(Page.Protected(()))
    )
    private def content(db: TypedDb[Any], context: Boolean): Html[PageMsg] =
      div()(
        span()(text(s"data.canManage=${dataAllows(db.rawDb)}; controls.canManage=$context")),
        if context then button()(text("Manage team"))
        else button(attribute("disabled", ""))(text("Manage team")),
        if context then a(href := "./protected")(text("Team page"))
        else span()(text("Team page unavailable"))
      )
    def viewPublic[M](
        page: Page[M] & PublicPage,
        state: Unit,
        db: TypedDb[Any],
        viewer: Viewer,
        context: Boolean
    ): Html[PageMsg] = content(db, context)
    def viewAuthed[M](
        page: Page[M] & AuthedPage,
        state: Unit,
        db: TypedDb[Any],
        actor: User,
        context: Boolean
    ): Html[PageMsg] = content(db, context)
    def updatePublic[M](
        page: Page[M] & PublicPage,
        state: Unit,
        db: TypedDb[Any],
        viewer: Viewer,
        context: Boolean,
        message: PageMsg
    ): (M, PageEffect[PageMsg, Any, Boolean]) = page match
      case Page.Public(home) =>
        receivedPageMessages.set(receivedPageMessages.get() :+ message)
        val (form, effect) = home.form.submit
        (home.copy(form = form), effect)
    def updateAuthed[M](
        page: Page[M] & AuthedPage,
        state: Unit,
        db: TypedDb[Any],
        actor: User,
        context: Boolean,
        message: PageMsg
    ): (M, PageEffect[PageMsg, Any, Boolean]) = page match
      case Page.Protected(value) => (value, PageEffect.None)
    private val confirmedCommands = new AtomicReference(List.empty[ConfirmedCommand])
    def confirmations: List[ConfirmedCommand] = confirmedCommands.get()
    override def commandConfirmed[M](
        page: Page[M],
        confirmed: ConfirmedCommand
    ): Option[(M, PageEffect[PageMsg, Any, Boolean])] =
      confirmedCommands.set(confirmedCommands.get() :+ confirmed)
      None

  private def model(initial: Boolean, next: Boolean): Model[Page[Any], Unit, Boolean] =
    val snapshot = HeldSnapshot(
      position(1),
      EventId("cursor"),
      rows(initial),
      AuthorizedViewer.Admitted(user, initial),
      CoverState.empty
    )
    val sync = ClientSync.State
      .empty[Boolean](SyncIdentity.of(None))
      .copy(
        confirmed = Some(snapshot),
        socket =
          Some(ClientSync.ActiveSocket.Connected(attempt, CoverState.empty, Set.empty, Set.empty))
      )
    Model(
      sync = sync,
      link = ServerLink.State(
        ServerLink.Socket.Idle(SocketAttempt.initial),
        ServerLink.Reachability.Reached
      ),
      page = Page.Public(Home(ChangePermission.form.setDraft("canManage", next.toString))),
      appState = (),
      pendingProtectedPage = None,
      pendingRoute = None,
      bootUrl = "http://app.test/",
      tabTitle = None,
      pageEpoch = 0,
      notFound = None,
      error = None,
      toasts = Nil,
      presenceOnline = Set.empty,
      presenceSecret = None,
      i18nReady = true,
      lastPresenceRejectMs = 0d,
      sessionLifecycle = MarcelTyrianApp.SessionLifecycle.Active(
        MarcelTyrianApp.ConnectionNotice.Quiet
      ),
      cache = MarcelTyrianApp.CachePhase.Settled(None)
    )

  private def delta(next: Boolean): AuthorizedDelta[Boolean] =
    AuthorizedDelta(
      position(1),
      position(2),
      DbPatch(EventId("cursor"), EventId("cursor"), rows(next), Map.empty),
      AuthorizedViewer.Admitted(user, next),
      CoverState.empty,
      LiveQueryResults.empty,
      Nil
    )
  private def output(app: App, current: Model[Page[Any], Unit, Boolean]): String = render(
    app.view(current)
  )
  private def assertControls(
      app: App,
      current: Model[Page[Any], Unit, Boolean],
      expectedData: Boolean,
      expectedControls: Boolean
  ): Unit =
    val rendered = output(app, current)
    assert(
      rendered.contains(s"data.canManage=$expectedData; controls.canManage=$expectedControls"),
      rendered
    )
    assertEquals(rendered.contains("Team page unavailable"), !expectedControls)
    assertEquals(rendered.contains("disabled"), !expectedControls)

  for (initial, next, label) <- List((false, true, "promotion"), (true, false, "demotion")) do
    test(
      s"$label through another session's WS publication updates rows, controls and navigation together"
    ):
      val app = new App
      val before = model(initial, next)
      val after = app
        .update(before)(Msg.WsMessage(SocketAttempt.initial, SyncServerFrame.Update(delta(next))))
        ._1
      assertControls(app, after, next, next)
      assertEquals(after.sync.confirmed.get.position, position(2))

    test(
      s"$label through own HTTP outcome updates controls and finishes the real pending form once"
    ):
      val app = new App
      val before = model(initial, next)
      val dispatched = app.update(before)(Msg.Page(0, PageMsg.Submit))._1
      val request = dispatched.sync.requests.values.head.preview
      assertControls(app, dispatched, next, initial)
      val receipt = CommandReceipt(request.clientReqId, TxnId("command"), delta(next).patch, Nil)
      val response = SyncCommandResponse(AuthorizedUpdate.Delta(delta(next)), receipt)
      val after = app.update(dispatched)(Msg.Sync(ClientSync.Event.Succeeded(response)))._1
      assertControls(app, after, next, next)
      val Page.Public(home) = after.page: @unchecked
      assert(!home.form.submitting)
      assert(home.form.confirmed)
      assertEquals(app.confirmations.map(_.clientReqId), List(request.clientReqId))
      val duplicate = app.update(after)(Msg.Sync(ClientSync.Event.Succeeded(response)))._1
      assertEquals(duplicate.sync.confirmed, after.sync.confirmed)
      assertEquals(app.confirmations.map(_.clientReqId), List(request.clientReqId))

  test("hidden authorization facts update controls without being recomputed from visible rows"):
    val app = new App
    val before = model(false, true)
    val update = delta(true).copy(patch = DbPatch.empty(EventId("cursor")))
    val after =
      app.update(before)(Msg.WsMessage(SocketAttempt.initial, SyncServerFrame.Update(update)))._1
    assertControls(app, after, false, true)
    assertEquals(
      after.optimistic.map(_.confirmed.rawDb),
      before.optimistic.map(_.confirmed.rawDb)
    )

  test("an old-session command cannot restore rows, controls or confirmation hooks"):
    val app = new App
    val before = model(true, false)
    val dispatched = app.update(before)(Msg.Page(0, PageMsg.Submit))._1
    val request = dispatched.sync.requests.values.head.preview
    val changed = dispatched.copy(
      sync = ClientSync
        .transition(
          dispatched.sync,
          dispatched.sync.session,
          ClientSync.Event.SessionChanged(SyncIdentity.of(None))
        )
        .state,
      pageEpoch = dispatched.pageEpoch + 1
    )
    val response = SyncCommandResponse(
      AuthorizedUpdate.Delta(delta(false)),
      CommandReceipt(request.clientReqId, TxnId("late"), delta(false).patch, Nil)
    )
    val late = app
      .update(changed)(
        Msg.Session(dispatched.sync.session, Msg.Sync(ClientSync.Event.Succeeded(response)))
      )
      ._1
    assertEquals(late.sync.confirmed, None)
    assertEquals(late.sync.requests, Map.empty)
    assertEquals(app.confirmations, Nil)

  test("a positioned client db answers history with Pending"):
    val db = HeldSnapshot(
      position(1),
      EventId("cursor"),
      rows(true),
      AuthorizedViewer.Admitted(user, true),
      CoverState.empty
    ).db
    assertEquals(db.basis, DbBasis.At(EventId("cursor")))
    assertEquals(db.view(using definition).history(RefTo[Json](memberRef.value)), SliceOne.Pending)

  private def cached(snapshot: HeldSnapshot[Boolean]): SyncCacheRecordV2[Boolean] =
    SyncCacheRecordV2(
      2,
      SyncIdentity.of(None),
      SyncSchemaHash("schema"),
      snapshot,
      SyncCacheProjection.principal(snapshot.viewer)
    )

  test("anonymous cache paints public history without adopting authority or dispatching commands"):
    val app = new App
    val cold =
      model(false, true).copy(sync = ClientSync.State.empty[Boolean](SyncIdentity.of(None)))
    val history = HeldSnapshot(
      position(1),
      EventId("saved"),
      rows(false),
      AuthorizedViewer.Anonymous(true),
      CoverState.empty
    )
    val (staged, _) = app.update(cold.copy(cache = MarcelTyrianApp.CachePhase.Pending))(
      Msg.CacheChecked(Some(cached(history)))
    )
    assertControls(app, staged, false, true)
    assertEquals(staged.sync.confirmed, None)
    val (afterClick, command) = app.update(staged)(Msg.Page(staged.pageEpoch, PageMsg.Submit))
    assertEquals(command, Cmd.None)
    assertEquals(app.updateMessages, Nil)
    assertEquals(afterClick.sync.requests.size, 0)
    assertEquals(afterClick.sync.confirmed, None)
    val _ = app.subscriptions(staged)
    assertEquals(app.initialized, Nil)
    assertEquals(app.subscriptionReads, 0)
    assertEquals(app.confirmations, Nil)

  private val browserOffline = ServerLink.State(
    ServerLink.Socket.Idle(SocketAttempt.initial),
    ServerLink.Reachability.Unreachable(ServerLink.Cause.BrowserOffline)
  )

  test("credential cache never opens a cold protected page even while offline"):
    val app = new App
    val history = model(true, false).sync.confirmed.get
    val credential = SyncIdentity.of(Some(user.id.value))
    val cold = model(true, false).copy(
      sync = ClientSync.State.empty[Boolean](credential),
      page = Page.Protected(()),
      link = browserOffline,
      cache = MarcelTyrianApp.CachePhase.Settled(Some(cached(history).copy(identity = credential)))
    )
    val rendered = output(app, cold)
    assert(!rendered.contains("controls.canManage"), rendered)
    assertEquals(cold.actor, None)
    assertEquals(cold.sync.confirmed, None)
    val verifiedOffline = model(true, false).copy(page = Page.Protected(()), link = browserOffline)
    assertControls(app, verifiedOffline, true, true)

  test("exact socket cache reuse installs cached rows with the fresh decoded context"):
    val app = new App
    val history = HeldSnapshot(
      position(1),
      EventId("saved"),
      rows(false),
      AuthorizedViewer.Anonymous(false),
      CoverState.empty
    )
    val opening = model(false, true).copy(
      sync = ClientSync.State
        .empty[Boolean](SyncIdentity.of(None))
        .copy(socket =
          Some(
            ClientSync.ActiveSocket
              .AwaitingBootstrap(
                attempt,
                ClientSync.RecoveryRequest(Set.empty, Set.empty, Set.empty),
                None
              )
          )
        ),
      cache = MarcelTyrianApp.CachePhase.Settled(Some(cached(history))),
      socketCacheOffer = Some(attempt -> cached(history))
    )
    val wire: SyncServerFrame[Boolean] = SyncServerFrame.Bootstrap(
      SyncBootstrap.ReuseCache(
        position(1),
        EventId("saved"),
        AuthorizedViewer.Anonymous(true),
        CoverState.empty,
        Map.empty,
        LiveQueryResults.empty,
        Nil
      )
    )
    val decoded =
      io.circe.parser.decode[SyncServerFrame[Boolean]](wire.asJson.noSpaces).toOption.get
    val installed = app.update(opening)(Msg.WsMessage(SocketAttempt.initial, decoded))._1
    assertControls(app, installed, false, true)
    assertEquals(installed.sync.confirmed.get.position, position(1))
    assertEquals(installed.sync.phase, ClientSync.Phase.Ready)
    assertEquals(app.initialized, List(opening.page))
    val (dispatched, _) = app.update(installed)(Msg.Page(installed.pageEpoch, PageMsg.Submit))
    assertEquals(app.updateMessages, List(PageMsg.Submit))
    assertEquals(
      dispatched.sync.requests.values.map(_.preview.argsJson).toList,
      List(Json.obj("canManage" -> Json.True))
    )

  test("late cache callbacks cannot replace a current network snapshot or a new session"):
    val app = new App
    val current = model(false, true).copy(cache = MarcelTyrianApp.CachePhase.Settled(None))
    val old = cached(
      current.sync.confirmed.get.copy(rows = rows(true), viewer = AuthorizedViewer.Anonymous(true))
    )
    val ignored = app.update(current)(Msg.CacheChecked(Some(old)))._1
    assertEquals(ignored.sync.confirmed, current.sync.confirmed)
    assertControls(app, ignored, false, false)
    val reset = current.copy(
      sync = ClientSync
        .transition(
          current.sync,
          current.sync.session,
          ClientSync.Event.SessionChanged(SyncIdentity.of(None))
        )
        .state,
      cache = MarcelTyrianApp.CachePhase.Pending
    )
    val late = app.update(reset)(Msg.Session(current.sync.session, Msg.CacheChecked(Some(old))))._1
    assertEquals(late.sync.confirmed, None)
    assertEquals(late.cache, MarcelTyrianApp.CachePhase.Pending)
