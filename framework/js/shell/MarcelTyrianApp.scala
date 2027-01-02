package marcel.shell

import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.traverse.*
import io.circe.{Decoder as CirceDecoder, Encoder as CirceEncoder}
import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.async.*
import marcel.core.*
import marcel.entity.*
import marcel.native.*
import marcel.policy.*
import marcel.read.*
import marcel.routes.*
import marcel.rules.*
import marcel.sync.*
import marcel.page.*
import marcel.platform.*
import marcel.runtime.*
import marcel.runtime.db.SyncCacheRepo
import marcel.effects.BrowserClock
import marcel.http.{AbortingPost, CommandOutbox, retryingOnFailures}
import marcel.i18n.{
  t,
  CopyText,
  FrameworkCopy,
  I18n,
  BrowserI18nBootstrap,
  I18nPayload,
  Message,
  Messages,
  StoredI18nPayload
}
import marcel.runtime.stores.{I18nPayloadStore, StoredCatalog}
import marcel.transport.*
import marcel.ui.{
  empty,
  BusyButtons,
  LoadingView,
  NotFoundView,
  Toaster,
  ToasterSide,
  ToastId,
  ToastItem,
  ToastVariant
}
import org.scalajs.dom.{PageTransitionEvent, URL, VisibilityState, window}
import snabbdom.ServerPage
import tyrian.*
import tyrian.Html.*
import tyrian.http.*
import tyrian.websocket.*

import java.net.URLDecoder
import java.time.Instant
import scala.concurrent.duration.{DurationInt, DurationLong}
import scala.scalajs.js

/** Runs typed pages against a server-validated view with separate optimistic rows. Page
  * initialization and subscriptions wait for the current view and locale. Replacing the browser
  * identity discards its user-specific state.
  */
abstract class MarcelTyrianApp[Page[+_], PageMsg, AppState, AppMsg, S, AuthContext](using
    schemaEntities: SchemaEntities[S],
    authContextDecoder: CirceDecoder[AuthContext],
    authContextEncoder: CirceEncoder[AuthContext],
    pageModelEvidence: => PageModel[Page]
) extends TyrianIOApp[
      MarcelTyrianApp.Msg[PageMsg, AppMsg, AuthContext, Page[Any]],
      MarcelTyrianApp.Model[Page[Any], AppState, AuthContext]
    ]:
  import MarcelTyrianApp.{
    CachePhase,
    CommandResult,
    ConnectionNotice,
    ConnectionObservation,
    Model,
    Msg,
    SessionLifecycle,
    SignInCause
  }

  import ClientSync.SocketAttempt

  private type AppPage = Page[Any]
  private lazy val pageModel: PageModel[Page] = pageModelEvidence

  def initialPage: AppPage

  /** Shared across navigation and reconnects; reset on logout or browser identity change. */
  def initialAppState: AppState

  /** App-global subscriptions start after the current authorized view and locale arrive and remain
    * active across navigation, including the framework 404. Tyrian retains subscriptions by
    * identity: include a semantic generation in the local id when its observable or message mapping
    * changes. Session replacement changes their namespace; logout ends them before navigation.
    */
  def appSubscriptions(
      @scala.annotation.unused appState: AppState
  ): Sub[IO, AppMsg] = Sub.None

  /** Handles app-global messages without a page epoch. The default leaves global state unchanged,
    * which is sufficient when `AppMsg` is `Nothing`.
    */
  def updateApp(
      appState: AppState,
      @scala.annotation.unused msg: AppMsg
  ): (AppState, Cmd[IO, AppMsg]) =
    (appState, Cmd.None)

  /** Wraps every page and the framework 404, where `currentUrl` is `None`. */
  def viewApp(
      @scala.annotation.unused appState: AppState,
      @scala.annotation.unused db: TypedDb[S],
      @scala.annotation.unused viewer: Viewer,
      @scala.annotation.unused authContext: AuthContext,
      @scala.annotation.unused currentUrl: Option[InternalUrl],
      pageContent: Html[AppViewMsg[PageMsg, AppMsg]]
  ): Html[AppViewMsg[PageMsg, AppMsg]] = pageContent

  /** The app's copy manifest — `app.Copy.definitions`. Same value the JVM root declares; the shell
    * installs it so schema-driven rendering can fall back to the English the app actually wrote.
    */
  def copy: marcel.i18n.CopyCatalog = marcel.i18n.CopyCatalog.empty

  /** Always `AppRoutes.table`; links come from `AppRoutes.table.urlFor`. */
  def routes: Routes[AppPage, ? <: Tuple]

  /** The same declaration `AppMain` hands the server. The browser tab shows a public page's title
    * while that page is open, and the title of `web/index.html` on every other page.
    */
  def publicPages: PublicPages = PublicPages.none

  /** Shared declaration used by command checks; the server supplies its current context. */
  def readPolicy: ReadPolicy.Aux[S, AuthContext]

  /** The app's declared cross-entity invariants (the cross-compiled `AppInvariants`). The shell
    * evaluates them on optimistic dispatch, after the same on-delete expansion the writer applies,
    * so a violating command ("capacity full") is rejected before the POST. A delete that hits a
    * `Restrict` referrer skips them, and the server decides.
    */
  def invariants: InvariantSet

  /** Compile-time-validated auth tiers for the Page enum. Always `PageTiers.derived[Page[Any]]` —
    * the macro fails compilation when a Page case doesn't extend exactly one of `PublicPage` /
    * `AuthedPage`.
    */
  def pageTiers: PageTiers[AppPage]

  /** Renders an authorized public view with an optional admitted user and complete context.
    * Optimistic rows may differ from the confirmed data used by command authorization. Rendering
    * does not authorize commands; the server enforces their current access rules.
    */
  def viewPublic[M](
      page: Page[M] & PublicPage,
      appState: AppState,
      db: TypedDb[S],
      viewer: Viewer,
      authContext: AuthContext
  ): Html[PageMsg]

  /** Renders only after the current server view admits the user. */
  def viewAuthed[M](
      page: Page[M] & AuthedPage,
      appState: AppState,
      db: TypedDb[S],
      user: User,
      authContext: AuthContext
  ): Html[PageMsg]

  /** Handles a public-page event after the current server view and locale arrive. The framework
    * preserves the page case, route and identity fields when replacing its model. Rows may include
    * optimistic previews; the context belongs to the confirmed server view.
    */
  def updatePublic[M](
      page: Page[M] & PublicPage,
      appState: AppState,
      db: TypedDb[S],
      viewer: Viewer,
      authContext: AuthContext,
      msg: PageMsg
  ): (M, PageEffect[PageMsg, S, AuthContext])

  def updateAuthed[M](
      page: Page[M] & AuthedPage,
      appState: AppState,
      db: TypedDb[S],
      user: User,
      authContext: AuthContext,
      msg: PageMsg
  ): (M, PageEffect[PageMsg, S, AuthContext])

  /** Structural scan delivering command lifecycle events into the handles inside the current page's
    * model. Always `HandleScan.derived` — the shell uses it to unlock forms/`ActionHandle`s and
    * attach rejection errors automatically. There are no per-app lifecycle overrides: completion is
    * framework code that cannot be forgotten.
    */
  def handleLifecycle: HandleScan[AppPage]

  /** Optional hook for successful command POSTs — for app BEHAVIOR after confirmation (navigate to
    * the created entity using the real ref carried by `confirmed.patch`, fire a follow-up Cmd,
    * toast), NOT for lifecycle bookkeeping: the originating form/`ActionHandle` is already unlocked
    * by the shell before this runs, whether or not you override it. A success VIEW usually needs no
    * hook at all — render on `handle.confirmed`, which the unlock just set.
    *
    * Guard by command with `confirmed.is(SomeCommand)` — never by reading `handle.lastReqId`, which
    * the unlock already cleared by the time this runs.
    *
    * Runs only in the originating page epoch after current page access and entity guards. Navigate
    * with `PageEffect.Navigate(AppRoutes.table.urlFor[Page.X](...))`.
    */
  def commandConfirmed[M](
      @scala.annotation.unused page: Page[M],
      @scala.annotation.unused confirmed: ConfirmedCommand
  ): Option[(M, PageEffect[PageMsg, S, AuthContext])] =
    None

  /** Optional per-page init. Runs the first time a page is entered (boot or navigation). Override
    * to fetch detail data, focus an input, navigate after inspecting loaded state, etc. Browser
    * work is `PageEffect.Run`; the default is `PageEffect.None`.
    */
  def initPage(
      @scala.annotation.unused page: AppPage
  ): PageEffect[PageMsg, S, AuthContext] = PageEffect.None

  /** Subscriptions owned by the current page. They run only while that page is visible. Navigation
    * requests cleanup and changes the scoped subscription identity, even when both pages use the
    * same local id. Tyrian runs finalizers asynchronously, so a late callback from the previous
    * page can overlap the next observer; the page epoch rejects its message.
    */
  def pageSubscriptions(
      @scala.annotation.unused page: AppPage
  ): Sub[IO, PageMsg] = Sub.None

  /** Optional hook fired when the server REJECTS this session's presence announce — the secret it
    * holds is unknown or expired (e.g. after a server restart or a registry sweep). Presence is
    * self-healing: the app must re-run its identity/join flow to re-register the SAME subject (it
    * knows its own subject — this never recreates the identity, so there's no collision), then
    * re-emit `PageEffect.SetPresence(Some(secret))` so the shell re-announces. The shell only
    * DELIVERS the signal (it doesn't know any app's join logic) and rate-limits it (see the backoff
    * in the `presence.rejected` handler) so a reject storm can't loop tightly.
    *
    * Return `Some((model, effect))` — routed through the same path as a page update / a
    * `commandConfirmed` result, so every effect gets full treatment. Default is `None` (ignore; the
    * subject simply shows offline to others until the app re-registers).
    */
  def presenceRejected[M](
      @scala.annotation.unused page: Page[M]
  ): Option[(M, PageEffect[PageMsg, S, AuthContext])] =
    None

  /** The live presence view for the current render — pages read `App.connections.isOnline(ref)`.
    * Backed by the shell model's `presenceOnline` set, mirrored into `PresenceRuntime` by
    * `displayDb` (the single page-facing gateway) before any page view/update runs, exactly as
    * `ClientSlices.sync` mirrors slice covering.
    */
  final def connections: Connections = new Connections(PresenceRuntime.current)

  /** Shown until a server-validated view and locale are ready. Protected pages cannot bypass it. */
  def loadingView: Html[Nothing] = LoadingView.default

  def toasterSide: ToasterSide = ToasterSide.BottomRight

  /** Technical-side error channel: full detail (parser error, payload, stack) goes to
    * `console.error` so a developer inspecting devtools can correlate the user's banner with what
    * actually broke. Pair every user-facing error message with one of these.
    */
  def logTechnical(detail: String): Cmd[IO, Nothing] =
    Cmd.SideEffect(IO {
      org.scalajs.dom.console.error(s"[marcel] $detail")
    })

  /** Mints a new `clientReqId` for a command. RFC 4122 UUIDv4 built from 16 random bytes — portable
    * across scalajs-dom versions (no dependency on Crypto.randomUUID). Echoed back by the server in
    * `DbPatch.clientReqIds` or structured command errors so the local-first overlay can reconcile
    * with the confirmed Db. Pages only need this when they want to track a specific dispatched
    * command's confirmation via `PageEffect.Command(..., reqId = Some(id))`.
    */
  def newClientReqId(): ClientReqId =
    ClientReqId.fresh()

  private lazy val initialPageUrl: InternalUrl =
    routes
      .destinationOf(initialPage)
      .getOrElse(throw IllegalStateException("no route owns initialPage"))

  private lazy val entityDefs: Map[EntityName, EntityDef[?]] =
    schemaEntities.list.map(e => e.name -> e).toMap

  private val cacheReadBudget = 100.millis
  private val pageFocus = PageFocus()

  private lazy val schemaHash: SyncSchemaHash = SyncSchema.hash(entityDefs)
  private lazy val ephemeralEntityNames: Set[EntityName] =
    entityDefs.collect { case (name, definition) if definition.ephemeral => name }.toSet

  private def confirmedCache(
      model: Model[AppPage, AppState, AuthContext]
  ): Option[SyncCacheRecordV2[AuthContext]] =
    model.sync.confirmed.map { snapshot =>
      val durable = SyncCacheProjection.durable(snapshot, ephemeralEntityNames)
      SyncCacheRecordV2(
        2,
        model.sync.identity,
        schemaHash,
        durable,
        SyncCacheProjection.principal(durable.viewer)
      )
    }

  private def historicalCache(
      model: Model[AppPage, AppState, AuthContext]
  ): Option[SyncCacheRecordV2[AuthContext]] =
    model.cache match
      case CachePhase.Pending => None
      case CachePhase.Settled(record) => record

  private def stagedCache(
      model: Model[AppPage, AppState, AuthContext]
  ): Option[SyncCacheRecordV2[AuthContext]] =
    confirmedCache(model).orElse(historicalCache(model))

  private def coverRequest(
      model: Model[AppPage, AppState, AuthContext],
      covers: Set[CoveringKey]
  ): SyncCoverRequest =
    SyncCoverRequest(covers, stagedCache(model).map(SyncCacheProjection.offer))

  private def bootstrapSnapshot(
      offered: Option[SyncCacheRecordV2[AuthContext]],
      result: SyncBootstrap[AuthContext]
  ): Option[AuthorizedSnapshot[AuthContext]] =
    result match
      case SyncBootstrap.FullSnapshot(snapshot) => Some(snapshot)
      case reuse: SyncBootstrap.ReuseCache[AuthContext] =>
        offered.flatMap(record =>
          SyncCacheProjection.reuse(reuse, record, ephemeralEntityNames).toOption
        )

  private def loadCacheCmd(
      model: Model[AppPage, AppState, AuthContext]
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    val load = SyncCacheRepo.load[AuthContext](model.sync.identity, schemaHash)
    Cmd.Run(
      load.timeoutTo(cacheReadBudget, IO.pure(None)).handleError(_ => None),
      record => Msg.Session(model.sync.session, Msg.CacheChecked(record))
    )

  private def persistCacheCmd(
      model: Model[AppPage, AppState, AuthContext]
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    confirmedCache(model).fold(Cmd.None: Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) {
      record =>
        Cmd.SideEffect(SyncCacheRepo.persist(record))
    }

  private def currentIdentity: SyncIdentity = SyncIdentity.of(storedIdentity)

  private def confirmedRows(model: Model[AppPage, AppState, AuthContext]): RawDb =
    model.sync.confirmed.fold(Map.empty: RawDb)(_.rows)

  private def syncFrame(
      model: Model[AppPage, AppState, AuthContext],
      attempt: ClientSync.SocketAttempt,
      frame: SyncClientFrame
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    model.ws
      .filter(_ => model.socketAttempt == attempt)
      .fold(
        Cmd.None: Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]
      )(_.publish[Msg[PageMsg, AppMsg, AuthContext, AppPage]](frame.asJson.noSpaces))

  private def applySync(
      model: Model[AppPage, AppState, AuthContext],
      input: ClientSync.Event[AuthContext]
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    input match
      case ClientSync.Event.Recover | ClientSync.Event.SocketOpened(_)
          if model.cache == CachePhase.Pending =>
        return (model, Cmd.None)
      case _ => ()
    val result = ClientSync.transition(model.sync, model.sync.session, input)
    val hasCurrentView = result.state.confirmed.isDefined
    val hasReceivedView = result.state.confirmed != model.sync.confirmed
    val hasHttpResponse = input match
      case ClientSync.Event.Succeeded(_) => true
      case _ =>
        result.acceptedSnapshotSource.exists {
          case ClientSync.RecoverySource.Http(_) => true
          case _ => false
        }
    val hasAcceptedStreamSnapshot = result.acceptedSnapshotSource.exists {
      case ClientSync.RecoverySource.Bootstrap(_) | ClientSync.RecoverySource.Rebase(_, _) => true
      case ClientSync.RecoverySource.Http(_) => false
    }
    val installed = model.copy(
      sync = result.state,
      socketCacheOffer = model.socketCacheOffer.filter { case (attempt, _) =>
        result.state.socket.exists {
          case ClientSync.ActiveSocket.AwaitingBootstrap(`attempt`, _, _) => true
          case _ => false
        }
      },
      presenceOnline = if hasAcceptedStreamSnapshot then Set.empty else model.presenceOnline
    )
    val (reached, reachedCommand) =
      if hasHttpResponse then linkUpdate(installed, ServerLink.Evidence.HttpReached)
      else (installed, Cmd.None)
    val initial =
      (hasCurrentView, reached.pendingRoute, reached.pendingProtectedPage) match
        case (true, Some(route), _) =>
          routeTo(reached.copy(pendingRoute = None), route)
        case (true, None, Some(page)) =>
          val entered =
            enterPage(reached.copy(pendingProtectedPage = None), page, navigation = None)
          settleEffect(
            entered.copy(shouldPushUrl =
              entered.shouldPushUrl || entered.model.pageEpoch != reached.pageEpoch
            )
          )
        case _ => settleEffect(initIfGateJustOpened(model, reached))
    val (guarded, initialCommand) = applyEntityGuard(
      initial._1,
      reachedCommand |+| initial._2
    )
    val (next, command) = result.effects.foldLeft((guarded, initialCommand)) {
      case ((current, accumulated), effect) =>
        val (handled, effectCommand) = interpretSyncEffect(current, effect)
        (handled, Cmd.Batch(accumulated, effectCommand))
    }
    val persisted = if hasReceivedView then Cmd.Batch(command, persistCacheCmd(next)) else command
    if model.actor.isDefined && next.actor.isEmpty && pageTiers.isAuthed(next.page) then
      (
        next.copy(pageEpoch = next.pageEpoch + 1),
        Cmd.Batch(persisted, signInCmd(SignInCause.LocationNeedsActor))
      )
    else if hasAcceptedStreamSnapshot then
      (recordConnectionNotice(next, ConnectionObservation.StreamAnswered), persisted)
    else (next, persisted)

  private val unavailableNoticeId = ToastId("marcel-page-read-unavailable")

  private def withUnavailableNotice(
      model: Model[AppPage, AppState, AuthContext],
      command: Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]],
      causes: List[String]
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    if causes.isEmpty then (model, command)
    else
      val notice = ToastItem(
        unavailableNoticeId,
        t(FrameworkCopy.pageReadUnavailable),
        None,
        ToastVariant.Error
      )
      (
        model.copy(toasts = notice :: model.toasts.filterNot(_.id == unavailableNoticeId)),
        Cmd.Batch(command, logTechnical(s"page read unavailable: ${causes.mkString(", ")}"))
      )

  private def editConflictNoticeId(clientReqId: ClientReqId): ToastId =
    ToastId(s"marcel-edit-conflict-$clientReqId")

  private def withEditConflictNotice(
      model: Model[AppPage, AppState, AuthContext],
      clientReqId: ClientReqId,
      errors: List[OperationError]
  ): Model[AppPage, AppState, AuthContext] =
    errors
      .find(OperationError.code(_) == FrameworkErrors.EditConflict)
      .fold(model) { conflict =>
        val title = t(OperationError.message(conflict))
        val notice = ToastItem(editConflictNoticeId(clientReqId), title, None, ToastVariant.Error)
        model.copy(
          toasts = notice :: model.toasts,
          editConflictNotices = model.editConflictNotices + clientReqId
        )
      }

  // A form filled in this update showed the rows this update read.
  private def rememberShown(
      model: Model[AppPage, AppState, AuthContext]
  ): Model[AppPage, AppState, AuthContext] =
    val position = for
      view <- model.optimistic
      cursor <- view.confirmed.basis match
        case DbBasis.At(cursor) => Some(cursor)
        case DbBasis.Detached => None
    yield cursor
    position.fold(model) { shown =>
      val page = handleLifecycle.transform(model.page, HandleEvent.Shown(shown))
      if page.asInstanceOf[AnyRef] eq model.page.asInstanceOf[AnyRef] then model
      else model.copy(page = page)
    }

  private val notSavedNoticeId = ToastId("marcel-command-not-saved")

  private def withNotSavedNotice(
      model: Model[AppPage, AppState, AuthContext],
      errors: List[OperationError]
  ): Model[AppPage, AppState, AuthContext] =
    if errors.exists(OperationError.code(_) == FrameworkErrors.OutdatedPage) then
      withNotSavedNotice(model, Message(FrameworkCopy.pageOutdated))
    else if errors.exists(_.isDefect) then
      withNotSavedNotice(model, Message(FrameworkCopy.saveFailed))
    else model

  private def withNotSavedNotice(
      model: Model[AppPage, AppState, AuthContext],
      message: Message
  ): Model[AppPage, AppState, AuthContext] =
    val notice = ToastItem(notSavedNoticeId, t(message), None, ToastVariant.Error)
    model.copy(toasts = notice :: model.toasts.filterNot(_.id == notSavedNoticeId))

  private def dismissSettledEditConflicts(
      model: Model[AppPage, AppState, AuthContext]
  ): Model[AppPage, AppState, AuthContext] =
    if model.editConflictNotices.isEmpty then model
    else
      val open =
        if model.notFound.isDefined then Set.empty
        else handleLifecycle.openEditConflicts(model.page).toSet
      val settled = (model.editConflictNotices -- open).map(editConflictNoticeId)
      model.copy(
        toasts = model.toasts.filterNot(toast => settled(toast.id)),
        editConflictNotices = model.editConflictNotices.intersect(open)
      )

  private def interpretSyncEffect(
      current: Model[AppPage, AppState, AuthContext],
      effect: ClientSync.Effect
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    effect match
      case ClientSync.Effect.Bootstrap(attempt, _, _) =>
        val offered = stagedCache(current)
        val next = current.copy(socketCacheOffer =
          offered
            .filter(_ => current.ws.isDefined && current.socketAttempt == attempt)
            .map(attempt -> _)
        )
        ClientSync
          .acceptedRequest(next.sync, ClientSync.RecoverySource.Bootstrap(attempt))
          .fold((next, Cmd.None)) { request =>
            val bootstrap = syncRequest(next, request, offered)
            val verifying = showVerification(next, request.commandIds)
            (verifying, syncFrame(verifying, attempt, SyncClientFrame.Bootstrap(bootstrap)))
          }
      case ClientSync.Effect.Rebase(attempt, generation, _, _) =>
        ClientSync
          .acceptedRequest(current.sync, ClientSync.RecoverySource.Rebase(attempt, generation))
          .fold((current, Cmd.None)) { request =>
            val verifying = showVerification(current, request.commandIds)
            val rebase =
              SyncClientFrame.Rebase(generation.value, syncRequest(verifying, request, None))
            (verifying, syncFrame(verifying, attempt, rebase))
          }
      case ClientSync.Effect.Fetch(generation, _, _)
          if current.link.reachability == ServerLink.Reachability.Unreachable(
            ServerLink.Cause.BrowserOffline
          ) =>
        val paused = ClientSync.transition(
          current.sync,
          current.sync.session,
          ClientSync.Event.RecoveryFailed(generation)
        )
        (current.copy(sync = paused.state), Cmd.None)
      case ClientSync.Effect.Fetch(generation, _, _) =>
        ClientSync
          .acceptedRequest(current.sync, ClientSync.RecoverySource.Http(generation))
          .fold((current, Cmd.None)) { request =>
            val verifying = showVerification(current, request.commandIds)
            (
              verifying,
              fetchAuthorized(
                verifying,
                generation,
                syncRequest(verifying, request, stagedCache(verifying))
              )
            )
          }
      case ClientSync.Effect.Subscribe(attempt, generation, cover) =>
        (
          current,
          syncFrame(current, attempt, SyncClientFrame.Subscribe(generation.value, cover))
        )
      case ClientSync.Effect.Watch(attempt, key) =>
        (current, syncFrame(current, attempt, SyncClientFrame.Watch(key)))
      case ClientSync.Effect.Unwatch(attempt, key) =>
        (current, syncFrame(current, attempt, SyncClientFrame.Unwatch(key)))
      case ClientSync.Effect.Close(attempt) =>
        linkUpdate(current, ServerLink.Instruction.Retire(attempt))
      case ClientSync.Effect.Confirm(receipt, commandName, epoch) =>
        settleConfirmation(current, receipt, commandName, epoch, requiresOwner = false)
      case ClientSync.Effect.ConfirmRecovered(receipt, commandName, epoch) =>
        settleConfirmation(current, receipt, commandName, epoch, requiresOwner = true)
      case ClientSync.Effect.Reject(id, errors, epoch) =>
        val settled = discardDelivery(current, id)
        if ownsCommand(current, id, epoch) then (rejectCommand(settled, id, errors), Cmd.None)
        else (settled, Cmd.None)
      case ClientSync.Effect.Unresolved(id, epoch) =>
        if ownsCommand(current, id, epoch) then
          (showRecoveryPhase(current, id, CommandRecoveryPhase.Retryable), Cmd.None)
        else (current, Cmd.None)
      case ClientSync.Effect.Waiting(id, epoch) =>
        if ownsCommand(current, id, epoch) then
          (
            showRecoveryPhase(current, id, CommandRecoveryPhase.Verifying),
            recheckCommand(current, id)
          )
        else (current, Cmd.None)
      case ClientSync.Effect.Recheck(id) => (current, recheckCommand(current, id))

  private def syncRequest(
      model: Model[AppPage, AppState, AuthContext],
      request: ClientSync.RecoveryRequest,
      offered: Option[SyncCacheRecordV2[AuthContext]]
  ): SyncBootstrapRequest =
    val owned =
      request.commandIds.filter(id => handleLifecycle.commandOwnership(model.page, id).isDefined)
    SyncBootstrapRequest(
      request.covers,
      offered.map(SyncCacheProjection.offer),
      request.watchedKeys,
      owned
    )

  private def showVerification(
      model: Model[AppPage, AppState, AuthContext],
      ids: Set[ClientReqId]
  ): Model[AppPage, AppState, AuthContext] =
    ids.foldLeft(model) { (current, id) =>
      current.sync.requests.get(id) match
        case Some(request) if request.lifecycle == ClientSync.RequestLifecycle.NeedsVerification =>
          showRecoveryPhase(current, id, CommandRecoveryPhase.Verifying)
        case _ => current
    }

  private def showRecoveryPhase(
      model: Model[AppPage, AppState, AuthContext],
      id: ClientReqId,
      phase: CommandRecoveryPhase
  ): Model[AppPage, AppState, AuthContext] =
    model.copy(page = handleLifecycle.transform(model.page, HandleEvent.Recovering(id, phase)))

  private val CommandVerificationInterval = 1.second

  private def recheckCommand(
      model: Model[AppPage, AppState, AuthContext],
      id: ClientReqId
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    Cmd.Run(
      IO.sleep(CommandVerificationInterval),
      (_: Unit) => Msg.Session(model.sync.session, Msg.VerifyCommand(id))
    )

  private def ownsCommand(
      model: Model[AppPage, AppState, AuthContext],
      id: ClientReqId,
      epoch: ClientSync.PageEpoch
  ): Boolean =
    epoch.value == model.pageEpoch && handleLifecycle.commandOwnership(model.page, id).isDefined

  private def discardDelivery(
      model: Model[AppPage, AppState, AuthContext],
      id: ClientReqId
  ): Model[AppPage, AppState, AuthContext] =
    model.copy(outbox = CommandOutbox.discard(model.outbox, Set(id)))

  private def settleConfirmation(
      model: Model[AppPage, AppState, AuthContext],
      receipt: CommandReceipt,
      commandName: CommandName,
      epoch: ClientSync.PageEpoch,
      requiresOwner: Boolean
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    val settled = discardDelivery(model, receipt.clientReqId)
    if epoch.value != model.pageEpoch then (settled, Cmd.None)
    else
      val unlocked = settled.copy(page =
        handleLifecycle.transform(
          model.page,
          HandleEvent.Confirm(receipt.clientReqId, receipt.compared)
        )
      )
      val canConfirm =
        !requiresOwner || handleLifecycle
          .commandOwnership(model.page, receipt.clientReqId)
          .contains(CommandOwnership.Active)
      if canConfirm && isPageContentVisible(unlocked) then
        confirmCommand(unlocked, receipt, commandName)
      else (unlocked, Cmd.None)

  private def discardAbandonedCommands(
      model: Model[AppPage, AppState, AuthContext]
  ): Model[AppPage, AppState, AuthContext] =
    val abandoned = model.sync.requests.iterator.collect {
      case (id, request)
          if request.lifecycle.isRecoveringCommand && !ownsCommand(model, id, request.pageEpoch) =>
        id
    }.toSet
    if abandoned.isEmpty then model
    else
      model.copy(
        sync = model.sync.copy(requests = model.sync.requests -- abandoned),
        outbox = CommandOutbox.discard(model.outbox, abandoned)
      )

  private def confirmCommand(
      unlocked: Model[AppPage, AppState, AuthContext],
      receipt: CommandReceipt,
      commandName: CommandName
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    val applied = commandConfirmed(
      unlocked.page,
      ConfirmedCommand(receipt.clientReqId, commandName, receipt.patch)
    ) match
      case Some((newPageModel, pageEffect)) =>
        interpretEffect(
          unlocked.copy(page = pageModel.replace(unlocked.page, newPageModel)),
          pageEffect.map(Msg.Page(unlocked.pageEpoch, _)),
          Set.empty
        )
      case None => AppliedEffect(unlocked, Cmd.None, shouldPushUrl = false)
    settleEffect(applied)

  private def signInCmd(cause: SignInCause): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    Cmd.SideEffect(IO {
      cause match
        case SignInCause.SessionRejected | SignInCause.SignedOut => clearSessionHint()
        case SignInCause.LocationNeedsActor | SignInCause.NavigationNeedsActor(_) => ()
      val returnPath = cause match
        case SignInCause.LocationNeedsActor | SignInCause.SessionRejected => currentReturnPath
        case SignInCause.NavigationNeedsActor(requested) =>
          returnPathOf(requested.destination.path, "")
        case SignInCause.SignedOut => None
      val signIn = new URL("auth/login", window.document.baseURI)
      returnPath.foreach(signIn.searchParams.set("next", _))
      window.location.href = signIn.href
    })

  private def currentReturnPath: Option[String] =
    val location = window.location
    AppBasePath
      .pagePath(location.pathname, AppBasePath.current)
      .flatMap(returnPathOf(_, location.search))

  private def returnPathOf(pagePath: String, query: String): Option[String] =
    Option.when(Routes.splitPath(pagePath).nonEmpty || query.nonEmpty)(
      Routes.relativeHref(pagePath) + query
    )

  private def clearSession(
      model: Model[AppPage, AppState, AuthContext],
      identity: SyncIdentity,
      lifecycle: SessionLifecycle
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    val sync = ClientSync
      .transition(model.sync, model.sync.session, ClientSync.Event.SessionChanged(identity))
      .state
    ClientSlices.reset(sync.session)
    LiveQueryRuntime.reset(sync.session)
    val reset = model.copy(
      sync = sync,
      cache = CachePhase.Settled(None),
      socketCacheOffer = None,
      outbox = CommandOutbox.empty,
      sessionLifecycle = lifecycle,
      pageEpoch = model.pageEpoch + 1,
      page = initialPage,
      appState = initialAppState,
      pendingRoute = None,
      pendingProtectedPage = None,
      notFound = None,
      presenceSecret = None,
      presenceOnline = Set.empty,
      lastPresenceRejectMs = 0d,
      toasts = Nil,
      ownCommands = Vector.empty,
      error = None
    )
    val (stopped, disconnect) = linkUpdate(reset, ServerLink.Instruction.Stop)
    (stopped, Cmd.Batch(disconnect, Cmd.SideEffect(IO(SyncCacheRepo.clear()))))

  private def resetSession(
      model: Model[AppPage, AppState, AuthContext]
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    val (reset, disconnect) = clearSession(model, currentIdentity, model.sessionLifecycle)
    val parked = reset.copy(pendingRoute = Some(routes.shownUrl(model.page, model.notFound)))
    val (connecting, connect) = linkUpdate(parked, ServerLink.Instruction.Restart)
    val (recovering, fetch) = startDbSync(connecting)
    (recovering, Cmd.Batch(disconnect, fetch, connect))

  private def displayDb(model: Model[AppPage, AppState, AuthContext]): TypedDb[S] =
    syncViewRuntimes(model, model.covers)
    optimisticOf(model).displayDb(entityDefs).as[S]

  private def syncViewRuntimes(
      model: Model[AppPage, AppState, AuthContext],
      covers: CoverState
  ): Unit =
    ClientSlices.sync(model.sync, covers)
    LiveQueryRuntime.sync(model.sync.session, model.sync.watchedKeys, model.sync.liveValues)
    PresenceRuntime.sync(model.presenceOnline)

  private def authContextOf(model: Model[AppPage, AppState, AuthContext]): AuthContext =
    model.authContext.getOrElse(throw IllegalStateException("authorized view has not arrived"))

  private def optimisticOf(model: Model[AppPage, AppState, AuthContext]): Optimistic.State =
    model.optimistic.getOrElse(throw IllegalStateException("authorized view has not arrived"))

  private def gateOpen(model: Model[AppPage, AppState, AuthContext]): Boolean =
    model.sessionLifecycle.isActive && model.hasConfirmedView && model.i18nReady

  private def isPageContentVisible(model: Model[AppPage, AppState, AuthContext]): Boolean =
    gateOpen(model) &&
      model.notFound.isEmpty &&
      (!pageTiers.isAuthed(model.page) || model.actor.isDefined)

  private def viewerOf(model: Model[AppPage, AppState, AuthContext]): Viewer =
    model.actor.fold(Viewer.Anonymous)(Viewer.LoggedIn(_))

  private def initIfGateJustOpened(
      before: Model[AppPage, AppState, AuthContext],
      after: Model[AppPage, AppState, AuthContext]
  ): AppliedEffect =
    if !isPageContentVisible(before) && isPageContentVisible(after) then
      interpretEffect(
        after,
        initPage(after.page).map(Msg.Page(after.pageEpoch, _)),
        Set(routes.toUrl(after.page))
      )
    else AppliedEffect(after, Cmd.None, shouldPushUrl = false)

  private def routeTo(
      model: Model[AppPage, AppState, AuthContext],
      pagePath: String
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    settleEffect(
      enterRoute(model, routes.matchUrlWithRoot(pagePath, initialPage), navigation = None)
    )

  private def enterRoute(
      model: Model[AppPage, AppState, AuthContext],
      destination: Either[String, MatchedRoute[AppPage]],
      navigation: Option[InternalUrl],
      visitedPageUrls: Set[String] = Set.empty
  ): AppliedEffect =
    destination match
      case Right(route) if route.requiresLogin && model.actor.isEmpty =>
        AppliedEffect(
          model.copy(error = None),
          signInCmd(
            navigation.fold(SignInCause.LocationNeedsActor)(SignInCause.NavigationNeedsActor(_))
          ),
          shouldPushUrl = false,
          visitedPageUrls
        )
      case _ =>
        destination.flatMap(_.resolve(confirmedRows(model))) match
          case Right(page) => enterPage(model, page, navigation, visitedPageUrls)
          case Left(path) =>
            AppliedEffect(
              notFoundAt(model, path),
              Cmd.None,
              shouldPushUrl = navigation.isDefined,
              visitedPageUrls
            )

  private def notFoundAt(
      model: Model[AppPage, AppState, AuthContext],
      path: String
  ): Model[AppPage, AppState, AuthContext] =
    model.copy(
      notFound = Some(path),
      pageEpoch = model.pageEpoch + 1,
      pendingProtectedPage = None
    )

  private def documentNavigationCmd(
      target: DocumentLocation
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    Cmd.SideEffect(IO {
      val documentUrl = target match
        case DocumentLocation.AppServed(path) => AppBasePath.appServedUrl(path, AppBasePath.current)
        case DocumentLocation.External(url) => url.value
      org.scalajs.dom.window.location.assign(documentUrl)
    })

  private def rejectIntoHandles(
      model: Model[AppPage, AppState, AuthContext],
      clientReqId: ClientReqId,
      errors: List[OperationError],
      isOutdatedPage: Boolean = false
  ): Model[AppPage, AppState, AuthContext] =
    val rejected =
      handleLifecycle.transform(model.page, HandleEvent.Reject(clientReqId, errors, isOutdatedPage))
    if rejected.asInstanceOf[AnyRef] ne model.page.asInstanceOf[AnyRef] then
      withEditConflictNotice(model.copy(page = rejected, error = None), clientReqId, errors)
    else
      val reason = errors.headOption
        .map(error => t(OperationError.message(error)))
        .getOrElse(t(FrameworkCopy.actionRejected))
      model.copy(error = Some(reason))

  private def rejectCommand(
      model: Model[AppPage, AppState, AuthContext],
      clientReqId: ClientReqId,
      errors: List[OperationError],
      isOutdatedPage: Boolean = false
  ): Model[AppPage, AppState, AuthContext] =
    val rejected = rejectIntoHandles(model, clientReqId, errors, isOutdatedPage)
    // Without a handle to refuse, the shell already shows the error.
    if rejected.error.isDefined then rejected else withNotSavedNotice(rejected, errors)

  private def applyEntityGuard(
      model: Model[AppPage, AppState, AuthContext],
      cmd: Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    settleEffect(AppliedEffect(model, cmd, shouldPushUrl = false))

  private def applyEntityGuard(appliedEffect: AppliedEffect): AppliedEffect =
    val model = appliedEffect.model
    if !isPageContentVisible(model) then appliedEffect
    else
      routes.entityGuard(model.page, confirmedRows(model)) match
        case None => appliedEffect
        case Some(Right(fallback)) =>
          val pageEntry = enterPage(
            model,
            fallback,
            navigation = None,
            visitedPageUrls = appliedEffect.visitedPageUrls
          )
          val accumulatedPageEntry = pageEntry.copy(
            command = Cmd.Batch(appliedEffect.command, pageEntry.command),
            shouldPushUrl = appliedEffect.shouldPushUrl || pageEntry.shouldPushUrl ||
              pageEntry.model.pageEpoch != model.pageEpoch,
            documentNavigation =
              pageEntry.documentNavigation.orElse(appliedEffect.documentNavigation)
          )
          if pageEntry.model.pageEpoch == model.pageEpoch then accumulatedPageEntry
          else applyEntityGuard(accumulatedPageEntry)
        case Some(Left(path)) =>
          appliedEffect.copy(
            model = notFoundAt(model, path)
          )

  // Every call follows the URL change, so window.location holds the target.
  def router: Location => Msg[PageMsg, AppMsg, AuthContext, AppPage] =
    case _: Location.Internal =>
      val location = org.scalajs.dom.window.location
      AppBasePath.pagePath(location.pathname, AppBasePath.current) match
        case Some(pagePath) if !Routes.isServerPath(pagePath) && !publicPages.isStatic(pagePath) =>
          Msg.RouteChanged(pagePath)
        case _ => Msg.ReplaceDocument(location.href)
    case external: Location.External => Msg.HardNavigate(external.href)

  private def adoptFragmentRoute(): Unit =
    val window = org.scalajs.dom.window
    val location = window.location
    if location.hash.startsWith("#/") then
      val (fragmentPath, fragmentQuery) = location.hash.drop(2).span(_ != '?')
      val pagePath = fragmentPath.split("/", -1).map(pageSegmentOfFragment).mkString("/")
      val target = new URL("./" + pagePath + fragmentQuery, window.document.baseURI)
      new org.scalajs.dom.URLSearchParams(location.search)
        .forEach((value, name) => target.searchParams.append(name, value))
      window.history.replaceState(null, "", target.href)

  // `#/` page URLs form-encoded String args (`+` for a space, dots unchanged).
  private def pageSegmentOfFragment(fragmentSegment: String): String =
    try summon[UrlArg[String]].show(URLDecoder.decode(fragmentSegment, "UTF-8"))
    catch case _: IllegalArgumentException => fragmentSegment

  def init(
      @scala.annotation.unused flags: Map[String, String]
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    installGlobalErrorHandlers()
    adoptFragmentRoute()
    val bootUrl = org.scalajs.dom.window.location.href
    I18n.installSource(copy)
    val bootstrap = BrowserI18nBootstrap.read
    val (openingI18n, i18nCmd) =
      bootstrap.flatMap(I18nPayloadStore.load(AppBasePath.current, _)) match
        case Some(StoredCatalog.Current(payload)) => (Some(payload), Cmd.None)
        case Some(StoredCatalog.Older(payload)) => (Some(payload), fetchI18n(fallback = None))
        case Some(StoredCatalog.Unrevisioned(payload)) => (None, fetchI18n(Some(payload)))
        case None => (None, fetchI18n(fallback = None))
    openingI18n.foreach(installI18n)
    val link = ServerLink.start[WebSocket[IO]](
      isBrowserOnline = org.scalajs.dom.window.navigator.onLine,
      wallClock()
    )
    val empty = Model[AppPage, AppState, AuthContext](
      sync = ClientSync.State.empty[AuthContext](currentIdentity),
      cache = CachePhase.Pending,
      link = link.state,
      page = initialPage,
      appState = initialAppState,
      pendingProtectedPage = None,
      pendingRoute = None,
      bootUrl = bootUrl,
      tabTitle = Option.when(!publicPages.isEmpty)(TabTitle.atBoot),
      pageEpoch = 0,
      notFound = None,
      error = None,
      toasts = Nil,
      presenceOnline = Set.empty,
      presenceSecret = None,
      lastPresenceRejectMs = 0d,
      i18nReady = openingI18n.isDefined,
      sessionLifecycle = SessionLifecycle.Active()
    )
    ClientSlices.reset(empty.sync.session)
    LiveQueryRuntime.reset(empty.sync.session)
    val pageEntry = enterPage(empty, initialPage, navigation = None)
    val (connecting, initialNetwork) = interpretLinkEffects(pageEntry.model, link.effects)
    val (syncing, syncCmd) = startDbSync(connecting)
    val cmd = Cmd.Batch(loadCacheCmd(syncing), i18nCmd, initialNetwork, syncCmd, pageEntry.command)
    (syncing, cmd)

  private def recordConnectionNotice(
      model: Model[AppPage, AppState, AuthContext],
      observation: ConnectionObservation
  ): Model[AppPage, AppState, AuthContext] =
    model.sessionLifecycle match
      case SessionLifecycle.Active(notice) =>
        val next = (notice, model.status, observation) match
          case (
                ConnectionNotice.Starting,
                ServerLink.Status.Live | ServerLink.Status.Reconnecting,
                _
              ) if gateOpen(model) =>
            ConnectionNotice.Quiet
          case (
                ConnectionNotice.Quiet | ConnectionNotice.Restored(_),
                ServerLink.Status.Unreachable(_),
                _
              ) =>
            ConnectionNotice.Lost(t(FrameworkCopy.connectionLost))
          case (
                ConnectionNotice.Lost(_),
                ServerLink.Status.Live,
                ConnectionObservation.StreamAnswered
              )
              if gateOpen(model) && model.link.reachability == ServerLink.Reachability.Reached &&
                model.sync.phase == ClientSync.Phase.Ready =>
            ConnectionNotice.Restored(t(FrameworkCopy.connectionRestored))
          case _ => notice
        if next == notice then model
        else model.copy(sessionLifecycle = SessionLifecycle.Active(next))
      case SessionLifecycle.Exiting => model

  def update(
      model: Model[AppPage, AppState, AuthContext]
  ): Msg[PageMsg, AppMsg, AuthContext, AppPage] => (
      Model[AppPage, AppState, AuthContext],
      Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]
  ) =
    msg =>
      try
        val (next, command) = shellUpdate(model)(msg)
        if next.pageEpoch != model.pageEpoch then pageFocus.pageEntered()
        msg match
          case Msg.Page(_, _) | Msg.Session(_, Msg.App(_)) => pageFocus.messageHandled()
          case _ => ()
        val (modelWithTitle, titleCommand) = retitle(
          recordConnectionNotice(
            rememberShown(dismissSettledEditConflicts(discardAbandonedCommands(next))),
            ConnectionObservation.ShellUpdated
          )
        )
        (modelWithTitle, titleCommand.fold(command)(Cmd.Batch(command, _)))
      catch
        case failure: Throwable =>
          reportClientError(
            s"update threw: ${describeThrowable(failure)}",
            stackOf(failure)
          )
          (model.copy(error = Some(t(FrameworkCopy.updateThrew))), Cmd.None)

  private def retitle(
      model: Model[AppPage, AppState, AuthContext]
  ): (Model[AppPage, AppState, AuthContext], Option[Cmd[IO, Nothing]]) =
    val isPageKnown = gateOpen(model) && (model.notFound.isDefined || isPageContentVisible(model))
    model.tabTitle.filter(_ => isPageKnown) match
      case None => (model, None)
      case Some(shownTitle) =>
        val openTitle = shownTitle.follow(
          TitleSource(
            Routes.pathOf(routes.shownUrl(model.page, model.notFound)),
            if model.notFound.isDefined then PublicPages.none else publicPages,
            confirmedRows(model),
            I18n.current
          )
        )
        (
          model.copy(tabTitle = Some(openTitle)),
          Option.when(openTitle.text != shownTitle.text)(
            Cmd.SideEffect(IO(window.document.title = openTitle.text))
          )
        )

  private def failRecovery(
      model: Model[AppPage, AppState, AuthContext],
      generation: ClientSync.Generation,
      evidence: ServerLink.Evidence,
      reason: String
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    model.sync.phase match
      case ClientSync.Phase.Recovering(`generation`, _, _, _) =>
        val (observed, observation) = linkUpdate(model, evidence)
        val (next, command) = applySync(observed, ClientSync.Event.RecoveryFailed(generation))
        (
          next,
          Cmd.Batch(observation, command, logTechnical(s"Authorized snapshot failed: $reason"))
        )
      case _ => (model, Cmd.None)

  private def outboxUpdate(
      model: Model[AppPage, AppState, AuthContext],
      event: CommandOutbox.Event[CommandResult[AuthContext]]
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    val result = CommandOutbox.transition(model.outbox, event, wallClock())
    result.directives.foldLeft(
      (
        model.copy(outbox = result.outbox),
        Cmd.None: Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]
      )
    ) { case ((current, accumulated), directive) =>
      val (next, command) = directive match
        case CommandOutbox.Directive.Send(command, abortAt) =>
          (current, postCommand(current, command, abortAt))
        case CommandOutbox.Directive.Settled(clientReqId, outcome) =>
          settleCommand(current, clientReqId, outcome)
      (next, Cmd.Batch(accumulated, command))
    }

  private def settleCommand(
      model: Model[AppPage, AppState, AuthContext],
      clientReqId: ClientReqId,
      outcome: CommandOutbox.Outcome[CommandResult[AuthContext]]
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    def verify() =
      val canReachServer = model.status.refusal.isEmpty
      val phase =
        if canReachServer then CommandRecoveryPhase.Verifying
        else CommandRecoveryPhase.WaitingForConnection
      val retained = showRecoveryPhase(model, clientReqId, phase)
      val (uncertain, suppressed) = applySync(retained, ClientSync.Event.Uncertain(clientReqId))
      if canReachServer then
        val (recovering, recovery) = applySync(uncertain, ClientSync.Event.Recover)
        (recovering, Cmd.Batch(suppressed, recovery))
      else (uncertain, suppressed)
    outcome match
      case CommandOutbox.Outcome.Decided(CommandResult.Applied(response)) =>
        applySync(model, ClientSync.Event.Succeeded(response))
      case _ if !model.sync.isAwaitingResponse(clientReqId) => (model, Cmd.None)
      case CommandOutbox.Outcome.Decided(CommandResult.Rejected(response)) =>
        val (rolledBack, recovery) = applySync(model, ClientSync.Event.Failed(clientReqId))
        applyEntityGuard(
          rejectCommand(rolledBack, clientReqId, response.errors, response.isOutdatedPage),
          recovery
        )
      case CommandOutbox.Outcome.GaveUp(CommandOutbox.AppliedOnServer.No) =>
        val (failed, failure) =
          failCommand(model, clientReqId, Message(FrameworkCopy.commandNotSavedWhileUpdating))
        (failed, Cmd.Batch(failure, logTechnical("Command refused until its deadline")))
      case CommandOutbox.Outcome.GaveUp(CommandOutbox.AppliedOnServer.Maybe) => verify()

  private def failCommand(
      model: Model[AppPage, AppState, AuthContext],
      clientReqId: ClientReqId,
      message: Message
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    val (rolledBack, recovery) = applySync(
      model,
      ClientSync.Event.Failed(clientReqId)
    )
    val unlocked =
      handleLifecycle.transform(rolledBack.page, HandleEvent.Fail(clientReqId, message))
    val hasConsumedHandle = unlocked.asInstanceOf[AnyRef] ne rolledBack.page.asInstanceOf[AnyRef]
    val next =
      if hasConsumedHandle then rolledBack.copy(page = unlocked, error = None)
      else rolledBack.copy(error = Some(t(message)))
    applyEntityGuard(next, recovery)

  private def discardMessage(
      message: Msg[PageMsg, AppMsg, AuthContext, AppPage]
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] = message match
    case Msg.Session(_, nested) => discardMessage(nested)
    case Msg.Link(ServerLink.SocketEvent.Allocated(_, socket)) => socket.disconnect
    case _ => Cmd.None

  private def shellUpdate(
      model: Model[AppPage, AppState, AuthContext]
  ): Msg[PageMsg, AppMsg, AuthContext, AppPage] => (
      Model[AppPage, AppState, AuthContext],
      Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]
  ) =
    case Msg.Session(session, message) =>
      if session == model.sync.session then shellUpdate(model)(message)
      else (model, discardMessage(message))

    case Msg.LogoutCompleted() if model.sessionLifecycle == SessionLifecycle.Exiting =>
      (model, signInCmd(SignInCause.SignedOut))

    case message if model.sessionLifecycle == SessionLifecycle.Exiting =>
      (model, discardMessage(message))

    case Msg.LogoutCompleted() | Msg.NoOp() => (model, Cmd.None)

    case Msg.IdentityChanged() =>
      if currentIdentity == model.sync.identity then (model, Cmd.None) else resetSession(model)

    case Msg.CacheChecked(record) =>
      model.cache match
        case CachePhase.Settled(_) => (model, Cmd.None)
        case CachePhase.Pending =>
          val covers = record.toList.flatMap(_.snapshot.covers.keys).toSet
          val staged = model.copy(
            cache = CachePhase.Settled(record),
            sync = model.sync.copy(desired = model.sync.desired ++ covers)
          )
          val (withSocket, bootstrap) =
            if staged.wsReady then
              applySync(staged, ClientSync.Event.SocketOpened(staged.socketAttempt))
            else (staged, Cmd.None)
          val (recovering, fetch) = startDbSync(withSocket)
          (recovering, Cmd.Batch(bootstrap, fetch))

    case Msg.Sync(input) => applySync(model, input)

    case Msg.Unauthorized() =>
      val (empty, disconnect) =
        clearSession(model, SyncIdentity.of(None), SessionLifecycle.Exiting)
      (empty, Cmd.Batch(disconnect, signInCmd(SignInCause.SessionRejected)))

    case Msg.App(_) if !gateOpen(model) => (model, Cmd.None)

    case Msg.App(appMsg) =>
      val (nextAppState, appCmd) = updateApp(model.appState, appMsg)
      (
        model.copy(appState = nextAppState),
        appCmd.map(message => Msg.Session(model.sync.session, Msg.App(message)))
      )

    case Msg.DrainPageReads() => (model, drainPageReadsCmd(model.sync.session))

    case Msg.PageReadsDrained(misses, unavailable) =>
      val (demanded, command) =
        if misses.isEmpty then (model, Cmd.None)
        else applySync(model, ClientSync.Event.Demand(misses.toSet))
      val causes = unavailable.toList
        .sortBy((key, _) => (key.entity.value, key.ref.value))
        .map((key, failure) => s"history ${key.entity.value}/${key.ref.value}: $failure")
      withUnavailableNotice(demanded, command, causes)

    case Msg.LiveQueryReads(readKeys, unavailableKeys) =>
      val (watching, command) = applySync(model, ClientSync.Event.Watched(readKeys))
      val causes = unavailableKeys.toList
        .sortBy(_._1)
        .map((key, cause) => s"live query ${key.name.value} $cause")
      withUnavailableNotice(watching, command, causes)

    case Msg.RouteChanged(pagePath) =>
      if !model.hasConfirmedView then (model.copy(pendingRoute = Some(pagePath)), Cmd.None)
      else routeTo(model, pagePath)

    case Msg.HardNavigate(url) =>
      (model, Cmd.SideEffect(IO(org.scalajs.dom.window.location.assign(url))))

    // The URL is already the current entry, so loading must not push.
    case Msg.ReplaceDocument(url) =>
      if url == model.bootUrl then (notFoundAt(model, new URL(url).pathname), Cmd.None)
      else (model, Cmd.SideEffect(IO(org.scalajs.dom.window.location.replace(url))))

    case Msg.SyncTransportFailed(generation, reason) =>
      failRecovery(model, generation, ServerLink.Evidence.HttpFailed, reason)

    case Msg.SyncResponseUnusable(generation, reason) =>
      failRecovery(model, generation, ServerLink.Evidence.HttpReached, reason)

    case Msg.CommandAnswered(clientReqId, answer) =>
      val (observed, observation) = answer match
        case CommandOutbox.Answer.DeadlinePassed => (model, Cmd.None)
        case CommandOutbox.Answer.Uncertain => linkUpdate(model, ServerLink.Evidence.HttpFailed)
        case CommandOutbox.Answer.Refused | CommandOutbox.Answer.OutcomeUnknown |
            CommandOutbox.Answer.Decided(_) =>
          linkUpdate(model, ServerLink.Evidence.HttpReached)
      val (answered, settled) =
        outboxUpdate(observed, CommandOutbox.Event.Answered(clientReqId, answer))
      (answered, Cmd.Batch(observation, settled))

    case Msg.CommandReplyUnreadable(clientReqId, reason) =>
      val (next, command) =
        shellUpdate(model)(Msg.CommandAnswered(clientReqId, CommandOutbox.Answer.OutcomeUnknown))
      (
        next,
        Cmd.Batch(
          command,
          logTechnical(s"Command response had an unreadable sync receipt: $reason")
        )
      )

    case Msg.VerifyCommand(id)
        if model.status.refusal.isEmpty && model.sync.pendingCommandIds(id) =>
      applySync(model, ClientSync.Event.Recover)
    case Msg.VerifyCommand(_) => (model, Cmd.None)

    case Msg.OutboxWoke() => outboxUpdate(model, CommandOutbox.Event.Woke)

    case Msg.QueryResolved(epoch, updatePage) =>
      val (reached, evidence) = linkUpdate(model, ServerLink.Evidence.HttpReached)
      if epoch == model.pageEpoch then (reached.copy(page = updatePage(reached.page)), evidence)
      else (reached, evidence)

    case Msg.QueryRejected(reqId, errors) =>
      linkUpdate(
        rejectIntoHandles(model, ClientReqId(reqId), errors),
        ServerLink.Evidence.HttpReached
      )

    case Msg.QueryFailed(epoch, reqId, evidence, reason) =>
      val clientReqId = ClientReqId(reqId)
      val isCurrentPageQuery =
        epoch == model.pageEpoch && handleLifecycle.bindQuery(model.page, clientReqId).isDefined
      val (failed, observation) =
        if isCurrentPageQuery then
          val queryFailure = Message(FrameworkCopy.queryTransportFailed)
          val failedPage =
            handleLifecycle.transform(model.page, HandleEvent.Fail(clientReqId, queryFailure))
          linkUpdate(model.copy(page = failedPage), evidence)
        else if evidence == ServerLink.Evidence.HttpReached then linkUpdate(model, evidence)
        else (model, Cmd.None)
      (failed, Cmd.Batch(observation, logTechnical(s"Query failed: $reason")))

    case Msg.I18nLoaded() =>
      val next = model.copy(i18nReady = true)
      settleEffect(initIfGateJustOpened(model, next))

    case Msg.ServerPageOverdue() => (model.copy(isServerPageOverdue = true), Cmd.None)

    case Msg.ClearError() => (model.copy(error = None), Cmd.None)

    case Msg.FieldErrorsUnshown(found) =>
      val page = found.foldLeft(model.page)((page, unshown) =>
        handleLifecycle.transform(page, HandleEvent.Unshown(unshown.refusal, unshown.fields))
      )
      val firstDrawings = found.filter(_.isFirstDrawing)
      // A page may draw neither the fields nor the general errors.
      firstDrawings.filter(unshown => unshown.isNoneShown || unshown.hasUncustomized).foreach {
        unshown =>
          reportClientError(
            s"command ${unshown.refusal.command.value} was refused for fields the page does not " +
              s"show: ${unshown.fields.toList.sorted.mkString(", ")}",
            ""
          )
      }
      val withPlacedMessages = model.copy(page = page)
      val needingNotice =
        firstDrawings.filter(unshown => unshown.isNoneShown && unshown.hasUncustomized)
      val next =
        if needingNotice.exists(_.refusal.isOutdatedPage) then
          withNotSavedNotice(withPlacedMessages, Message(FrameworkCopy.pageOutdated))
        else if needingNotice.nonEmpty && !model.toasts.exists(_.id == notSavedNoticeId) then
          withNotSavedNotice(withPlacedMessages, Message(FrameworkCopy.saveFailed))
        else withPlacedMessages
      (next, Cmd.None)

    case Msg.DismissToast(id) =>
      (model.copy(toasts = model.toasts.filterNot(_.id == id)), Cmd.None)

    case Msg.Link(event) => linkUpdate(model, event)

    case Msg.WsMessage(attempt, frame) if attempt == model.socketAttempt =>
      frame match
        case SyncServerFrame.Pong =>
          val (next, command) = linkUpdate(model, ServerLink.SocketEvent.Ponged(attempt))
          (recordConnectionNotice(next, ConnectionObservation.StreamAnswered), command)
        case SyncServerFrame.Bootstrap(result) =>
          val isExpected = model.sync.socket.exists {
            case ClientSync.ActiveSocket.AwaitingBootstrap(`attempt`, _, _) => true
            case _ => false
          }
          if !isExpected then (model, Cmd.None)
          else
            bootstrapSnapshot(
              model.socketCacheOffer.collect { case (`attempt`, record) =>
                record
              },
              result
            ) match
              case Some(snapshot) =>
                applySync(
                  model,
                  ClientSync.Event.Snapshot(ClientSync.RecoverySource.Bootstrap(attempt), snapshot)
                )
              case None =>
                val (retired, replace) = linkUpdate(
                  model.copy(cache = CachePhase.Settled(None)),
                  ServerLink.Instruction.Retire(attempt)
                )
                val (retrying, recovery) = startDbSync(retired)
                (
                  retrying,
                  Cmd.Batch(
                    replace,
                    recovery,
                    logTechnical("Cache bootstrap rejected: no matching offered projection")
                  )
                )
        case SyncServerFrame.Rebase(generation, snapshot) =>
          applySync(
            model,
            ClientSync.Event.Snapshot(
              ClientSync.RecoverySource
                .Rebase(attempt, ClientSync.Generation(generation)),
              snapshot
            )
          )
        case SyncServerFrame.Hydration(value) =>
          applySync(
            model,
            ClientSync.Event.Hydration(attempt, value)
          )
        case SyncServerFrame.Update(delta) =>
          applySync(
            model,
            ClientSync.Event
              .Delta(attempt, delta)
          )
        case SyncServerFrame.PresenceSnapshot(online) =>
          (model.copy(presenceOnline = online), Cmd.None)
        case SyncServerFrame.PresenceDelta(subject, connected) =>
          val nextOnline =
            if connected then model.presenceOnline + subject else model.presenceOnline - subject
          (model.copy(presenceOnline = nextOnline), Cmd.None)
        case SyncServerFrame.PresenceRejected if !isPageContentVisible(model) =>
          (model, Cmd.None)
        case SyncServerFrame.PresenceRejected =>
          val nowMs = js.Date.now()
          if nowMs - model.lastPresenceRejectMs < PresenceRejectBackoffMs then
            (model, logTechnical("presence-rejected ignored (within backoff window)"))
          else
            val gated = model.copy(lastPresenceRejectMs = nowMs)
            presenceRejected(gated.page) match
              case Some((newPageModel, effect)) =>
                applyEffect(
                  gated.copy(page = pageModel.replace(gated.page, newPageModel)),
                  effect.map(Msg.Page(gated.pageEpoch, _))
                )
              case None =>
                (
                  gated,
                  logTechnical(
                    "presence-rejected but no presenceRejected hook is defined; this subject shows " +
                      "offline to others until the app re-registers. Override MarcelTyrianApp.presenceRejected."
                  )
                )

    case Msg.WsMessageFailed(attempt, error) if attempt == model.socketAttempt =>
      (
        model.copy(error = Some(t(FrameworkCopy.lostServerUpdate))),
        logTechnical(s"WS frame decode failed: $error")
      )

    case Msg.WsMessage(_, _) | Msg.WsMessageFailed(_, _) => (model, Cmd.None)

    case Msg.Page(epoch, pm) =>
      if !gateOpen(model) || epoch != model.pageEpoch || model.notFound.isDefined then
        (model, Cmd.None)
      else
        val db = displayDb(model)
        val ctx = authContextOf(model)
        if pageTiers.isAuthed(model.page) then
          model.actor match
            case Some(user) =>
              val currentPage = model.page.asInstanceOf[AppPage & AuthedPage]
              applyPageUpdate(
                model,
                currentPage,
                updateAuthed(currentPage, model.appState, db, user, ctx, pm)
              )
            case None => (model, Cmd.None)
        else
          val currentPage = model.page.asInstanceOf[AppPage & PublicPage]
          applyPageUpdate(
            model,
            currentPage,
            updatePublic(currentPage, model.appState, db, viewerOf(model), ctx, pm)
          )

  private def applyPageUpdate[M](
      shellModel: Model[AppPage, AppState, AuthContext],
      currentPage: Page[M],
      updateResult: (M, PageEffect[PageMsg, S, AuthContext])
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    val (newPageModel, effect) = updateResult
    settleEffect(
      interpretEffect(
        shellModel.copy(page = pageModel.replace(currentPage, newPageModel)),
        effect.map(Msg.Page(shellModel.pageEpoch, _)),
        Set.empty
      )
    )

  private def applyEffect(
      model: Model[AppPage, AppState, AuthContext],
      effect: PageEffect[Msg[PageMsg, AppMsg, AuthContext, AppPage], S, AuthContext],
      visitedPageUrls: Set[String] = Set.empty
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    settleEffect(interpretEffect(model, effect, visitedPageUrls))

  private final case class AppliedEffect(
      model: Model[AppPage, AppState, AuthContext],
      command: Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]],
      shouldPushUrl: Boolean,
      visitedPageUrls: Set[String] = Set.empty,
      documentNavigation: Option[DocumentLocation] = None
  )

  private def settleEffect(
      appliedEffect: AppliedEffect
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    completeEffect(applyEntityGuard(appliedEffect))

  private def completeEffect(
      appliedEffect: AppliedEffect
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    val command = appliedEffect.documentNavigation match
      case Some(target) => Cmd.Batch(appliedEffect.command, documentNavigationCmd(target))
      case None if appliedEffect.shouldPushUrl =>
        val shownUrl = routes.shownUrl(appliedEffect.model.page, appliedEffect.model.notFound)
        Cmd.Batch(appliedEffect.command, Nav.pushUrl[IO](shownUrl))
      case None => appliedEffect.command
    (appliedEffect.model, command)

  private def interpretEffect(
      model: Model[AppPage, AppState, AuthContext],
      effect: PageEffect[Msg[PageMsg, AppMsg, AuthContext, AppPage], S, AuthContext],
      visitedPageUrls: Set[String]
  ): AppliedEffect =
    effect match
      case _ if model.sessionLifecycle == SessionLifecycle.Exiting =>
        AppliedEffect(model, Cmd.None, shouldPushUrl = false, visitedPageUrls)
      case PageEffect.None =>
        AppliedEffect(model, Cmd.None, shouldPushUrl = false, visitedPageUrls)
      case PageEffect.Run(command) =>
        AppliedEffect(model, command, shouldPushUrl = false, visitedPageUrls)
      case PageEffect.Batch(first, second) =>
        val firstEffect = interpretEffect(model, first, visitedPageUrls)
        val secondEffect =
          interpretEffect(firstEffect.model, second, firstEffect.visitedPageUrls)
        AppliedEffect(
          secondEffect.model,
          Cmd.Batch(firstEffect.command, secondEffect.command),
          firstEffect.shouldPushUrl || secondEffect.shouldPushUrl,
          secondEffect.visitedPageUrls,
          secondEffect.documentNavigation.orElse(firstEffect.documentNavigation)
        )
      case PageEffect.Error(message) =>
        AppliedEffect(
          model.copy(error = Some(message)),
          Cmd.None,
          shouldPushUrl = false,
          visitedPageUrls
        )
      case PageEffect.Logout =>
        val (loggedOut, disconnect) =
          clearSession(model, SyncIdentity.of(None), SessionLifecycle.Exiting)
        AppliedEffect(
          loggedOut,
          Cmd.Batch(
            disconnect,
            serverLogoutCmd(loggedOut.sync.session)
          ),
          shouldPushUrl = false,
          visitedPageUrls
        )
      case PageEffect.Navigation(Destination.InApp(url)) =>
        val pageEntry = enterRoute(
          model,
          routes.matchUrl(url.destination.path),
          Some(url),
          visitedPageUrls
        )
        pageEntry.copy(
          shouldPushUrl = pageEntry.shouldPushUrl || pageEntry.model.pageEpoch != model.pageEpoch
        )
      case PageEffect.Navigation(Destination.Document(target)) =>
        AppliedEffect(
          model,
          Cmd.None,
          shouldPushUrl = false,
          visitedPageUrls,
          documentNavigation = Some(target)
        )
      case c @ PageEffect.Command(_, _, _) =>
        val reqId = c.reqId.getOrElse(newClientReqId())
        val retained = CommandOutbox.retryCommand(model.outbox, reqId)
        (model.status.refusal, retained) match
          case (Some(_), Some(_)) =>
            val waiting = showRecoveryPhase(model, reqId, CommandRecoveryPhase.WaitingForConnection)
            AppliedEffect(waiting, Cmd.None, shouldPushUrl = false, visitedPageUrls)
          case (Some(refusal), None) =>
            val rejected = rejectCommand(model, reqId, List(refusal))
            AppliedEffect(rejected, Cmd.None, shouldPushUrl = false, visitedPageUrls)
          case (None, Some(original))
              if original.name == c.spec.name &&
                original.args == Optimistic.argsToSend(c.spec, c.args, c.seen) =>
            val (retrying, recovery) = applySync(model, ClientSync.Event.Retried(reqId))
            val (enqueued, sent) = outboxUpdate(retrying, CommandOutbox.Event.Dispatched(original))
            AppliedEffect(
              enqueued,
              Cmd.Batch(recovery, sent),
              shouldPushUrl = false,
              visitedPageUrls
            )
          case (None, Some(_)) =>
            val retryable = showRecoveryPhase(model, reqId, CommandRecoveryPhase.Retryable)
            AppliedEffect(retryable, Cmd.None, shouldPushUrl = false, visitedPageUrls)
          case (None, None) =>
            val view = optimisticOf(model)
            val accessErrors =
              c.authorizeForUi(model.actor, view.confirmed.as[S], authContextOf(model))

            if accessErrors.nonEmpty then
              AppliedEffect(
                rejectCommand(model, reqId, accessErrors),
                Cmd.None,
                shouldPushUrl = false,
                visitedPageUrls
              )
            else
              Optimistic.dispatch(
                view,
                entityDefs,
                c.spec,
                c.args,
                model.actor.map(_.id),
                reqId,
                BrowserClock,
                invariants,
                c.seen
              ) match
                case Left(errs) =>
                  AppliedEffect(
                    rejectCommand(model, reqId, errs),
                    Cmd.None,
                    shouldPushUrl = false,
                    visitedPageUrls
                  )
                case Right((_, pending)) =>
                  val (dispatched, recovery) = applySync(
                    model.copy(
                      error = None,
                      toasts = model.toasts.filterNot(_.id == notSavedNoticeId),
                      ownCommands = (model.ownCommands :+ reqId).takeRight(SeenForm.MaxOwnCommands)
                    ),
                    ClientSync.Event.Dispatched(pending, ClientSync.PageEpoch(model.pageEpoch))
                  )
                  val (enqueued, send) = outboxUpdate(
                    dispatched,
                    CommandOutbox.Event.Dispatched(
                      CommandOutbox.OutgoingCommand(
                        reqId,
                        c.spec.name,
                        pending.argsJson,
                        c.spec.argsSignature,
                        SeenForm(c.seen, model.ownCommands.toList)
                      )
                    )
                  )
                  AppliedEffect(
                    enqueued,
                    Cmd.Batch(recovery, send),
                    shouldPushUrl = false,
                    visitedPageUrls
                  )

      case q @ PageEffect.Query(_, _, _) =>
        model.status.refusal match
          case Some(refusal) =>
            AppliedEffect(
              rejectIntoHandles(model, q.reqId, List(refusal)),
              Cmd.None,
              shouldPushUrl = false,
              visitedPageUrls
            )
          case None =>
            val argsJson = q.spec.argsEncoder(q.args)
            handleLifecycle.bindQuery(model.page, q.reqId) match
              case Some(boundQuery) =>
                AppliedEffect(
                  model,
                  postQuery(model, q.spec.name.value, argsJson, q.reqId, boundQuery),
                  shouldPushUrl = false,
                  visitedPageUrls
                )
              case None =>
                AppliedEffect(model, Cmd.None, shouldPushUrl = false, visitedPageUrls)

      case PageEffect.Toast(intent) =>
        val id = ToastId.fresh()
        val item = ToastItem(id, intent.title, intent.description, intent.variant)
        val dismissCmd: Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
          intent.durationMs match
            case scala.None => Cmd.None
            case Some(ms) =>
              Cmd.Run(IO.sleep(ms.millis), (_: Unit) => Msg.DismissToast(id))
        AppliedEffect(
          model.copy(toasts = item :: model.toasts),
          dismissCmd,
          shouldPushUrl = false,
          visitedPageUrls
        )

      case PageEffect.SetPresence(secret) =>
        val cmd: Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
          (secret, model.ws) match
            case (Some(s), Some(ws)) if model.wsReady => announceCmd(ws, Some(s))
            case (None, Some(ws)) if model.wsReady && model.presenceSecret.isDefined => leaveCmd(ws)
            case _ => Cmd.None
        AppliedEffect(
          model.copy(presenceSecret = secret),
          cmd,
          shouldPushUrl = false,
          visitedPageUrls
        )

  def view(
      model: Model[AppPage, AppState, AuthContext]
  ): Html[Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    try renderView(model)
    catch
      case t: Throwable =>
        reportClientError(s"view threw: ${describeThrowable(t)}", stackOf(t))
        crashView

  private def drawingPage[T](page: AppPage)(pageView: => T): T =
    FieldRefusals.pass(handleLifecycle.fieldRefusals(page))(LiveQueryRuntime.pass(pageView))

  private def drawnPage(
      model: Model[AppPage, AppState, AuthContext]
  ): Html[Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    val historical = Option
      .when(
        model.sessionLifecycle.isActive && !model.hasConfirmedView && model.i18nReady && !pageTiers
          .isAuthed(model.page)
      )(stagedCache(model).flatMap(SyncCacheProjection.anonymousPaint))
      .flatten
    if !gateOpen(model) && historical.isEmpty then loadingView
    else
      val db = historical.fold(displayDb(model)) { snapshot =>
        syncViewRuntimes(model, snapshot.covers)
        snapshot.db.as[S]
      }
      val authContext = historical.fold(authContextOf(model))(_.viewer.authContext)
      val viewer = historical.fold(viewerOf(model))(_.viewer.pageViewer)
      val currentUrl =
        Option.when(model.notFound.isEmpty)(model.page).flatMap(routes.destinationOf)
      def appView(
          pageContent: Html[AppViewMsg[PageMsg, AppMsg]]
      ): Html[AppViewMsg[PageMsg, AppMsg]] =
        viewApp(model.appState, db, viewer, authContext, currentUrl, pageContent)
      // Only a pass that calls the page's own view replaces the watched set.
      val content: Html[AppViewMsg[PageMsg, AppMsg]] =
        model.notFound match
          case Some(unmatchedPath) =>
            appView(NotFoundView.default(Routes.readablePath(unmatchedPath), initialPageUrl))
          case None if pageTiers.isAuthed(model.page) =>
            model.actor match
              case Some(user) =>
                drawingPage(model.page)(
                  appView(
                    viewAuthed(
                      model.page.asInstanceOf[AppPage & AuthedPage],
                      model.appState,
                      db,
                      user,
                      authContext
                    ).map(AppViewMsg.Page(_))
                  )
                )
              case None => appView(loadingView)
          case None =>
            drawingPage(model.page)(
              appView(
                viewPublic(
                  model.page.asInstanceOf[AppPage & PublicPage],
                  model.appState,
                  db,
                  viewer,
                  authContext
                ).map(AppViewMsg.Page(_))
              )
            )
      content.map {
        case AppViewMsg.Page(pageMsg) => Msg.Page(model.pageEpoch, pageMsg)
        case AppViewMsg.App(appMsg) => Msg.Session(model.sync.session, Msg.App(appMsg))
      }

  private def renderView(
      model: Model[AppPage, AppState, AuthContext]
  ): Html[Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    val status = model.status
    val banner = status match
      case ServerLink.Status.Unreachable(cause) => unreachableBanner(cause.banner)
      case ServerLink.Status.Loading | ServerLink.Status.Live | ServerLink.Status.Reconnecting =>
        model.error.fold(Html.empty)(message =>
          div(_class := "fixed top-0 left-0 right-0 z-50")(errorBanner(message, Msg.ClearError()))
        )
    val connecting = status match
      case ServerLink.Status.Loading | ServerLink.Status.Reconnecting => connectingToast
      case ServerLink.Status.Live | ServerLink.Status.Unreachable(_) => Html.empty
    val notice = model.sessionLifecycle match
      case SessionLifecycle.Active(ConnectionNotice.Lost(message)) => Some(text(message))
      case SessionLifecycle.Active(ConnectionNotice.Restored(message)) => Some(text(message))
      case SessionLifecycle.Active(ConnectionNotice.Starting | ConnectionNotice.Quiet) |
          SessionLifecycle.Exiting =>
        None
    val (page, shownConflicts) = ShownConflicts.whileDrawing(pageSlot(model))
    val shownConflictNoticeIds = shownConflicts.map(editConflictNoticeId)
    shellFrame(
      connecting,
      notice.toList,
      banner,
      page,
      Toaster[Msg[PageMsg, AppMsg, AuthContext, AppPage]](
        toasts = model.toasts.filterNot(toast => shownConflictNoticeIds(toast.id)),
        onDismiss = (id: ToastId) => Msg.DismissToast(id),
        side = toasterSide
      )
    )

  private def pageSlot(
      model: Model[AppPage, AppState, AuthContext]
  ): Html[Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    if !PageHost.isServerPage || !model.sessionLifecycle.isActive then drawnPage(model)
    else if !gateOpen(model) then heldServerPage
    else if model.isServerPageOverdue && !PageHost.hasVisitorEntries then drawnPage(model)
    else
      ClientSlices
        .settled(drawnPage(model))
        .filterNot(_ => LiveQueryRuntime.isAwaitingAnswer)
        .getOrElse(heldServerPage)

  private val ServerPageWait = 3.seconds

  private def heldServerPage: Html[Nothing] = div(attribute(ServerPage.HoldAttribute, ""))()

  /** The page at `pagePath` as an anonymous visitor first sees it, for the server to write, with
    * the results that `resultOf` gives its live queries. `None` when no such page exists, it needs
    * a sign-in, or one of its queries has no result. Throws when the view does, when it cannot
    * decode a result, or when it still reads new queries after three rounds of results.
    */
  private[marcel] def publicPageHtml(
      pagePath: String,
      rows: SettledRows[?],
      resultOf: LiveQueryKey => Option[Json],
      messages: Messages
  ): Option[String] =
    I18n.installSource(copy)
    I18n.install(messages)
    val db = TypedDb.detached[S](rows.readable)
    // The app's own AppMain and App name one AuthContext type.
    val authContext = rows.viewer.authContext.asInstanceOf[AuthContext]
    for
      matched <- routes.matchUrlWithRoot(pagePath, initialPage).toOption
      if !matched.requiresLogin
      page <- matched.resolve(rows.readable).toOption
      view <- LiveQueryRuntime.answered(resultOf)(anonymousView(page, db, authContext))
    yield ServerHtml.page(view)

  /** The app's static pages with the content that `views` gives them. Throws when a view does. */
  private[marcel] def staticSite(
      views: List[StaticView],
      messages: Messages
  ): Either[StaticSiteProblem, StaticSite] =
    I18n.installSource(copy)
    I18n.install(messages)
    def contentAt(path: String): Either[StaticSiteProblem, StaticPageContent] =
      views.filter(_.path == path) match
        case Nil => Left(StaticSiteProblem.WithoutView(path))
        case List(found) =>
          LiveQueryRuntime
            .answered(_ => None)(found.view())
            .toRight(StaticSiteProblem.ReadsAppData(path))
            .map(view =>
              StaticPageContent(path, ServerHtml.fragment(view), found.scripts, found.styles)
            )
        case _ => Left(StaticSiteProblem.SeveralViews(path))
    val paths = publicPages.staticPaths
    for
      _ <- views
        .find(view => !paths.contains(view.path))
        .map(view => StaticSiteProblem.ViewNotListed(view.path))
        .toLeft(())
      pages <- paths.traverse(contentAt)
      landing <- signedInPath
    yield StaticSite(landing, pages)

  private def signedInPath: Either[StaticSiteProblem, String] =
    if !publicPages.isStatic(Routes.RootPath) then Right(Routes.RootPath)
    else
      val path = initialPageUrl.destination.path
      Either.cond(
        !publicPages.isStatic(path),
        path,
        StaticSiteProblem.InitialPageIsStatic(path)
      )

  private def anonymousView(
      page: AppPage,
      db: TypedDb[S],
      authContext: AuthContext
  ): Tag[AppViewMsg[PageMsg, AppMsg]] =
    val content = viewPublic(
      page.asInstanceOf[AppPage & PublicPage],
      initialAppState,
      db,
      Viewer.Anonymous,
      authContext
    ).map(AppViewMsg.Page(_))
    val framed = viewApp(
      initialAppState,
      db,
      Viewer.Anonymous,
      authContext,
      routes.destinationOf(page),
      content
    )
    val toaster = Toaster[AppViewMsg[PageMsg, AppMsg]](
      Nil,
      _ => throw IllegalStateException("the server delivers no browser events"),
      toasterSide
    )
    shellFrame(connecting = Html.empty, notice = Nil, banner = Html.empty, framed, toaster)

  // Fixed slots keep the page's child index, so overlays never recreate it.
  private def shellFrame[M](
      connecting: Html[M],
      notice: List[Elem[M]],
      banner: Html[M],
      page: Html[M],
      toaster: Html[M]
  ): Tag[M] =
    val status =
      div(_class := "sr-only", attribute("role", "status"), attribute("aria-atomic", "true"))(
        notice*
      )
        .setKey("marcel-connection-status")
    Tag("div", Nil, List(connecting, status, banner, page, toaster))

  private def connectingToast: Html[Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    div(
      _class :=
        "fixed bottom-4 left-4 z-50 flex items-center gap-3 bg-foreground/90 text-background " +
          "px-4 py-3 rounded-xl shadow-lg backdrop-blur-sm"
    )(
      div(
        _class :=
          "h-4 w-4 rounded-full border-2 border-background/30 border-t-background animate-spin"
      )(),
      span(_class := "sr-only")(text(t(FrameworkCopy.connecting)))
    )

  private def unreachableBanner(
      message: CopyText[EmptyTuple]
  ): Html[Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    div(
      _class :=
        "bg-destructive text-destructive-foreground text-label " +
          "text-center px-4 py-3"
    )(
      text(t(message))
    )

  private def errorBanner(
      msg: String,
      onDismiss: Msg[PageMsg, AppMsg, AuthContext, AppPage]
  ): Html[Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    div(
      _class :=
        "bg-destructive text-destructive-foreground text-label " +
          "text-center px-4 py-3 cursor-pointer hover:bg-destructive/90 transition",
      onClick(onDismiss)
    )(text(msg + "  ✕"))

  private val MaxClientErrorReports = 20
  private var clientErrorReportsSent = 0
  private var globalErrorHandlersInstalled = false

  private def reportClientError(message: String, stack: String): Unit =
    try
      if clientErrorReportsSent < MaxClientErrorReports then
        clientErrorReportsSent += 1
        org.scalajs.dom.console.error(s"[marcel] $message\n$stack")
        val loc = org.scalajs.dom.window.location
        val body = ClientErrorReport(
          message.take(500),
          Some(stack.take(4000)),
          Some(loc.href.take(300))
        ).asJson.noSpaces
        val xhr = new org.scalajs.dom.XMLHttpRequest()
        xhr.open("POST", AppBasePath.current + "__marcel/client-error", true)
        xhr.setRequestHeader("Content-Type", "application/json")
        xhr.send(body)
    catch case _: Throwable => ()

  private def describeThrowable(t: Throwable): String =
    s"${t.getClass.getSimpleName}: ${Option(t.getMessage).getOrElse("(no message)")}"

  private def stackOf(t: Throwable): String =
    try
      val frames = t.getStackTrace
      if frames != null && frames.nonEmpty then frames.take(15).map(_.toString).mkString("\n")
      else t.toString
    catch case _: Throwable => t.toString

  private def reportHookFailure(hookName: String, failure: Throwable): Unit =
    reportClientError(s"$hookName threw: ${describeThrowable(failure)}", stackOf(failure))

  private def installGlobalErrorHandlers(): Unit =
    if !globalErrorHandlersInstalled then
      globalErrorHandlersInstalled = true
      HookFailures.listen(reportHookFailure)
      try
        org.scalajs.dom.window.addEventListener(
          "error",
          (e: org.scalajs.dom.ErrorEvent) =>
            reportClientError(
              s"uncaught: ${e.message}",
              s"${e.filename}:${e.lineno}:${e.colno}"
            )
        )
        org.scalajs.dom.window.addEventListener(
          "unhandledrejection",
          (e: org.scalajs.dom.Event) =>
            val reason =
              try e.asInstanceOf[js.Dynamic].reason
              catch case _: Throwable => null
            val msg =
              if reason == null || js.isUndefined(reason) then "(no reason)"
              else
                try reason.toString
                catch case _: Throwable => "(unreadable reason)"
            val stack =
              try
                if reason != null && !js.isUndefined(reason) && !js.isUndefined(reason.stack) then
                  reason.stack.toString
                else ""
              catch case _: Throwable => ""
            reportClientError(s"unhandledrejection: $msg", stack)
        )
      catch case _: Throwable => ()

  private def crashView: Html[Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    div(_class := "fixed inset-0 z-50 flex items-center justify-center bg-background p-8")(
      div(_class := "max-w-md text-center space-y-3")(
        div(_class := "text-section")(text(t(FrameworkCopy.crashTitle))),
        div(_class := "text-body text-muted-foreground")(
          text(t(FrameworkCopy.crashBody))
        )
      )
    )

  final def subscriptions(
      model: Model[AppPage, AppState, AuthContext]
  ): Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    val socketMessages: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] = model.ws match
      case None => Sub.None
      case Some(ws) =>
        val attempt = model.socketAttempt
        ws.subscribe {
          case WebSocketEvent.Open => Msg.Link(ServerLink.SocketEvent.Opened(attempt))
          case WebSocketEvent.Receive(txt) =>
            decodeServerFrame(txt) match
              case Right(frame) => Msg.WsMessage(attempt, frame)
              case Left(error) =>
                org.scalajs.dom.console.error(
                  s"[marcel] WS frame decode failed: $error — payload=${txt.take(500)}"
                )
                Msg.WsMessageFailed(attempt, error)
          case WebSocketEvent.Close(_, _) | WebSocketEvent.Error(_) =>
            Msg.Link(ServerLink.SocketEvent.Closed(attempt))
          case WebSocketEvent.Heartbeat => Msg.NoOp()
        }
    val wsSub = socketMessages.map(message => Msg.Session(model.sync.session, message))
    val linkTimers: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
      Sub.Batch(ServerLink.timers(model.link).map(wallClockTimer))
    val outboxTimer: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
      CommandOutbox
        .wakeAt(model.outbox)
        .fold(Sub.None)(due =>
          Sub.make(
            s"command-outbox/${due.toEpochMilli}",
            fs2.Stream
              .eval(awaitWallClock(due))
              .as(Msg.Session(model.sync.session, Msg.OutboxWoke()))
          )
        )
    val isRecordedOnline =
      model.link.reachability != ServerLink.Reachability.Unreachable(
        ServerLink.Cause.BrowserOffline
      )
    val browserConnectivitySub: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
      Sub.make[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage], IO[Unit]]("browser-connectivity")(
        emit =>
          def connectivity(isOnline: Boolean): Msg[PageMsg, AppMsg, AuthContext, AppPage] =
            Msg.Link(
              if isOnline then ServerLink.Evidence.BrowserWentOnline
              else ServerLink.Evidence.BrowserWentOffline
            )
          val offline = BrowserListener.on(window, "offline")(_ => emit(Right(connectivity(false))))
          val online = BrowserListener.on(window, "online")(_ => emit(Right(connectivity(true))))
          for
            releaseOffline <- offline
            releaseOnline <- online
            _ <- IO(
              if window.navigator.onLine != isRecordedOnline then
                emit(Right(connectivity(window.navigator.onLine)))
            )
          yield releaseOffline *> releaseOnline
      )(release => release)
    val wakeSub: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
      Sub.make[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage], IO[Unit]]("page-wake")(emit =>
        val document = window.document
        def wake(): Unit =
          emit(Right(Msg.Link(ServerLink.Evidence.Woke(window.navigator.onLine))))
        for
          releaseVisible <- BrowserListener.on(document, "visibilitychange")(_ =>
            if document.visibilityState == VisibilityState.visible then wake()
          )
          releaseShown <- BrowserListener.on(window, "pageshow")(event =>
            if event.asInstanceOf[PageTransitionEvent].persisted then wake()
          )
          releaseResumed <- BrowserListener.on(document, "resume")(_ => wake())
        yield releaseVisible *> releaseShown *> releaseResumed
      )(release => release)
    val busyButtonsSub: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
      Sub.make[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage], IO[Unit]]("busy-buttons")(_ =>
        BusyButtons.ignoreClicks
      )(release => release)
    val pageFocusSub: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
      Sub.make[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage], IO[Unit]]("page-focus")(_ =>
        pageFocus.install
      )(release => release)
    val pageReadSub: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
      val session = model.sync.session
      Sub.make[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage], () => Unit](
        s"page-read-misses/${session.value}"
      )(emit =>
        IO {
          val listener = () => emit(Right(Msg.Session(session, Msg.DrainPageReads())))
          ClientSlices.listen(listener)
          listener
        }
      )(listener => IO(ClientSlices.unlisten(listener)))
    val serverPageSub: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
      if PageHost.isServerPage && gateOpen(model) && !model.isServerPageOverdue then
        Sub.timeout(ServerPageWait, Msg.ServerPageOverdue(), "server-page-wait")
      else Sub.None
    val appSub: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
      if gateOpen(model) then
        recoverSubscriptionHook("appSubscriptions"):
          SubscriptionScope
            .namespace(s"app/${model.sync.session.value}", appSubscriptions(model.appState))
            .map(message => Msg.Session(model.sync.session, Msg.App(message)))
      else Sub.None
    val pageSub: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
      if isPageContentVisible(model) then
        recoverSubscriptionHook("pageSubscriptions"):
          SubscriptionScope
            .namespace(s"page/${model.pageEpoch}", pageSubscriptions(model.page))
            .map(Msg.Page(model.pageEpoch, _))
      else Sub.None
    val identitySub =
      Sub.make[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage], IO[Unit]]("sync-identity")(emit =>
        BrowserListener.on(window, "storage")(event =>
          val key = event.asInstanceOf[org.scalajs.dom.StorageEvent].key
          if key == null || key == identityStorageKey then emit(Right(Msg.IdentityChanged()))
        )
      )(release => release)
    val liveQuerySub: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
      Sub
        .make[IO, LiveQueryRuntime.Report, LiveQueryRuntime.Report => Unit]("live-query-reads")(
          emit =>
            IO {
              val deliver: LiveQueryRuntime.Report => Unit = report => emit(Right(report))
              LiveQueryRuntime.listen(deliver)
              deliver
            }
        )(deliver => IO(LiveQueryRuntime.unlisten(deliver)))
        .map(report =>
          Msg.Session(report.session, Msg.LiveQueryReads(report.readKeys, report.unavailableKeys))
        )
    val fieldRefusalSub: Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
      Sub
        .make[IO, List[FieldRefusals.UnshownFields], List[FieldRefusals.UnshownFields] => Unit](
          "field-refusals"
        )(emit =>
          IO {
            val deliver: List[FieldRefusals.UnshownFields] => Unit = unshown => emit(Right(unshown))
            FieldRefusals.listen(deliver)
            deliver
          }
        )(deliver => IO(FieldRefusals.unlisten(deliver)))
        .map(Msg.FieldErrorsUnshown(_))
    if model.sessionLifecycle == SessionLifecycle.Exiting then Sub.None
    else
      Sub.Batch(
        identitySub,
        fieldRefusalSub,
        busyButtonsSub,
        pageFocusSub,
        liveQuerySub,
        wsSub,
        linkTimers,
        outboxTimer,
        browserConnectivitySub,
        wakeSub,
        pageReadSub,
        serverPageSub,
        appSub,
        pageSub
      )

  private def wallClockTimer(
      timer: ServerLink.Timer
  ): Sub[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    Sub.make(
      s"server-link/$timer",
      fs2.Stream.eval(awaitWallClock(timer.due)).as(Msg.Link(ServerLink.TimerFired(timer)))
    )

  private def awaitWallClock(due: Instant): IO[Unit] =
    IO(due.toEpochMilli.toDouble - js.Date.now()).flatMap(remaining =>
      if remaining <= 0 then IO.unit
      else IO.sleep(math.ceil(remaining).toLong.millis) *> awaitWallClock(due)
    )

  private def wallClock(): Instant = Instant.ofEpochMilli(js.Date.now().toLong)

  private def recoverSubscriptionHook[A](hookName: String)(
      subscription: => Sub[IO, A]
  ): Sub[IO, A] =
    try subscription
    catch
      case failure: Throwable =>
        reportHookFailure(hookName, failure)
        Sub.None

  private def readLocalStorage(key: String): Option[String] =
    try Option(org.scalajs.dom.window.localStorage.getItem(key)).filter(_.nonEmpty)
    catch case _: Throwable => None

  private val identityStorageKey = "marcel-uid"

  private def storedIdentity: Option[String] =
    readLocalStorage(identityStorageKey)

  private def clearSessionHint(): Unit =
    try org.scalajs.dom.window.localStorage.removeItem(identityStorageKey)
    catch case _: Throwable => ()

  private def serverLogoutCmd(
      session: ClientSync.SessionGeneration
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    Http.send(
      Request.post("__marcel/auth/logout", Body.Empty),
      Decoder[Msg[PageMsg, AppMsg, AuthContext, AppPage]](
        onResponse = _ => Msg.Session(session, Msg.LogoutCompleted()),
        onError = _ => Msg.Session(session, Msg.LogoutCompleted())
      )
    )

  private def enterPage(
      model: Model[AppPage, AppState, AuthContext],
      page: AppPage,
      navigation: Option[InternalUrl],
      visitedPageUrls: Set[String] = Set.empty
  ): AppliedEffect =
    def enter(target: AppPage, targetUrl: String): AppliedEffect =
      val next = model.copy(
        page = target,
        pageEpoch = model.pageEpoch + 1,
        pendingProtectedPage = None,
        notFound = None,
        error = None
      )
      if gateOpen(next) then
        interpretEffect(
          next,
          initPage(target).map(Msg.Page(next.pageEpoch, _)),
          visitedPageUrls + targetUrl
        )
      else AppliedEffect(next, Cmd.None, shouldPushUrl = false, visitedPageUrls + targetUrl)

    val targetUrl = routes.toUrl(page)
    if visitedPageUrls.contains(targetUrl) then
      AppliedEffect(model, Cmd.None, shouldPushUrl = false, visitedPageUrls)
    else if !pageTiers.isAuthed(page) then enter(page, targetUrl)
    else
      model.sync.confirmed match
        case Some(snapshot) if snapshot.viewer.actor.isDefined => enter(page, targetUrl)
        case None =>
          AppliedEffect(
            model.copy(pendingProtectedPage = Some(page), error = None),
            Cmd.None,
            shouldPushUrl = false,
            visitedPageUrls
          )
        case Some(_) =>
          AppliedEffect(
            model.copy(error = None),
            signInCmd(
              navigation.fold(SignInCause.LocationNeedsActor)(SignInCause.NavigationNeedsActor(_))
            ),
            shouldPushUrl = false,
            visitedPageUrls
          )

  private def fetchI18n(
      fallback: Option[I18nPayload]
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    Http.send(
      Request.get("__marcel/i18n"),
      Decoder[Msg[PageMsg, AppMsg, AuthContext, AppPage]](
        onResponse = resp =>
          val fetched =
            if resp.status.code >= 200 && resp.status.code < 300 then
              decode[I18nPayload](resp.body).toOption
            else None
          fetched match
            case Some(payload) =>
              installI18n(payload)
              resp.headers
                .collectFirst { case (name, value) if name.equalsIgnoreCase("etag") => value }
                .flatMap(ContentRevision.fromEntityTag)
                .foreach(revision =>
                  I18nPayloadStore.save(AppBasePath.current, StoredI18nPayload(revision, payload))
                )
            case None => fallback.foreach(installI18n)
          Msg.I18nLoaded()
        ,
        onError = _ =>
          fallback.foreach(installI18n)
          Msg.I18nLoaded()
      )
    )

  private def installI18n(payload: I18nPayload): Unit =
    I18n.install(Messages.of(payload.locale, payload.catalog))

  private def startDbSync(
      model: Model[AppPage, AppState, AuthContext]
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    applySync(model, ClientSync.Event.Recover)

  private def fetchAuthorized(
      model: Model[AppPage, AppState, AuthContext],
      generation: ClientSync.Generation,
      request: SyncBootstrapRequest
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    val url = "__marcel/db?sync=2"
    Http
      .send(
        Request.post(url, Body.json(request.asJson.noSpaces)),
        Decoder[Msg[PageMsg, AppMsg, AuthContext, AppPage]](
          onResponse = response =>
            HttpOutcome.of(response.status.code, response.body) match
              case HttpOutcome.Unauthorized => Msg.Unauthorized()
              case HttpOutcome.Succeeded =>
                decode[SyncBootstrap[AuthContext]](response.body).fold(
                  error => Msg.SyncResponseUnusable(generation, error.getMessage),
                  result =>
                    bootstrapSnapshot(stagedCache(model), result).fold(
                      Msg.SyncResponseUnusable(
                        generation,
                        "cache reuse without a matching offered projection"
                      )
                    )(snapshot =>
                      Msg.Sync(
                        ClientSync.Event
                          .Snapshot(ClientSync.RecoverySource.Http(generation), snapshot)
                      )
                    )
                )
              case HttpOutcome.TransportFailed | HttpOutcome.WriteOutcomeUnknown =>
                Msg.SyncTransportFailed(generation, s"HTTP ${response.status.code}")
              case HttpOutcome.WriteRefused(_) | HttpOutcome.Answered =>
                Msg.SyncResponseUnusable(generation, s"HTTP ${response.status.code}"),
          onError = error => Msg.SyncTransportFailed(generation, error.toString)
        )
      )
      .map(message => Msg.Session(model.sync.session, message))

  private def connectWs(
      session: ClientSync.SessionGeneration,
      attempt: SocketAttempt
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    val loc = org.scalajs.dom.window.location
    val proto = if loc.protocol == "https:" then "wss" else "ws"
    val url =
      s"$proto://${loc.host}${AppBasePath.current}__marcel/ws/commits?sync=2&attempt=${attempt.value}"
    WebSocket.connect[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]](url) {
      case WebSocketConnect.Socket(ws) =>
        Msg.Session(session, Msg.Link(ServerLink.SocketEvent.Allocated(attempt, ws)))
      case WebSocketConnect.Error(_) =>
        Msg.Session(session, Msg.Link(ServerLink.SocketEvent.AllocationFailed(attempt)))
    }

  private def linkUpdate(
      model: Model[AppPage, AppState, AuthContext],
      event: ServerLink.Event[WebSocket[IO]]
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    val result = ServerLink.transition(model.link, event, wallClock())
    val linked = model.copy(link = result.state)
    val waiting =
      if model.status.refusal.isEmpty && linked.status.refusal.isDefined then
        linked.sync.pendingCommandIds.foldLeft(linked)((current, id) =>
          showRecoveryPhase(current, id, CommandRecoveryPhase.WaitingForConnection)
        )
      else linked
    interpretLinkEffects(waiting, result.effects)

  private def interpretLinkEffects(
      model: Model[AppPage, AppState, AuthContext],
      effects: List[ServerLink.Effect[WebSocket[IO]]]
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    effects.foldLeft((model, Cmd.None: Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]])) {
      case ((current, accumulated), effect) =>
        val (next, command) = interpretLinkEffect(current, effect)
        (next, Cmd.Batch(accumulated, command))
    }

  private def interpretLinkEffect(
      current: Model[AppPage, AppState, AuthContext],
      effect: ServerLink.Effect[WebSocket[IO]]
  ): (Model[AppPage, AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]]) =
    effect match
      case ServerLink.Effect.Connect(attempt) => (current, connectWs(current.sync.session, attempt))
      case ServerLink.Effect.Disconnect(socket) => (current, socket.disconnect)
      case ServerLink.Effect.Ping(socket) => (current, pingCmd(socket))
      case ServerLink.Effect.Established(attempt, socket) =>
        val (next, command) = applySync(
          current.copy(presenceOnline = Set.empty),
          ClientSync.Event.SocketOpened(attempt)
        )
        (next, Cmd.Batch(command, announceCmd(socket, current.presenceSecret)))
      case ServerLink.Effect.Lost(attempt) =>
        applySync(
          current.copy(socketCacheOffer = None, presenceOnline = Set.empty),
          ClientSync.Event.SocketClosed(attempt)
        )
      case ServerLink.Effect.RecoverOverHttp => startDbSync(current)
      case ServerLink.Effect.ServerAnswering =>
        outboxUpdate(current, CommandOutbox.Event.ServerAnswering)

  private def postCommand(
      model: Model[AppPage, AppState, AuthContext],
      command: CommandOutbox.OutgoingCommand,
      abortAt: Instant
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    val body = SyncCommandRequest(
      CommandRequest(
        command.args,
        clientReqId = command.id.value,
        signature = command.signature,
        seen = Option.when(command.seen.arguments.nonEmpty)(command.seen)
      ),
      coverRequest(model, model.sync.desired)
    ).asJson.noSpaces
    def answered(
        answer: CommandOutbox.Answer[CommandResult[AuthContext]]
    ): Msg[PageMsg, AppMsg, AuthContext, AppPage] =
      Msg.CommandAnswered(command.id, answer)
    Cmd.Run(
      AbortingPost.send(
        "__marcel/commands/" + command.name.value + "?sync=2",
        body,
        abortAt,
        IO(wallClock())
      ),
      {
        case AbortingPost.Reply.NetworkFailed =>
          Msg.Session(model.sync.session, answered(CommandOutbox.Answer.Uncertain))
        case AbortingPost.Reply.DeadlinePassed =>
          Msg.Session(model.sync.session, answered(CommandOutbox.Answer.DeadlinePassed))
        case AbortingPost.Reply.Answered(status, responseBody) =>
          val message = HttpOutcome.of(status, responseBody) match
            case HttpOutcome.Unauthorized => Msg.Unauthorized()
            case HttpOutcome.Succeeded =>
              decode[SyncCommandResponse[AuthContext]](responseBody).fold(
                {
                  case error: io.circe.DecodingFailure =>
                    Msg.CommandReplyUnreadable(
                      command.id,
                      io.circe.CursorOp.opsToPath(error.history)
                    )
                  case _ => Msg.CommandReplyUnreadable(command.id, "invalid JSON")
                },
                result => answered(CommandOutbox.Answer.Decided(CommandResult.Applied(result)))
              )
            case HttpOutcome.WriteRefused(_) => answered(CommandOutbox.Answer.Refused)
            case HttpOutcome.WriteOutcomeUnknown => answered(CommandOutbox.Answer.OutcomeUnknown)
            case HttpOutcome.TransportFailed => answered(CommandOutbox.Answer.Uncertain)
            case HttpOutcome.Answered =>
              answered(
                CommandOutbox.Answer.Decided(
                  CommandResult.Rejected(MarcelTyrianApp.decodeRejection(responseBody, status))
                )
              )
          Msg.Session(model.sync.session, message)
      }
    )

  private val QueryBackoff =
    NonEmptyList.of(250.millis, 500.millis, 1.second, 2.seconds)
  private val QueryDeadline = 20.seconds

  private def postQuery(
      model: Model[AppPage, AppState, AuthContext],
      name: String,
      args: Json,
      clientReqId: ClientReqId,
      boundQuery: BoundQuery[AppPage]
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    val body = QueryRequest(args).asJson.noSpaces
    val send = Http
      .send[IO, String, Msg[PageMsg, AppMsg, AuthContext, AppPage]](
        Request.post("__marcel/queries/" + name, Body.json(body)),
        Decoder[Msg[PageMsg, AppMsg, AuthContext, AppPage]](
          onResponse = resp =>
            HttpOutcome.of(resp.status.code, resp.body) match
              case HttpOutcome.Unauthorized => Msg.Unauthorized()
              case HttpOutcome.Succeeded =>
                decode[QueryResponse[Json]](resp.body) match
                  case Right(response) =>
                    boundQuery.decoder.decodeJson(response.result) match
                      case Right(result) =>
                        Msg.QueryResolved(model.pageEpoch, page => boundQuery.resolve(page, result))
                      case Left(err) =>
                        org.scalajs.dom.console.error(
                          s"[marcel] Query result decode failed reqId=${clientReqId.value}: $err — payload=${resp.body}"
                        )
                        val message =
                          Message(FrameworkCopy.queryResultUnreadable, "reason" -> err.getMessage)
                        Msg.QueryResolved(
                          model.pageEpoch,
                          page =>
                            handleLifecycle.transform(page, HandleEvent.Fail(clientReqId, message))
                        )
                  case Left(err) =>
                    org.scalajs.dom.console.error(
                      s"[marcel] Query envelope decode failed reqId=${clientReqId.value}: $err — payload=${resp.body}"
                    )
                    Msg.QueryRejected(
                      clientReqId.value,
                      List(MarcelTyrianApp.badQueryResponse(err.getMessage))
                    )
              case HttpOutcome.TransportFailed | HttpOutcome.WriteOutcomeUnknown =>
                Msg.QueryFailed(
                  model.pageEpoch,
                  clientReqId.value,
                  ServerLink.Evidence.HttpFailed,
                  s"HTTP ${resp.status.code}"
                )
              case HttpOutcome.WriteRefused(code) =>
                Msg.QueryFailed(
                  model.pageEpoch,
                  clientReqId.value,
                  ServerLink.Evidence.HttpReached,
                  code.toString
                )
              case HttpOutcome.Answered =>
                Msg.QueryRejected(
                  clientReqId.value,
                  MarcelTyrianApp.decodeRejection(resp.body, resp.status.code).errors
                )
          ,
          onError = err =>
            Msg.QueryFailed(
              model.pageEpoch,
              clientReqId.value,
              ServerLink.Evidence.HttpFailed,
              err.toString
            )
        )
      )
    val retried = retryingOnFailures(send.toTask, QueryBackoff, QueryDeadline)(message =>
      message.isInstanceOf[Msg.QueryFailed[?]]
    )
    Cmd.Run(retried, message => Msg.Session(model.sync.session, message))

  private def decodeServerFrame(text: String): Either[String, SyncServerFrame[AuthContext]] =
    decode[SyncServerFrame[AuthContext]](text).left.map(_.getMessage)

  private def pingCmd(
      ws: WebSocket[IO]
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    ws.publish[Msg[PageMsg, AppMsg, AuthContext, AppPage]](
      (SyncClientFrame.Ping: SyncClientFrame).asJson.noSpaces
    )

  private val PresenceRejectBackoffMs: Double = 3000d

  private def announceFrame(secret: String): String =
    (SyncClientFrame.PresenceAnnounce(secret): SyncClientFrame).asJson.noSpaces

  private def announceCmd(
      ws: WebSocket[IO],
      secret: Option[String]
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    secret.fold(Cmd.None: Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]])(s =>
      ws.publish[Msg[PageMsg, AppMsg, AuthContext, AppPage]](announceFrame(s))
    )

  private def leaveCmd(ws: WebSocket[IO]): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    ws.publish[Msg[PageMsg, AppMsg, AuthContext, AppPage]](
      (SyncClientFrame.PresenceLeave: SyncClientFrame).asJson.noSpaces
    )

  private def drainPageReadsCmd(
      session: ClientSync.SessionGeneration
  ): Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, AppPage]] =
    Cmd.Run(
      IO(ClientSlices.drain(session)),
      drained => Msg.Session(session, Msg.PageReadsDrained(drained.misses, drained.unavailable))
    )

object MarcelTyrianApp:
  import ClientSync.SocketAttempt

  private[marcel] def decodeRejection(text: String, statusCode: Int): OperationRejectedResponse =
    decode[OperationRejectedResponse](text).toOption
      .filter(_.errors.nonEmpty)
      .getOrElse(
        OperationRejectedResponse(
          List(
            OperationError.Form(
              FrameworkErrors.CommandHttpError,
              Message(FrameworkCopy.httpStatus, "status" -> statusCode)
            )
          )
        )
      )

  private[marcel] def badQueryResponse(reason: String): OperationError =
    OperationError.Form(
      FrameworkErrors.BadQueryResponse,
      Message(FrameworkCopy.queryResultUnreadable, "reason" -> reason)
    )

  enum Msg[+PM, +AM, +AC, P]:
    case NoOp[P]() extends Msg[Nothing, Nothing, Nothing, P]
    case RouteChanged[P](pagePath: String) extends Msg[Nothing, Nothing, Nothing, P]
    case HardNavigate[P](url: String) extends Msg[Nothing, Nothing, Nothing, P]
    case ReplaceDocument[P](url: String) extends Msg[Nothing, Nothing, Nothing, P]
    case CacheChecked[AC, P](record: Option[SyncCacheRecordV2[AC]])
        extends Msg[Nothing, Nothing, AC, P]
    case IdentityChanged[P]() extends Msg[Nothing, Nothing, Nothing, P]
    case Unauthorized[P]() extends Msg[Nothing, Nothing, Nothing, P]
    case LogoutCompleted[P]() extends Msg[Nothing, Nothing, Nothing, P]
    case Session[PM, AM, AC, P](session: ClientSync.SessionGeneration, message: Msg[PM, AM, AC, P])
        extends Msg[PM, AM, AC, P]
    case Sync[AC, P](input: ClientSync.Event[AC]) extends Msg[Nothing, Nothing, AC, P]

    /** The catalog fetch settled, successfully or not; the catalog to render is installed. */
    case I18nLoaded[P]() extends Msg[Nothing, Nothing, Nothing, P]

    case PageReadsDrained[P](
        misses: List[CoveringKey],
        unavailable: Map[CoveringKey.History, UnavailableHistory]
    ) extends Msg[Nothing, Nothing, Nothing, P]

    /** What the latest page-view pass read: `readKeys` become the watched live queries, and
      * `unavailableKeys` names each read key that shows no current result, once while watched.
      */
    case LiveQueryReads[P](
        readKeys: Set[LiveQueryKey],
        unavailableKeys: Map[LiveQueryKey, LiveQueryUnavailability]
    ) extends Msg[Nothing, Nothing, Nothing, P]
    case DrainPageReads[P]() extends Msg[Nothing, Nothing, Nothing, P]

    case SyncTransportFailed[P](generation: ClientSync.Generation, reason: String)
        extends Msg[Nothing, Nothing, Nothing, P]
    case SyncResponseUnusable[P](generation: ClientSync.Generation, reason: String)
        extends Msg[Nothing, Nothing, Nothing, P]
    case CommandAnswered[AC, P](
        clientReqId: ClientReqId,
        answer: CommandOutbox.Answer[CommandResult[AC]]
    ) extends Msg[Nothing, Nothing, AC, P]
    private[marcel] case CommandReplyUnreadable[P](id: ClientReqId, reason: String)
        extends Msg[Nothing, Nothing, Nothing, P]
    private[marcel] case VerifyCommand[P](id: ClientReqId) extends Msg[Nothing, Nothing, Nothing, P]
    case OutboxWoke[P]() extends Msg[Nothing, Nothing, Nothing, P]
    case QueryResolved[P](epoch: Int, updatePage: P => P) extends Msg[Nothing, Nothing, Nothing, P]
    case QueryRejected[P](clientReqId: String, errors: List[OperationError])
        extends Msg[Nothing, Nothing, Nothing, P]
    case QueryFailed[P](
        epoch: Int,
        clientReqId: String,
        evidence: ServerLink.Evidence,
        reason: String
    ) extends Msg[Nothing, Nothing, Nothing, P]
    case ServerPageOverdue[P]() extends Msg[Nothing, Nothing, Nothing, P]
    case ClearError[P]() extends Msg[Nothing, Nothing, Nothing, P]
    private[marcel] case FieldErrorsUnshown[P](refusals: List[FieldRefusals.UnshownFields])
        extends Msg[Nothing, Nothing, Nothing, P]
    case DismissToast[P](id: ToastId) extends Msg[Nothing, Nothing, Nothing, P]
    case Link[P](event: ServerLink.Event[WebSocket[IO]]) extends Msg[Nothing, Nothing, Nothing, P]
    case WsMessage[AC, P](attempt: SocketAttempt, frame: SyncServerFrame[AC])
        extends Msg[Nothing, Nothing, AC, P]
    case WsMessageFailed[P](attempt: SocketAttempt, error: String)
        extends Msg[Nothing, Nothing, Nothing, P]

    /** An app-global message. It has no page epoch and is delivered across navigation. */
    case App[AM, P](m: AM) extends Msg[Nothing, AM, Nothing, P]

    /** A page-local message, stamped with the page epoch it was minted under. The shell drops
      * deliveries whose epoch doesn't match the current one — a Cmd started on page A can never
      * reach page B after navigation, so the app's per-page match never sees cross-page pairs.
      */
    case Page[PM, P](epoch: Int, m: PM) extends Msg[PM, Nothing, Nothing, P]

  private[marcel] enum CommandResult[+AC]:
    case Applied(response: SyncCommandResponse[AC])
    case Rejected(response: OperationRejectedResponse)

  private[marcel] enum SessionLifecycle:
    case Active(notice: ConnectionNotice = ConnectionNotice.Starting)
    case Exiting

    def isActive: Boolean = this != Exiting

  private[marcel] enum SignInCause:
    // window.location holds the requested URL, even when its route fell back.
    case LocationNeedsActor
    case NavigationNeedsActor(requested: InternalUrl)
    case SessionRejected
    case SignedOut

  private[marcel] enum CachePhase[+A]:
    case Pending
    case Settled(record: Option[SyncCacheRecordV2[A]])

  private[marcel] enum ConnectionNotice:
    case Starting, Quiet
    case Lost(message: String)
    case Restored(message: String)

  private enum ConnectionObservation:
    case ShellUpdated, StreamAnswered

  /** Shell state. Only `page` and `appState` are app-owned. */
  case class Model[Page, AppState, AuthContext](
      sync: ClientSync.State[AuthContext],
      link: ServerLink.State[WebSocket[IO]],
      page: Page,
      /** Retained across navigation and reconnects. */
      appState: AppState,
      pendingProtectedPage: Option[Page],
      /** Page path parked until the current session has an authorized view. */
      pendingRoute: Option[String],
      /** The document URL after the boot rewrite; the shell never reloads it. */
      bootUrl: String,
      /** `None` when the app declares no public page. */
      tabTitle: Option[TabTitle],
      /** Bumped per navigation; page messages from older epochs are dropped. */
      pageEpoch: Int,
      notFound: Option[String],
      error: Option[String],
      toasts: List[ToastItem],
      /** Ephemeral presence, reset per connect; backs `App.connections`. */
      presenceOnline: Set[String],
      /** Announced whenever a socket opens; `None` announces nothing. */
      presenceSecret: Option[String],
      /** Gates rendering, so a page never repaints translated. */
      i18nReady: Boolean,
      /** Last delivered `presence-rejected`, or 0; backs off reject storms. */
      lastPresenceRejectMs: Double,
      sessionLifecycle: SessionLifecycle,
      cache: CachePhase[AuthContext],
      socketCacheOffer: Option[(SocketAttempt, SyncCacheRecordV2[AuthContext])] = None,
      outbox: CommandOutbox = CommandOutbox.empty,
      /** The page's reads outlasted the time that the server's page may wait for them. */
      isServerPageOverdue: Boolean = false,
      /** The refused requests whose edit-conflict notice is among `toasts`. */
      editConflictNotices: Set[ClientReqId] = Set.empty,
      /** The latest commands this tab sent; no change of theirs is someone else's. */
      ownCommands: Vector[ClientReqId] = Vector.empty
  ):
    def optimistic: Option[Optimistic.State] = sync.optimistic
    def hasConfirmedView: Boolean = sync.confirmed.isDefined
    def actor: Option[User] = sync.confirmed.flatMap(_.viewer.actor)
    def authContext: Option[AuthContext] = sync.confirmed.map(_.viewer.authContext)
    def covers: CoverState = sync.confirmed.fold(CoverState.empty)(_.covers)
    def hydratingCovers: Set[CoveringKey] = sync.hydration.keySet
    def ws: Option[WebSocket[IO]] = link.handle
    def wsReady: Boolean = link.isOpen
    def socketAttempt: SocketAttempt = link.attempt
    def status: ServerLink.Status = ServerLink.status(link, sync)
