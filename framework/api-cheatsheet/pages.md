# Framework API cheat-sheet: pages (GENERATED — do not edit by hand)

_Page wiring: MarcelTyrianApp, PageModel, PageEffect, routes and links, handles, UI messages_

Import: `import marcel.shell.*`, `import marcel.page.*`, `import marcel.entity.*`, `import marcel.routes.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/js/shell/MarcelTyrianApp.scala`
_MarcelTyrianApp shell hooks and lifecycle_

```scala
package marcel.shell

abstract class MarcelTyrianApp[Page[+_], PageMsg, AppState, AppMsg, S, AuthContext](using
    schemaEntities: SchemaEntities[S],
    authContextDecoder: CirceDecoder[AuthContext],
    authContextEncoder: CirceEncoder[AuthContext],
    pageModelEvidence: => PageModel[Page]
) extends TyrianIOApp[
      MarcelTyrianApp.Msg[PageMsg, AppMsg, AuthContext, Page[Any]],
      MarcelTyrianApp.Model[Page[Any], AppState, AuthContext]
    ]:
  def initialPage: Page[Any]
  def initialAppState: AppState
  def appSubscriptions(
      @scala.annotation.unused appState: AppState
  ): Sub[IO, AppMsg] = …
  def updateApp(
      appState: AppState,
      @scala.annotation.unused msg: AppMsg
  ): (AppState, Cmd[IO, AppMsg]) = …
  def viewApp(
      @scala.annotation.unused appState: AppState,
      @scala.annotation.unused db: TypedDb[S],
      @scala.annotation.unused viewer: Viewer,
      @scala.annotation.unused authContext: AuthContext,
      @scala.annotation.unused currentUrl: Option[InternalUrl],
      pageContent: Html[AppViewMsg[PageMsg, AppMsg]]
  ): Html[AppViewMsg[PageMsg, AppMsg]] = …
  def copy: marcel.i18n.CopyCatalog = …
  def routes: Routes[Page[Any], ? <: Tuple]
  def publicPages: PublicPages = …
  def readPolicy: ReadPolicy.Aux[S, AuthContext]
  def invariants: InvariantSet
  def pageTiers: PageTiers[Page[Any]]
  def viewPublic[M](
      page: Page[M] & PublicPage,
      appState: AppState,
      db: TypedDb[S],
      viewer: Viewer,
      authContext: AuthContext
  ): Html[PageMsg]
  def viewAuthed[M](
      page: Page[M] & AuthedPage,
      appState: AppState,
      db: TypedDb[S],
      user: User,
      authContext: AuthContext
  ): Html[PageMsg]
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
  def handleLifecycle: HandleScan[Page[Any]]
  def commandConfirmed[M](
      @scala.annotation.unused page: Page[M],
      @scala.annotation.unused confirmed: ConfirmedCommand
  ): Option[(M, PageEffect[PageMsg, S, AuthContext])] = …
  def initPage(
      @scala.annotation.unused page: Page[Any]
  ): PageEffect[PageMsg, S, AuthContext] = …
  def pageSubscriptions(
      @scala.annotation.unused page: Page[Any]
  ): Sub[IO, PageMsg] = …
  def presenceRejected[M](
      @scala.annotation.unused page: Page[M]
  ): Option[(M, PageEffect[PageMsg, S, AuthContext])] = …
  final def connections: Connections
  def loadingView: Html[Nothing] = …
  def toasterSide: ToasterSide = …
  def logTechnical(detail: String): Cmd[IO, Nothing] = …
  def newClientReqId(): ClientReqId = …
  def router: Location => Msg[PageMsg, AppMsg, AuthContext, Page[Any]] = …
  def init(
      @scala.annotation.unused flags: Map[String, String]
  ): (Model[Page[Any], AppState, AuthContext], Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, Page[Any]]]) = …
  def update(
      model: Model[Page[Any], AppState, AuthContext]
  ): Msg[PageMsg, AppMsg, AuthContext, Page[Any]] => (
      Model[Page[Any], AppState, AuthContext],
      Cmd[IO, Msg[PageMsg, AppMsg, AuthContext, Page[Any]]]
  ) = …
  def view(
      model: Model[Page[Any], AppState, AuthContext]
  ): Html[Msg[PageMsg, AppMsg, AuthContext, Page[Any]]] = …
  final def subscriptions(
      model: Model[Page[Any], AppState, AuthContext]
  ): Sub[IO, Msg[PageMsg, AppMsg, AuthContext, Page[Any]]]
object MarcelTyrianApp:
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
    case I18nLoaded[P]() extends Msg[Nothing, Nothing, Nothing, P]
    case PageReadsDrained[P](
        misses: List[CoveringKey],
        unavailable: Map[CoveringKey.History, UnavailableHistory]
    ) extends Msg[Nothing, Nothing, Nothing, P]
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
    case DismissToast[P](id: ToastId) extends Msg[Nothing, Nothing, Nothing, P]
    case Link[P](event: ServerLink.Event[WebSocket[IO]]) extends Msg[Nothing, Nothing, Nothing, P]
    case WsMessage[AC, P](attempt: SocketAttempt, frame: SyncServerFrame[AC])
        extends Msg[Nothing, Nothing, AC, P]
    case WsMessageFailed[P](attempt: SocketAttempt, error: String)
        extends Msg[Nothing, Nothing, Nothing, P]
    case App[AM, P](m: AM) extends Msg[Nothing, AM, Nothing, P]
    case Page[PM, P](epoch: Int, m: PM) extends Msg[PM, Nothing, Nothing, P]
  case class Model[Page, AppState, AuthContext](
      sync: ClientSync.State[AuthContext],
      link: ServerLink.State[WebSocket[IO]],
      page: Page,
      appState: AppState,
      pendingProtectedPage: Option[Page],
      pendingRoute: Option[String],
      bootUrl: String,
      tabTitle: Option[TabTitle],
      pageEpoch: Int,
      notFound: Option[String],
      error: Option[String],
      toasts: List[ToastItem],
      presenceOnline: Set[String],
      presenceSecret: Option[String],
      i18nReady: Boolean,
      lastPresenceRejectMs: Double,
      sessionLifecycle: SessionLifecycle,
      cache: CachePhase[AuthContext],
      socketCacheOffer: Option[(SocketAttempt, SyncCacheRecordV2[AuthContext])] = None,
      outbox: CommandOutbox = CommandOutbox.empty,
      isServerPageOverdue: Boolean = false,
      editConflictNotices: Set[ClientReqId] = Set.empty,
      ownCommands: Vector[ClientReqId] = Vector.empty
  ):
    def optimistic: Option[Optimistic.State]
    def hasConfirmedView: Boolean
    def actor: Option[User]
    def authContext: Option[AuthContext]
    def covers: CoverState
    def hydratingCovers: Set[CoveringKey]
    def ws: Option[WebSocket[IO]]
    def wsReady: Boolean
    def socketAttempt: SocketAttempt
    def status: ServerLink.Status
```

## `framework/js/page/PageModel.scala`
_PageModel — derived current-page model replacement_

```scala
package marcel.page

sealed trait PageModel[Page[+_]]
object PageModel:
  inline def derived[Page[+_]](using mirror: Mirror.SumOf[Page[Any]]): PageModel[Page]
  inline given derivedPageModel[Page[+_]](using
      mirror: Mirror.SumOf[Page[Any]]
  ): PageModel[Page]
```

## `framework/js/page/PageEffect.scala`
_PageEffect — one page-to-shell effect channel_

```scala
package marcel.page

sealed trait PageEffect[+Msg, -S, -AuthContext]:
  final def map[NextMsg](f: Msg => NextMsg): PageEffect[NextMsg, S, AuthContext]
object PageEffect:
  case object None extends PageEffect[Nothing, Any, Any]
  final case class Run[Msg](command: Cmd[IO, Msg]) extends PageEffect[Msg, Any, Any]
  final case class Batch[Msg, S, AuthContext] private[marcel] (...) extends PageEffect[Msg, S, AuthContext]
  def batch[Msg, S, AuthContext](
      first: PageEffect[Msg, S, AuthContext],
      second: PageEffect[Msg, S, AuthContext]
  ): PageEffect[Msg, S, AuthContext]
  final case class Error(message: String) extends PageEffect[Nothing, Any, Any]
  case object Logout extends PageEffect[Nothing, Any, Any]
  object Navigate:
    def apply[Target](to: Target)(using
        navigationTarget: NavigationTarget[Target]
    ): PageEffect[Nothing, Any, Any]
  final case class Command[S, AuthContext, A] private[marcel] (...) extends PageEffect[Nothing, S, AuthContext]:
    def authorizeForUi(
        actor: Option[User],
        db: TypedDb[S],
        authContext: AuthContext
    ): List[OperationError]
    def canRun(actor: Option[User], db: TypedDb[S], authContext: AuthContext): Boolean
  object Command:
    def unapply[S, AuthContext, A](
        command: Command[S, AuthContext, A]
    ): Some[(CommandSpec[S, AuthContext, A, Any], A, Option[ClientReqId])]
  final case class Query[S, AuthContext, A, R] private[marcel] (...) extends PageEffect[Nothing, S, AuthContext]:
    def authorizeForUi(
        actor: Option[User],
        db: TypedDb[S],
        authContext: AuthContext
    ): List[OperationError]
  final case class Toast(intent: ToastIntent) extends PageEffect[Nothing, Any, Any]
  final case class SetPresence(secret: Option[String]) extends PageEffect[Nothing, Any, Any]
```

## `framework/js/page/Link.scala`
_Link / NavLink and PageEffect.Navigate targets — urlFor links, UrlString, NativePage, StoredFileRef; links also Email, PhoneNumber, DownloadFile_

```scala
package marcel.page

sealed trait LinkTarget[Target]
sealed trait NavigationTarget[Target] extends LinkTarget[Target]
object LinkTarget:
  given NavigationTarget[InternalUrl] with
  given NavigationTarget[StaticUrl] with
  given NavigationTarget[UrlString] with
  given NavigationTarget[NativePage] with
  given NavigationTarget[StoredFileRef] with
  given LinkTarget[Email] with
  given LinkTarget[PhoneNumber] with
  given LinkTarget[DownloadFile] with
object Link:
  def apply[M, Target](to: Target, cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  )(using linkTarget: LinkTarget[Target]): Html[M]
object NavLink:
  def apply[M](
      to: InternalUrl,
      currentUrl: Option[InternalUrl],
      cls: String = "",
      activeCls: String = "",
      alsoActiveOn: List[PageCase] = Nil,
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M]
```

## `framework/js/platform/StoredFileRefPlatform.scala`
_StoredFileRef.url — a stored file as an img src_

```scala
package marcel.platform

trait StoredFileRefPlatform:
  extension (file: StoredFileRef)
    def url: String
```

## `framework/js/page/DownloadFile.scala`
_DownloadFile — a file the page builds, saved through a Link_

```scala
package marcel.page

enum TextMediaType:
  case Calendar, Csv, Tsv, Json, PlainText, Markdown, Html, Xml, VCard, Svg
enum BinaryMediaType:
  case Pdf, Png, Jpeg, Zip, Other
enum DownloadContent:
  case Text(text: String, mediaType: TextMediaType)
  case Bytes(bytes: IArray[Byte], mediaType: BinaryMediaType)
final case class DownloadFile(fileName: NonEmptyString, content: DownloadContent)
```

## `framework/shared/routes/urlRoutes.scala`
_Routes / Route / urlFor / pageCase — the typed route table (js/AppRoutes.scala)_

```scala
package marcel.routes

trait UrlArg[A]:
  def parse(segment: String): Option[A]
  def show(a: A): String
object UrlArg:
  given UrlArg[String] with
    def parse(segment: String): Option[String]
    def show(a: String): String
  given UrlArg[Int] with
    def parse(segment: String): Option[Int]
    def show(a: Int): String
  given UrlArg[Long] with
    def parse(segment: String): Option[Long]
    def show(a: Long): String
  given [E]: UrlArg[RefTo[E]] with
    def parse(segment: String): Option[RefTo[E]]
    def show(a: RefTo[E]): String
  given [E <: scala.reflect.Enum](using codec: EnumCodec[E]): UrlArg[E] with
    def parse(segment: String): Option[E]
    def show(a: E): String
final class HoleSpec[I, O] private[marcel] (...)
def arg[A](using codec: UrlArg[A]): HoleSpec[A, A]
def entity[E](using ed: EntityDef[E]): HoleSpec[E, RefTo[E]]
final class Pattern1[I, O] private[marcel] (...):
  def /(lit: String): Pattern1[I, O]
  def /[I2, O2](h: HoleSpec[I2, O2]): Pattern2[I, O, I2, O2]
final class Pattern2[I1, O1, I2, O2] private[marcel] (...):
  def /(lit: String): Pattern2[I1, O1, I2, O2]
  def /[I3, O3](h: HoleSpec[I3, O3]): Pattern3[I1, O1, I2, O2, I3, O3]
final class Pattern3[I1, O1, I2, O2, I3, O3] private[marcel] (...):
  def /(lit: String): Pattern3[I1, O1, I2, O2, I3, O3]
extension (path: String)
  def /[I, O](h: HoleSpec[I, O]): Pattern1[I, O]
opaque type InternalUrl
opaque type PageCase
sealed abstract class RouteEntry[+P] private[marcel] (...)
object Route:
  def static[C](path: String)(page: => C): Route0[C]
  def apply[C]: RouteFor[C]
final class RouteFor[C] private[marcel] (...):
  def apply[I, O](pattern: Pattern1[I, O])(build: I => C)(extract: C => O)(using
      ClassTag[C]
  ): Route1[C, I, O, Nothing]
  def apply[I1, O1, I2, O2](pattern: Pattern2[I1, O1, I2, O2])(build: (I1, I2) => C)(
      extract: C => (O1, O2)
  )(using ClassTag[C]): Route2[C, I1, O1, I2, O2, Nothing]
  def apply[I1, O1, I2, O2, I3, O3](pattern: Pattern3[I1, O1, I2, O2, I3, O3])(
      build: (I1, I2, I3) => C
  )(extract: C => (O1, O2, O3))(using
      ClassTag[C]
  ): Route3[C, I1, O1, I2, O2, I3, O3, Nothing]
final class Route0[C] private[marcel] (...) extends RouteEntry[C](...)
sealed abstract class ParameterizedRoute[C, +P] private[marcel] (...) extends RouteEntry[P](...)
final class Route1[C, I, O, +F] private[marcel] (...) extends ParameterizedRoute[C, C | F](...):
  def onMissing[G](fallback: O => G): Route1[C, I, O, G]
final class Route2[C, I1, O1, I2, O2, +F] private[marcel] (...) extends ParameterizedRoute[C, C | F](...):
  def onMissing[G](fallback: (O1, O2) => G): Route2[C, I1, O1, I2, O2, G]
final class Route3[C, I1, O1, I2, O2, I3, O3, +F] private[marcel] (...) extends ParameterizedRoute[C, C | F](...):
  def onMissing[G](fallback: (O1, O2, O3) => G): Route3[C, I1, O1, I2, O2, I3, O3, G]
final class Routes[Page, Entries <: Tuple] private[marcel] (...):
  def onUnmatched(page: String => Page): Routes[Page, Entries]
  transparent inline def urlFor[C <: Page]: Any
  inline def pageCase[C <: Page]: PageCase
  def fromUrl(url: String, db: RawDb): Either[String, Page]
  def toUrl(page: Page): String
  def ownsPage(page: Page): Boolean
  def entityGuard(page: Page, db: RawDb): Option[Either[String, Page]]
object Routes:
  transparent inline def apply[Page](inline entries: RouteEntry[Page]*): Routes[Page, ?]
```

## `framework/shared/routes/PublicPages.scala`
_PublicPages / DescribedPage / StaticPage / PageInfo / PageImage — title, link preview and sitemap of public pages (shared/AppPublicPages.scala)_

```scala
package marcel.routes

type PageText = String | Message
enum PageImage:
  case Asset(path: String)
  case Stored(file: StoredFileRef)
  case External(url: UrlString)
final case class PageInfo(
    title: PageText,
    description: PageText,
    image: Option[PageImage] = None
)
sealed trait PageSubject[O, T]
object PageSubject:
  given namedRow[E](using entityDef: EntityDef[E]): PageSubject[RefTo[E], E] with
sealed trait PublicPageEntry
final class DescribedPage private (...) extends PublicPageEntry
object DescribedPage:
  def apply(path: String)(info: => PageInfo): DescribedPage
  def apply[I, O, T](address: Pattern1[I, O])(using
      subject: PageSubject[O, T]
  )(
      info: T => PageInfo
  ): DescribedPage
  def apply[I1, O1, T1, I2, O2, T2](address: Pattern2[I1, O1, I2, O2])(using
      first: PageSubject[O1, T1],
      second: PageSubject[O2, T2]
  )(info: (T1, T2) => PageInfo): DescribedPage
  def apply[I1, O1, T1, I2, O2, T2, I3, O3, T3](
      address: Pattern3[I1, O1, I2, O2, I3, O3]
  )(using
      first: PageSubject[O1, T1],
      second: PageSubject[O2, T2],
      third: PageSubject[O3, T3]
  )(info: (T1, T2, T3) => PageInfo): DescribedPage
final class UndescribedPage private (...) extends PublicPageEntry
object UndescribedPage:
  def apply(
      address: String | Pattern1[?, ?] | Pattern2[?, ?, ?, ?] | Pattern3[?, ?, ?, ?, ?, ?]
  ): UndescribedPage
final class StaticPage private (...) extends PublicPageEntry
object StaticPage:
  def apply(path: String)(info: => PageInfo): StaticPage
final class StaticUrl private (...)
object StaticUrl:
  def apply(path: String): StaticUrl
final class PublicPages private (...)
object PublicPages:
  val none: PublicPages
  def apply(entries: PublicPageEntry*): PublicPages
```

## `framework/js/page/StaticViews.scala`
_StaticViews / StaticView — the views of static pages (js/AppStaticViews.scala)_

```scala
package marcel.page

final class StaticView private (...)
object StaticView:
  def apply(path: String, scripts: List[String] = Nil, styles: List[String] = Nil)(
      view: => Html[Nothing]
  ): StaticView
trait StaticViews:
  def all: List[StaticView]
```

## `framework/js/page/ActionHandle.scala`
_ActionHandle — command invocation state for pages_

```scala
package marcel.page

final case class ActionHandle[S, AuthContext, A](
    spec: CommandSpec[S, AuthContext, A, Any],
    pending: Boolean = false,
    lastReqId: Option[ClientReqId] = None,
    private[marcel] val failure: Option[ActionHandle.Failure] = None,
    confirmed: Boolean = false,
    private[marcel] val submissions: Map[Json, ActionHandle.Submission[A]] = Map.empty,
    private[marcel] val editConflict: Option[EditConflict] = None,
    private[marcel] val earlierRefusal: Option[FieldRefusal] = None
):
  def lastError: Option[String]
  def run(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): (ActionHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext])
  def confirm(clientReqId: ClientReqId): ActionHandle[S, AuthContext, A]
  def reject(
      clientReqId: ClientReqId,
      errors: List[OperationError]
  ): ActionHandle[S, AuthContext, A]
  def fail(clientReqId: ClientReqId, message: Message): ActionHandle[S, AuthContext, A]
  def clearError: ActionHandle[S, AuthContext, A]
  def clearConfirmed: ActionHandle[S, AuthContext, A]
object ActionHandle:
  def unapply[S, AuthContext, A](handle: ActionHandle[S, AuthContext, A])
extension [S, AuthContext, A, P](spec: CommandSpec[S, AuthContext, A, P])
  def action: ActionHandle[S, AuthContext, A]
```

## `framework/js/page/QueryHandle.scala`
_QueryHandle — argument-bound server-query state for pages_

```scala
package marcel.page

final class QueryHandle[S, AuthContext, A, R] private (...):
  def isLoading: Boolean
  def resolvedArgs: Option[A]
  def run(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): (QueryHandle[S, AuthContext, A, R], PageEffect[Nothing, S, AuthContext])
  def resultFor(currentArgs: A): Option[R]
  def clear: QueryHandle[S, AuthContext, A, R]
  def expireOn(
      @scala.annotation.unused confirmedCommand: ConfirmedCommand
  ): QueryHandle[S, AuthContext, A, R]
extension [S, AuthContext, A, P, R](spec: QuerySpec[S, AuthContext, A, P, R])
  def query: QueryHandle[S, AuthContext, A, R]
```

## `framework/js/page/Live.scala`
_Live / Spec.watch(args) — a live query's latest result, read in a page view_

```scala
package marcel.page

enum Live[+R]:
  case Pending
  case Ready(value: R)
  def fold[B](whilePending: => B)(ready: R => B): B
extension [A, R](spec: LiveQuerySpec[?, ?, A, ?, R])
  def watch(args: A): Live[R]
```

## `framework/js/page/ConfirmedCommand.scala`
_ConfirmedCommand — commandConfirmed hook payload (guard via .is)_

```scala
package marcel.page

final case class ConfirmedCommand(
    clientReqId: ClientReqId,
    command: CommandName,
    patch: DbPatch
):
  def is(spec: CommandSpec[?, ?, ?, ?]): Boolean
```

## `framework/js/shell/AppViewMsg.scala`
_Typed app-global and page-local UI messages_

```scala
package marcel.shell

enum AppViewMsg[+PageMsg, +AppMsg]:
  case Page(msg: PageMsg)
  case App(msg: AppMsg)
```

