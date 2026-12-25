package marcel.test

import java.time.Instant

import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.routes.*
import marcel.values.*
import marcel.page.*
import marcel.effects.Clock
import munit.FunSuite
import tyrian.Cmd
import marcel.i18n.TestMessages

/** `PageEffect.Command.authorizeForUi` / `PageEffect.Query.authorizeForUi` — the local pre-flight
  * the shell runs before it POSTs, and the same call pages make through `canRun` to hide or disable
  * a control.
  *
  * The contract that matters is that BOTH overloads forward all four inputs (args, actor, db,
  * authContext) into the spec's access rule unchanged: an access rule that reads only one of them
  * must still decide the outcome. A dropped or reordered argument would make the browser show a
  * control the server refuses (or hide one it would accept), which is exactly the drift these
  * checks exist to prevent.
  */
class PageEffectSpec extends FunSuite:

  enum LocalMsg:
    case Loaded(value: Int)

  enum AppMsg:
    case Page(message: LocalMsg)

  enum Destination:
    case Details(articleId: String)

  final val destinations = Routes[Destination](
    Route[Destination.Details]("/articles" / arg[String])(Destination.Details(_))(_.articleId)
  )

  private def article(articleId: String): InternalUrl =
    destinations.urlFor[Destination.Details](articleId)

  test("map lifts messages emitted by Run"):
    val effect: PageEffect[LocalMsg, Any, Unit] =
      PageEffect.Run(Cmd.emit(LocalMsg.Loaded(42)))

    effect.map(AppMsg.Page.apply) match
      case PageEffect.Run(Cmd.Emit(message)) =>
        assertEquals(message, AppMsg.Page(LocalMsg.Loaded(42)))
      case other => fail(s"expected Run(Emit), got $other")

  test("map preserves a typed Navigate destination"):
    val effect: PageEffect[LocalMsg, Any, Unit] =
      PageEffect.Navigate(article("article-1"))

    assertEquals(
      effect.map(AppMsg.Page.apply),
      PageEffect.Navigate(article("article-1"))
    )

  test("map preserves a framework-owned native destination"):
    val effect: PageEffect[LocalMsg, Any, Unit] = PageEffect.Navigate(NativePage.People)

    assertEquals(effect.map(AppMsg.Page.apply), PageEffect.Navigate(NativePage.People))

  test("batch preserves effect order and map lifts nested Run messages"):
    val effect: PageEffect[LocalMsg, Any, Unit] = PageEffect.batch(
      PageEffect.Run(Cmd.emit(LocalMsg.Loaded(7))),
      PageEffect.Navigate(article("article-2"))
    )

    effect.map(AppMsg.Page.apply) match
      case PageEffect.Batch(PageEffect.Run(Cmd.Emit(message)), navigation) =>
        assertEquals(message, AppMsg.Page(LocalMsg.Loaded(7)))
        assertEquals(navigation, PageEffect.Navigate(article("article-2")))
      case other => fail(s"expected ordered Run/Navigate batch, got $other")

  test("batch accepts native and typed app navigation together"):
    val effect: PageEffect[LocalMsg, Any, Unit] = PageEffect.batch(
      PageEffect.Navigate(NativePage.People),
      PageEffect.Navigate(article("article-3"))
    )

    effect match
      case PageEffect.Batch(native, app) =>
        assertEquals(native, PageEffect.Navigate(NativePage.People))
        assertEquals(app, PageEffect.Navigate(article("article-3")))
      case other => fail(s"expected ordered native/app Navigate batch, got $other")

  case class Article(
      id: RefTo[Article],
      createdAt: Instant,
      updatedAt: Instant,
      slug: String
  ) extends Entity[Article] derives MarcelCodec, MarcelEntity

  final case class Publish(slug: String) derives MarcelCodec
  final case class Search(term: String) derives MarcelCodec
  final case class Hits(slugs: List[String]) derives MarcelCodec

  /** The one access rule both specs share. It reads every input the caller passes, so a test can
    * flip exactly one of them and watch the verdict move.
    */
  private def readsEverything[Target](
      slugOf: Target => String
  ): AccessRule[Any, Boolean, Target, Unit] =
    AccessRule[Any, Boolean, Target] { (target, ctx) =>
      val errors = List(
        Option.when(slugOf(target).isEmpty)(
          OperationError.Field("slug", "EMPTY_SLUG", TestMessages.text("empty"))
        ),
        Option.when(ctx.actor.isEmpty)(
          OperationError.Permission("NO_ACTOR", TestMessages.text("login required"))
        ),
        Option.when(!ctx.authContext)(
          OperationError.Permission("NOT_EDITOR", TestMessages.text("editors only"))
        ),
        Option.when(ctx.db.rawDb.isEmpty)(
          OperationError.Form("EMPTY_DB", TestMessages.text("nothing to publish"))
        )
      )
      errors.flatten
    }

  object PublishCommand extends CommandSpec[Any, Boolean, Publish, Unit]:
    def access: AccessRule[Any, Boolean, Publish, Unit] = readsEverything(_.slug)
    def validate(args: Publish, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Publish, db: TypedDb[Any]): List[EventDraft] = Nil

  object SearchQuery extends QuerySpec[Any, Boolean, Search, Unit, Hits]:
    def access: AccessRule[Any, Boolean, Search, Unit] = readsEverything(_.term)

  private val editor: User = User(
    id = RefTo[User]("user-editor"),
    createdAt = Instant.EPOCH,
    updatedAt = Instant.EPOCH,
    email = Email.unsafe("editor@example.com"),
    isActive = true,
    scopes = PermissionScopes.empty
  )

  private val populatedDb: TypedDb[Any] =
    TypedDb.detached[Any](
      Map(
        EntityName("article") -> Map(
          Ref("article-1") -> Map(
            "id" -> "article-1".asJson,
            "createdAt" -> 0L.asJson,
            "updatedAt" -> 0L.asJson,
            "slug" -> "hello".asJson
          )
        )
      )
    )

  private val emptyDb: TypedDb[Any] = TypedDb.detached[Any](Map.empty)

  private val publishCommand: PageEffect.Command[Any, Boolean, Publish] =
    PageEffect.Command(PublishCommand, Publish("hello"))

  private val searchQuery: PageEffect.Query[Any, Boolean, Search, Hits] =
    PageEffect.Query(SearchQuery, Search("hello"), ClientReqId("req-1"))

  test("Command.authorizeForUi returns no errors when every input satisfies the rule"):
    assertEquals(publishCommand.authorizeForUi(Some(editor), populatedDb, true), Nil)

  test("Command.authorizeForUi forwards the args — an empty slug is rejected"):
    val emptySlug: PageEffect.Command[Any, Boolean, Publish] =
      PageEffect.Command(PublishCommand, Publish(""))
    assertEquals(
      emptySlug.authorizeForUi(Some(editor), populatedDb, true).map(OperationError.code),
      List("EMPTY_SLUG")
    )

  test("Command.authorizeForUi forwards the actor — anonymous is rejected"):
    assertEquals(
      publishCommand.authorizeForUi(None, populatedDb, true).map(OperationError.code),
      List("NO_ACTOR")
    )

  test("Command.authorizeForUi forwards the authContext — a non-editor is rejected"):
    assertEquals(
      publishCommand.authorizeForUi(Some(editor), populatedDb, false).map(OperationError.code),
      List("NOT_EDITOR")
    )

  test("Command.authorizeForUi forwards the db — an empty working set is rejected"):
    assertEquals(
      publishCommand.authorizeForUi(Some(editor), emptyDb, true).map(OperationError.code),
      List("EMPTY_DB")
    )

  test("Command.authorizeForUi returns every failing reason, not just the first"):
    assertEquals(
      publishCommand.authorizeForUi(None, emptyDb, false).map(OperationError.code),
      List("NO_ACTOR", "NOT_EDITOR", "EMPTY_DB")
    )

  test("Command.canRun is exactly authorizeForUi being empty"):
    assert(publishCommand.canRun(Some(editor), populatedDb, true))
    assert(!publishCommand.canRun(None, populatedDb, true))
    assert(!publishCommand.canRun(Some(editor), populatedDb, false))

  test("Query.authorizeForUi returns no errors when every input satisfies the rule"):
    assertEquals(searchQuery.authorizeForUi(Some(editor), populatedDb, true), Nil)

  test("Query.authorizeForUi forwards the args — an empty term is rejected"):
    val emptyTerm: PageEffect.Query[Any, Boolean, Search, Hits] =
      PageEffect.Query(SearchQuery, Search(""), ClientReqId("req-2"))
    assertEquals(
      emptyTerm.authorizeForUi(Some(editor), populatedDb, true).map(OperationError.code),
      List("EMPTY_SLUG")
    )

  test("Query.authorizeForUi forwards the actor — anonymous is rejected"):
    assertEquals(
      searchQuery.authorizeForUi(None, populatedDb, true).map(OperationError.code),
      List("NO_ACTOR")
    )

  test("Query.authorizeForUi forwards the authContext — a non-editor is rejected"):
    assertEquals(
      searchQuery.authorizeForUi(Some(editor), populatedDb, false).map(OperationError.code),
      List("NOT_EDITOR")
    )

  test("Query.authorizeForUi forwards the db — an empty working set is rejected"):
    assertEquals(
      searchQuery.authorizeForUi(Some(editor), emptyDb, true).map(OperationError.code),
      List("EMPTY_DB")
    )
