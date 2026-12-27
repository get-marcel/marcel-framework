package marcel.test

import cats.effect.IO
import cats.syntax.all.*
import io.circe.{Decoder, Encoder}
import marcel.codec.MarcelCodec
import marcel.core.*
import marcel.entity.*
import marcel.i18n.{Messages, t}
import marcel.page.*
import marcel.policy.*
import marcel.read.*
import marcel.routes.*
import marcel.rules.*
import marcel.server.PublicPageViews
import marcel.shell.{HandleScan, MarcelTyrianApp}
import munit.CatsEffectSuite
import org.jsoup.Jsoup
import tyrian.*
import tyrian.Html.*

/** The views of the app that `PublicPagesFixture` describes. */
object RecipeViews extends PublicPageViews:
  import PublicPagesFixture.*

  enum Page[+M]:
    case Home extends Page[Nothing], PublicPage
    case Shown(ref: RefTo[Recipe]) extends Page[Nothing], PublicPage
    case Year(year: Int) extends Page[Nothing], PublicPage
    case Account extends Page[Nothing], AuthedPage

  final case class NoArgs() derives MarcelCodec

  object Popular extends LiveQuerySpec[Any, Boolean, NoArgs, Unit, List[String]]:
    def access: AccessRule[Any, Boolean, NoArgs, Unit] = AccessRule.public[Any, NoArgs]

  object App
      extends MarcelTyrianApp[Page, Nothing, Unit, Nothing, Any, Boolean](using
        new SchemaEntities[Any](List(entityDef)),
        Decoder[Boolean],
        Encoder[Boolean]
      ):
    val initialPage: Page[Any] = Page.Home
    val initialAppState: Unit = ()
    val readPolicy: ReadPolicy.Aux[Any, Boolean] = new ReadPolicy[Any]:
      type AuthContext = Boolean
      def rules: ReadRules[Any, Boolean] = ReadRules.unsafeAllowAll[Any, Boolean]
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Boolean = actor.isDefined
    val invariants: InvariantSet = InvariantSet.empty
    val pageTiers: PageTiers[Page[Any]] = PageTiers.unsafe[Page[Any]]()
    val handleLifecycle: HandleScan[Page[Any]] = HandleScan.derived
    val routes = Routes[Page[Any]](
      Route.static[Page.Home.type]("/")(Page.Home),
      Route[Page.Shown]("/shown" / entity[Recipe])(recipe => Page.Shown(recipe.id))(_.ref),
      Route[Page.Year]("/years" / arg[Int])(Page.Year(_))(_.year),
      Route.static[Page.Account.type]("/account")(Page.Account)
    )

    def viewPublic[M](
        page: Page[M] & PublicPage,
        state: Unit,
        db: TypedDb[Any],
        viewer: Viewer,
        context: Boolean
    ): Html[Nothing] = page match
      case Page.Home => h1(t(app.Copy.greeting, "name" -> "Ana"))
      case Page.Shown(ref) => h1(db.rawDb(entityDef.name)(ref.toRef)("name").asString.get)
      case Page.Year(0) => p(Popular.watch(NoArgs()).fold("loading")(_.mkString))
      case Page.Year(1) => sys.error("this view has a bug")
      case Page.Year(2) => throw NoClassDefFoundError("only/in/Browsers")
      case Page.Year(year) => h1(s"Year $year")

    def viewAuthed[M](
        page: Page[M] & AuthedPage,
        state: Unit,
        db: TypedDb[Any],
        actor: User,
        context: Boolean
    ): Html[Nothing] = h1("Account")

    def updatePublic[M](
        page: Page[M] & PublicPage,
        state: Unit,
        db: TypedDb[Any],
        viewer: Viewer,
        context: Boolean,
        message: Nothing
    ): (M, PageEffect[Nothing, Any, Boolean]) = message

    def updateAuthed[M](
        page: Page[M] & AuthedPage,
        state: Unit,
        db: TypedDb[Any],
        actor: User,
        context: Boolean,
        message: Nothing
    ): (M, PageEffect[Nothing, Any, Boolean]) = message

  def html(path: String, rows: SettledRows[?], messages: Messages): Option[String] =
    App.publicPageHtml(path, rows, messages)

class PublicPageHtmlSpec extends CatsEffectSuite:
  import PublicPagesFixture.*

  private def headingAt(path: String, recipes: Recipe*): Option[String] =
    val rows = RecipeViews.App.readPolicy.viewerRows(
      None,
      TypedDb.detached[Any](rowsOf(recipes*)),
      Map(entityDef.name -> entityDef)
    )
    RecipeViews
      .html(path, rows.settled, Messages.source)
      .map(Jsoup.parse(_).select("#root h1").text)

  test("a public page is written from its URL and the rows it is given"):
    assertEquals(headingAt("/"), Some("Hello, Ana!"))
    assertEquals(headingAt("/years/2026"), Some("Year 2026"))
    assertEquals(headingAt("/shown/r1", recipe("r1", "Bread")), Some("Bread"))

  test("the browser draws what an anonymous first view cannot"):
    assertEquals(headingAt("/account"), None)
    assertEquals(headingAt("/nowhere"), None)
    assertEquals(headingAt("/shown/r1"), None)
    assertEquals(headingAt("/years/0"), None)
    assertEquals(headingAt("/years/3"), Some("Year 3"))

  test("pages written at once do not mix"):
    val names = (1 to 400).toList.map(n => s"Recipe $n")
    names
      .parTraverse(name => IO.blocking(headingAt("/shown/r1", recipe("r1", name))))
      .assertEquals(names.map(Some(_)))
