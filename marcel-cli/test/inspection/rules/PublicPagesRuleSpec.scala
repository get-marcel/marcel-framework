package marcel.cli.inspection.rules

import java.nio.file.{Files, Path}
import marcel.cli.inspection.*
import marcel.cli.report.*
import marcel.cli.scaffold.{FrameworkJars, ScaffoldFixtures}
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite
import scala.concurrent.duration.*

class PublicPagesRuleSpec extends FunSuite:
  override val munitTimeout: Duration = 10.minutes

  private val paths =
    """package app
      |import marcel.codec.*
      |import marcel.routes.*
      |object AppPaths:
      |  transparent inline def newRecipe = "/recipes/new"
      |  transparent inline def recipe = "/recipes" / arg[String]
      |  transparent inline def account = "/account"
      |  transparent inline def forgotten = "/forgotten"
      |  transparent inline def year = "/years" / arg[Int]
      |  transparent inline def boardsIn = "/boards" / arg[Status]
      |  transparent inline def board = "/boards" / arg[Int]
      |  transparent inline def landing = "/"
      |  transparent inline def terms = "/terms"
      |enum Status derives EnumCodec:
      |  case Open, Done
      |""".stripMargin

  private val routes =
    """//> using target.platform scala-js
      |package app
      |import marcel.policy.*
      |import marcel.routes.*
      |enum Page:
      |  case NewRecipe() extends Page, PublicPage
      |  case Recipe(slug: String) extends Page, PublicPage
      |  case Account() extends Page, AuthedPage
      |  case Year(year: Int) extends Page, PublicPage
      |  case BoardsIn(status: Status) extends Page, AuthedPage
      |  case Board(number: Int) extends Page, PublicPage
      |object AppRoutes:
      |  val table = Routes[Page](
      |    Route.static[Page.NewRecipe](AppPaths.newRecipe)(Page.NewRecipe()),
      |    Route[Page.Recipe](AppPaths.recipe)(slug => Page.Recipe(slug))(_.slug),
      |    Route.static[Page.Account](AppPaths.account)(Page.Account()),
      |    Route[Page.Year](AppPaths.year)(year => Page.Year(year))(_.year),
      |    Route[Page.BoardsIn](AppPaths.boardsIn)(status => Page.BoardsIn(status))(_.status),
      |    Route[Page.Board](AppPaths.board)(number => Page.Board(number))(_.number)
      |  )
      |""".stripMargin

  private def declaration(name: String, entries: String): String =
    s"object $name:\n  val all: PublicPages = PublicPages($entries)\n"

  private val recipe = "DescribedPage(AppPaths.recipe)(slug => PageInfo(slug, slug))"

  private val staticViews =
    """//> using target.platform scala-js
      |package app
      |import marcel.page.*
      |import marcel.routes.*
      |import tyrian.Html
      |import tyrian.Html.*
      |object AppStaticViews extends StaticViews:
      |  def all: List[StaticView] = List(
      |    StaticView(AppPaths.landing, styles = List("landing.css"))(landing),
      |    StaticView(AppPaths.account)(landing),
      |    StaticView("/unlisted")(landing)
      |  )
      |  private def landing: Html[Nothing] = div(
      |    Link(to = StaticUrl(AppPaths.terms))(text("Terms")),
      |    Link(to = StaticUrl(AppPaths.year.toString))(text("Computed")),
      |    Link(to = StaticUrl(AppPaths.forgotten))(text("Forgotten"))
      |  )
      |""".stripMargin

  /** The findings of each declaration, all compiled in one app, and `views` for those of
    * `js/AppStaticViews.scala`.
    */
  private def routeFindings(
      declarations: Seq[(String, String)],
      views: String = staticViews
  ): Map[String, List[Diagnostic]] =
    val (source, app) = inspected(declarations, views)
    val lines = source.linesIterator.toVector
    AppWorkspace.ran(app.publicPages).groupBy { finding =>
      val line = finding.source.fold(fail(s"no source: $finding"))(_.line)
      if finding.path == "js/AppStaticViews.scala" then "views"
      else
        lines
          .take(line)
          .reverseIterator
          .collectFirst { case s"object $name:" => name }
          .getOrElse("")
    }

  private def inspected(
      declarations: Seq[(String, String)],
      views: String
  ): (String, AppInspection.ScalaJsPlatform) =
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-public-pages"))
    FrameworkJars.renderDevProject(workspace.root)
    val source = "package app\nimport marcel.routes.*\n" +
      declarations.map(declaration).mkString
    AppWorkspace.write(workspace, "shared/AppPaths.scala", paths)
    AppWorkspace.write(workspace, "shared/AppPublicPages.scala", source)
    AppWorkspace.write(workspace, "js/AppRoutes.scala", routes)
    AppWorkspace.write(workspace, "js/AppStaticViews.scala", views)
    source -> AppInspection
      .inspectScalaJsPlatform(workspace)
      .fold(failure => fail(s"inspection failed: $failure"), identity)

  test("a declaration is held to the route table's addresses, order and login") {
    val findings = routeFindings(
      Seq(
        "Complete" -> s"UndescribedPage(AppPaths.newRecipe), $recipe",
        "Empty" -> "",
        "Captures" -> recipe,
        "WithoutRoute" -> """DescribedPage(AppPaths.forgotten)(PageInfo("Title", "Text"))""",
        "BehindLogin" -> """DescribedPage(AppPaths.account)(PageInfo("Title", "Text"))""",
        "OtherParamType" -> """DescribedPage("/years" / arg[String])(year => PageInfo(year, year))""",
        "SameShape" -> """DescribedPage(AppPaths.board)(number => PageInfo(s"Board $number", ""))""",
        "Repeated" -> s"UndescribedPage(AppPaths.recipe), $recipe",
        "OutOfOrder" -> "UndescribedPage(AppPaths.recipe), UndescribedPage(AppPaths.newRecipe)",
        "Spread" -> "List.empty[PublicPageEntry]*",
        "Static" -> (
          """StaticPage(AppPaths.landing)(PageInfo("Title", "Text")), """ +
            """StaticPage(AppPaths.terms)(PageInfo("Title", "Text")), """ +
            """StaticPage(AppPaths.account)(PageInfo("Title", "Text"))"""
        )
      )
    )
    assertEquals(
      findings.view.mapValues(_.map(finding => finding.code -> finding.message)).toMap,
      Map[String, List[(DiagnosticCode, String)]](
        "Captures" -> List(
          InspectionCode.PublicPageRouteMismatch ->
            ("/recipes/:param also fits URLs of the route /recipes/new, which would show this " +
              "page's data")
        ),
        "WithoutRoute" -> List(
          InspectionCode.PublicPageRouteMismatch -> "no route has the address /forgotten"
        ),
        "BehindLogin" -> List(
          InspectionCode.PublicPageRouteMismatch ->
            "the page at /account requires login, so no visitor can open what it describes"
        ),
        "OtherParamType" -> List(
          InspectionCode.PublicPageRouteMismatch -> "no route has the address /years/:param"
        ),
        "Repeated" -> List(
          InspectionCode.PublicPageRouteMismatch ->
            "/recipes/:param is already listed, and only its first entry counts"
        ),
        "OutOfOrder" -> List(
          InspectionCode.PublicPageRouteMismatch ->
            "the earlier entry /recipes/:param takes URLs of /recipes/new"
        ),
        "Spread" -> List(
          InspectionCode.PublicPagesUnreadable ->
            "a public page is not written in place, so it cannot be compared with the route table"
        ),
        "Static" -> List(
          InspectionCode.StaticPageMismatch -> "the static page /terms has no view",
          InspectionCode.StaticPageMismatch ->
            "the static page /account has the address of a route, which nobody could open"
        ),
        "views" -> List(
          InspectionCode.StaticPageMismatch -> "no static page has the address /unlisted",
          InspectionCode.PublicPagesUnreadable ->
            ("the address of this StaticUrl is not written in place, so it cannot be compared " +
              "with the static pages"),
          InspectionCode.StaticPageMismatch -> "no static page has the address /forgotten"
        )
      )
    )
  }

  test("a view with a computed address is refused, and its page is not said to lack a view") {
    val views =
      """//> using target.platform scala-js
        |package app
        |import marcel.page.*
        |import tyrian.Html.*
        |object AppStaticViews extends StaticViews:
        |  def all: List[StaticView] = List(StaticView("/".trim)(div()))
        |""".stripMargin
    val pages = """StaticPage(AppPaths.landing)(PageInfo("Title", "Text")), """ +
      """StaticPage("/a/b")(PageInfo("Title", "Text"))"""
    val (_, app) = inspected(Seq("Static" -> pages), views)
    assertEquals(app.contract.staticPageRoutes, List("/", "/a/b"))
    assertEquals(
      AppWorkspace.ran(app.publicPages).map(finding => finding.code -> finding.message),
      List[(DiagnosticCode, String)](
        InspectionCode.PublicPagesUnreadable ->
          ("the address of this StaticView is not written in place, so it cannot be compared " +
            "with the static pages")
      )
    )
  }

  private def skeletonWithPublicHome(): WorkspaceLayout =
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-public-pages-skeleton"))
    ScaffoldFixtures.copyTree(Path.of("framework/.skeleton"), workspace.root)
    FrameworkJars.renderDevProject(workspace.root)
    val declarationPath = workspace.resolve("shared/AppPublicPages.scala")
    val lines = Files.readString(declarationPath).linesIterator.toVector
    val start = lines.indexWhere(_.contains("// DescribedPage(AppPaths.home)"))
    val end = lines.indexWhere(_.trim == "// ),", start)
    assert(start >= 0 && end > start, lines.mkString("\n"))
    val example = lines.slice(start, end + 1).map(_.replaceFirst("// ", ""))
    Files.writeString(
      declarationPath,
      (lines.take(start) ++ example ++ lines.drop(end + 1))
        .mkString("\n")
        .replace("import marcel.routes.*", "import marcel.i18n.*\nimport marcel.routes.*")
    ): Unit
    workspace

  private def publicPageFindings(workspace: WorkspaceLayout): List[(DiagnosticCode, String)] =
    AppInspection
      .inspect(workspace)
      .fold(
        failure => fail(s"inspection failed: $failure"),
        app => AppWorkspace.ran(app.rules.publicPages)
      )
      .map(finding => finding.code -> finding.path)

  test("the skeleton's own example passes, and must stay connected to both entry points") {
    val workspace = skeletonWithPublicHome()
    assertEquals(publicPageFindings(workspace), Nil)

    List("jvm/AppMain.scala", "js/App.scala").foreach { file =>
      val path = workspace.resolve(file)
      val source = Files.readString(path)
      val disconnected =
        source.linesIterator.filterNot(_.contains("def publicPages")).mkString("\n")
      assertNotEquals(disconnected, source.stripTrailing)
      Files.writeString(path, disconnected): Unit
    }
    assertEquals(
      publicPageFindings(workspace),
      List[(DiagnosticCode, String)](
        InspectionCode.PublicPagesNotConnected -> "jvm/AppMain.scala",
        InspectionCode.PublicPagesNotConnected -> "js/App.scala"
      )
    )
  }
