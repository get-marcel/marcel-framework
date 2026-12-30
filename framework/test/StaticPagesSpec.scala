package marcel.test

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import io.circe.{Encoder, Json}
import marcel.appaccess.DeclaredAccess
import marcel.auth.AuthConfig
import marcel.boot.*
import marcel.effects.CommandPortRegistry
import marcel.i18n.{I18nCatalogs, Locale, Locales, Message, Messages, t}
import marcel.page.*
import marcel.policy.*
import marcel.read.*
import marcel.routes.*
import marcel.runtime.*
import marcel.runtime.publication.{
  IndexRequirement,
  PublishedIndexPreparer,
  ServedIndex,
  StaticPagesError,
  WrittenStaticSite
}
import marcel.schema.*
import marcel.server.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.headers.`If-None-Match`
import org.http4s.server.websocket.WebSocketBuilder2
import org.jsoup.Jsoup
import org.typelevel.ci.*
import tyrian.Html.*

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

private enum LinkedPage:
  case Year(year: Int) extends LinkedPage, PublicPage

class StaticPagesSpec extends CatsEffectSuite:
  import RecipeViews.{Page, RecipeApp}

  private val landing =
    StaticPage("/")(PageInfo(Message(app.Copy.greeting, "name" -> "Ana"), "Recipes for all"))
  private val terms = StaticPage("/terms")(PageInfo("Terms", "Our terms"))
  private val declared = PublicPages(landing, terms)
  private val recipes = RecipeApp(declared, initialPage = Page.Year(2026))

  private val links = Routes[LinkedPage](
    Route[LinkedPage.Year]("/years" / arg[Int])(LinkedPage.Year(_))(_.year)
  )

  private def landingView = StaticView("/", scripts = List("home.js"), styles = List("home.css"))(
    div(
      h1(t(app.Copy.greeting, "name" -> "Ana")),
      img(src := "/assets/bread one.png", attribute("srcset", "assets/other.png 2x")),
      a(href := "https://cook.example/assets/away.png")("Away"),
      Link(to = StaticUrl("/terms"))(text("Terms")),
      Link(to = links.urlFor[LinkedPage.Year](7))(text("Year 7"))
    )
  )
  private def recursiveView = p(EndlessRecursion.depth(0).toString)
  private val termsView = StaticView("/terms")(p("Be kind"))

  private def problemOf(app: RecipeApp, views: StaticView*): Option[StaticSiteProblem] =
    app.staticSite(views.toList, Messages.source).swap.toOption

  test("every static page has one view, and every view a static page"):
    assertEquals(problemOf(recipes, termsView, landingView), None)
    assertEquals(problemOf(recipes, landingView), Some(StaticSiteProblem.WithoutView("/terms")))
    assertEquals(
      problemOf(recipes, landingView, termsView, termsView),
      Some(StaticSiteProblem.SeveralViews("/terms"))
    )
    assertEquals(
      problemOf(recipes, landingView, termsView, StaticView("/other")(p("x"))),
      Some(StaticSiteProblem.ViewNotListed("/other"))
    )

  test("a view that reads app data is refused"):
    val reading =
      StaticView("/terms")(p(RecipeViews.Popular.watch(RecipeViews.NoArgs()).fold("")(_.mkString)))
    assertEquals(
      problemOf(recipes, landingView, reading),
      Some(StaticSiteProblem.ReadsAppData("/terms"))
    )

  test("signing in leads to the initial page only when the app root is static"):
    def signedInPath(app: RecipeApp, views: StaticView*): Either[StaticSiteProblem, String] =
      app.staticSite(views.toList, Messages.source).map(_.signedInPath)
    assertEquals(signedInPath(recipes, landingView, termsView), Right("/years/2026"))
    assertEquals(
      signedInPath(RecipeApp(PublicPages(terms), Page.Year(2026)), termsView),
      Right("/")
    )
    assertEquals(
      signedInPath(RecipeApp(declared, Page.Home), landingView, termsView),
      Left(StaticSiteProblem.InitialPageIsStatic("/"))
    )

  private final class Views(app: RecipeApp, views: StaticView*) extends PublicPageViews:
    def html(
        path: String,
        rows: SettledRows[?],
        resultOf: LiveQueryKey => Option[Json],
        messages: Messages
    ): Option[String] = None
    def staticSite(messages: Messages): Either[StaticSiteProblem, StaticSite] =
      app.staticSite(views.toList, messages)

  private val views = Views(recipes, landingView, termsView)
  private val assets = Map(
    "home.js" -> "start()",
    "home.css" -> "h1{}",
    "bread one.png" -> "bread",
    "font.woff2" -> "font"
  )

  private def webDirectory(
      assets: Map[String, String] = assets,
      root: String = ""
  ): IO[Path] = IO.blocking {
    val webDir = Files.createTempDirectory("static-pages-spec-")
    val _ = Files.createDirectories(webDir.resolve("assets"))
    assets.foreach((name, content) => Files.writeString(webDir.resolve(s"assets/$name"), content))
    List("app.js", "boot.js", "app.css").foreach(name =>
      Files.writeString(webDir.resolve(name), name)
    )
    val _ = Files.writeString(
      webDir.resolve("index.html"),
      s"""<!doctype html><html><head><title>Cookbook</title>
        |<link rel="stylesheet" href="app.css"></head><body><div id="root">$root</div>
        |<script src="app.js"></script><script src="./boot.js"></script>
        |<script src="assets/visits.js"></script></body></html>""".stripMargin
    )
    webDir
  }

  private def build(
      webDir: Path,
      views: PublicPageViews,
      publicPages: PublicPages = declared
  ): IO[Either[StaticPagesError, Unit]] =
    PublishedIndexPreparer.prepare(webDir) *>
      PublishedIndexPreparer.writeStaticPages(webDir, publicPages, app.Copy.definitions, views)

  test("a page that names a missing file is not built"):
    for
      webDir <- webDirectory(assets - "bread one.png")
      result <- build(webDir, views)
    yield assertEquals(result, Left(StaticPagesError.MissingAsset("/", "bread one.png")))

  test("a page that no server could show is not built"):
    val untitled = PublicPages(landing, StaticPage("/terms")(sys.error("a broken title")))
    for
      splash <- webDirectory(root = "<p>Loading</p>").flatMap(build(_, views))
      unprepared <- webDirectory().flatMap(webDir =>
        PublishedIndexPreparer.writeStaticPages(webDir, declared, app.Copy.definitions, views)
      )
      broken <- webDirectory().flatMap(build(_, views, untitled)).attempt
    yield
      assertEquals(splash, Left(StaticPagesError.IndexWithoutRoot))
      assertEquals(unprepared, Left(StaticPagesError.MissingIndex))
      assertEquals(broken.left.map(_.getMessage), Left("a broken title"))

  private val publicUrl = AppPublicUrl.parse("https://cook.example/apps/book/").get
  private val site = PublicSite.of(declared, publicUrl)

  private def settled(
      webDir: Path,
      developmentViews: Option[IO[Option[PublicPageViews]]] = None,
      publicPages: PublicPages = declared
  ): IO[Either[StaticPagesError, StaticPages]] =
    for
      catalogs <- I18nCatalogs
        .load(webDir, Locales.only(Locale.En), app.Copy.definitions)
        .map(_.toOption.get)
      index <- ServedIndex
        .settle(webDir, catalogs.locales, IndexRequirement.PublishedOrSource, publicUrl)
        .map(_.toOption.get)
      pages <- StaticPages.settle(
        webDir,
        publicPages,
        developmentViews,
        index,
        PublicSite.of(publicPages, publicUrl),
        catalogs.default
      )
    yield pages

  private def server(webDir: Path, staticPages: StaticPages): Resource[IO, HttpApp[IO]] =
    for
      logPath <- Resource.eval(IO.blocking(Files.createTempFile("static-pages-spec-", ".db")))
      runtime <- Runtime.create(
        RuntimeOptions[Boolean, Unit, Unit](
          appPublicUrl = publicUrl,
          commandPorts = CommandPortRegistry(()),
          readPolicy = recipes.readPolicy,
          authContextEncoder = Encoder.encodeBoolean,
          authConfig = AuthConfig(secret = Array.fill[Byte](64)(7)),
          dbPath = logPath,
          entities = Nil,
          ports = ()
        )
      )
      socket <- Resource.eval(WebSocketBuilder2[IO])
    yield MarcelServer.secureApp(
      MarcelServer.routes(
        runtime,
        SchemaDoc(entities = Nil, commands = Nil, secrets = Nil, crons = Nil),
        recipes.readPolicy,
        Encoder.encodeBoolean,
        Map.empty,
        access = DeclaredAccess.inviteOnly,
        scopeRegistry = ScopeRegistry.empty,
        adminJobsEnabled = false,
        webDir = fs2.io.file.Path.fromNioPath(webDir),
        ws = socket,
        servedIndex = ServedIndex.Source(webDir, publicUrl),
        publicSite = site,
        staticPages = staticPages
      ),
      HttpSecurityEnv.fromProcessEnv
    )

  private final case class Answered(status: Status, headers: Headers, body: String):
    def header(name: String): Option[String] = headers.get(CIString(name)).map(_.head.value)

  private def get(app: HttpApp[IO], path: String, headers: Header.ToRaw*): IO[Answered] =
    app
      .run(Request[IO](Method.GET, Uri.unsafeFromString(path)).putHeaders(headers*))
      .flatMap(response =>
        response.bodyText.compile.string.map(Answered(response.status, response.headers, _))
      )

  private val sharedCaching = Some(StaticPages.SharedCaching._2)

  private def builtServer: Resource[IO, HttpApp[IO]] =
    for
      webDir <- Resource.eval(webDirectory())
      _ <- Resource.eval(build(webDir, views).assertEquals(Right(())))
      pages <- Resource.eval(settled(webDir).map(_.toOption.get))
      app <- server(webDir, pages)
    yield app

  test("a built page is a whole document without the app's scripts"):
    builtServer.use { app =>
      get(app, "/?utm=x").map { answer =>
        val document = Jsoup.parse(answer.body)
        def values(selector: String, attribute: String): List[String] =
          document.select(selector).asScala.map(_.attr(attribute)).toList
        def unversioned(urls: List[String]): List[String] = urls.map(_.replaceAll("=.{64}$", "="))
        assertEquals(answer.status, Status.Ok)
        assertEquals(document.select("h1").text, "Hello, Ana!")
        assertEquals(document.title, "Hello, Ana!")
        assertEquals(
          values("link[rel=canonical]", "href"),
          List("https://cook.example/apps/book/")
        )
        assertEquals(values("base", "href"), List("/apps/book/"))
        assertEquals(
          unversioned(values("script", "src")),
          List("assets/visits.js", "assets/home.js?v=")
        )
        assertEquals(
          unversioned(values("link[rel=stylesheet]", "href")),
          List("__marcel/app.css?v=", "assets/home.css?v=")
        )
        assertEquals(unversioned(values("img", "src")), List("assets/bread%20one.png?v="))
        assertEquals(
          values("a", "href"),
          List("https://cook.example/assets/away.png", "./terms", "./years/7")
        )
      }
    }

  test("a page opens however the address writes its escapes"):
    val escaped = PublicPages(
      StaticPage("/@school")(PageInfo("School", "")),
      StaticPage("/termos-é")(PageInfo("Terms", ""))
    )
    val escapedViews = Views(
      RecipeApp(escaped),
      StaticView("/@school")(p("Our school")),
      StaticView("/termos-é")(p("Be kind"))
    )
    val served =
      for
        webDir <- Resource.eval(webDirectory())
        _ <- Resource.eval(build(webDir, escapedViews, escaped).assertEquals(Right(())))
        pages <- Resource.eval(settled(webDir, publicPages = escaped).map(_.toOption.get))
        app <- server(webDir, pages)
      yield app
    served.use(app =>
      List("/@school", "/%40school", "/termos-%c3%a9", "/termos-%C3%A9/")
        .traverse(get(app, _).map(answer => Jsoup.parse(answer.body).select("p").text))
        .assertEquals(List("Our school", "Our school", "Be kind", "Be kind"))
    )

  test("a CDN may keep a page and its files, and a browser asks again"):
    builtServer.use { app =>
      for
        page <- get(app, "/terms")
        again <- get(
          app,
          "/terms",
          `If-None-Match`.parse(page.header("ETag").get).toOption.get
        )
        font <- get(app, "/assets/font.woff2")
        script = Jsoup.parse(page.body)
        home <- get(app, "/")
        scriptUrl = Jsoup.parse(home.body).select("script[type=module]").attr("src")
        versioned <- get(app, s"/$scriptUrl")
        otherVersion <- get(app, "/assets/home.js?v=older")
        route <- get(app, "/years/7", "Accept" -> "text/html")
      yield
        assertEquals(script.select("p").text, "Be kind")
        List(page, again, font, otherVersion).foreach { answer =>
          assertEquals(answer.header("CDN-Cache-Control"), sharedCaching)
          assertEquals(answer.header("Cache-Control"), Some("no-cache"))
          assertEquals(answer.header("Set-Cookie"), None)
        }
        assertEquals(again.status, Status.NotModified)
        assertEquals(versioned.body, "start()")
        assertEquals(
          versioned.header("Cache-Control"),
          Some("public, max-age=31536000, immutable")
        )
        assertEquals(route.status, Status.Ok)
        assertEquals(route.header("CDN-Cache-Control"), None)
        assert(route.body.contains("app.js"), route.body)
    }

  test("an app whose web directory lacks its static pages does not start"):
    for
      webDir <- webDirectory()
      missing <- settled(webDir)
      _ <- build(webDir, views)
      _ <- IO.blocking {
        val file = WrittenStaticSite.file(webDir, Locale.En)
        val other = WrittenStaticSite("/", Nil, Map.empty)
        WrittenStaticSite.save(other, webDir, Locale.En)
        assert(Files.exists(file))
      }
      other <- settled(webDir)
    yield
      val expected = Some(StaticPagesError.NotBuilt(List("/", "/terms")))
      assertEquals(missing.swap.toOption, expected)
      assertEquals(other.swap.toOption, expected)

  test("endless recursion in a page's description fails that page's document"):
    val recursive = PublicPages(
      landing,
      StaticPage("/terms")(PageInfo(EndlessRecursion.depth(0).toString, "Our terms"))
    )
    for
      webDir <- webDirectory()
      _ <- build(webDir, views)
      pages <- settled(webDir, publicPages = recursive).attempt
    yield assertEquals(pages.left.map(_.toString), Left("java.lang.StackOverflowError"))

  test("in development a page follows its views and says why it cannot open"):
    for
      webDir <- webDirectory()
      current <- IO.ref(Option.empty[PublicPageViews])
      pages <- settled(webDir, Some(current.get)).map(_.toOption.get)
      answers <- server(webDir, pages).use { app =>
        def visit(views: Option[PublicPageViews]): IO[(Answered, String)] =
          current.set(views) *> (get(app, "/terms"), pages.signedInPath).tupled
        List(
          None,
          Some(views),
          Some(Views(recipes, landingView)),
          Some(Views(recipes, landingView, StaticView("/terms")(sys.error("a broken view")))),
          Some(Views(recipes, landingView, StaticView("/terms")(recursiveView)))
        ).traverse(visit)
      }
    yield answers match
      case List(
            (building, early),
            (ready, landing),
            (incomplete, _),
            (broken, _),
            (recursive, _)
          ) =>
        List(building, incomplete, broken, recursive).foreach { answer =>
          assertEquals(answer.status, Status.ServiceUnavailable)
          assertEquals(answer.header("Refresh"), Some("1"))
          assertEquals(answer.header("CDN-Cache-Control"), None)
          assertEquals(answer.header("Content-Type"), Some("text/plain; charset=UTF-8"))
        }
        assertEquals((early, landing), ("/", "/years/2026"))
        assertEquals(ready.status, Status.Ok)
        assert(ready.body.contains("Be kind"), ready.body)
        assert(ready.body.contains(StaticPageReload.ScriptPath), ready.body)
        assert(incomplete.body.contains("StaticPage(/terms) has no view"), incomplete.body)
        assert(broken.body.contains("a broken view"), broken.body)
        assert(recursive.body.contains("StackOverflowError"), recursive.body)
      case other => fail(s"unexpected answers: $other")
