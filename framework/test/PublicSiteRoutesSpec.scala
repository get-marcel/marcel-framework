package marcel.test

import cats.effect.{IO, Resource}
import marcel.appaccess.DeclaredAccess
import marcel.boot.*
import marcel.core.*
import marcel.effects.CommandPortRegistry
import marcel.entity.StoredFileRef
import marcel.policy.*
import marcel.read.TypedDb
import marcel.routes.*
import marcel.runtime.*
import marcel.runtime.publication.{PageHead, ServedIndex}
import marcel.schema.*
import marcel.server.*
import marcel.values.UrlString
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.headers.{Accept, `Content-Type`}
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import org.jsoup.parser.Parser

import java.nio.file.Files as JFiles
import scala.jdk.CollectionConverters.*

class PublicSiteRoutesSpec extends CatsEffectSuite:
  import PublicPagesFixture.*

  private val publicUrl = AppPublicUrl.parse("https://cook.example/apps/book/").get

  private object RecipePolicy extends ReadPolicy[Any]:
    type AuthContext = Unit
    def buildAuthContext(actor: Option[marcel.entity.User])(using db: TypedDb[Any]): Unit = ()
    def rules: ReadRules[Any, Unit] = ReadRules.unsafePartial[Any, Unit](
      ReadRuleEntry.of(
        ReadRule.unsafeOpaque[Any, Unit, Recipe](Invalidation.selfRowOnly, false)((row, _) =>
          row.summary != "secret"
        )
      )
    )

  private def viewerRows(recipes: Recipe*): ViewerRows[Unit] =
    RecipePolicy.viewerRows(
      None,
      TypedDb.detached[Any](rowsOf(recipes*)),
      Map(entityDef.name -> entityDef)
    )

  private def site(declared: PublicPages = pages): PublicSite = PublicSite(declared, publicUrl)

  private def headAt(path: String, recipes: Recipe*): Option[PageHead] =
    site()
      .visit(path)
      .flatMap(site().head(_, viewerRows(recipes*), marcel.i18n.Messages.source))

  test("a head comes only from rows an anonymous visitor may read"):
    assertEquals(
      headAt("/recipes/r1", recipe("r1", "Bread")),
      Some(
        PageHead(
          Some("Bread"),
          Some("Quick"),
          "https://cook.example/apps/book/recipes/r1",
          imageUrl = None
        )
      )
    )
    assertEquals(headAt("/recipes/r1", recipe("r1", "Bread", "secret")), None)
    assertEquals(headAt("/recipes/r1"), None)

  test("every kind of image gets an absolute URL"):
    def imageUrl(image: PageImage): Option[String] =
      val declared = site(PublicPages(DescribedPage("/")(PageInfo("T", "D", Some(image)))))
      declared
        .visit("/")
        .flatMap(declared.head(_, viewerRows(), marcel.i18n.Messages.source))
        .flatMap(_.imageUrl)
    assertEquals(
      List(
        PageImage.Asset("share.png"),
        PageImage.Stored(StoredFileRef.fromKey("covers/a b.png").fold(fail(_), identity)),
        PageImage.External(UrlString("https://cdn.example/x.png"))
      ).map(imageUrl),
      List(
        "https://cook.example/apps/book/assets/share.png",
        "https://cook.example/apps/book/__marcel/files/content/covers/a%20b.png",
        "https://cdn.example/x.png"
      ).map(Some(_))
    )

  private def locations(xml: String): List[String] =
    Jsoup.parse(xml, "", Parser.xmlParser()).select("loc").asScala.map(_.text).toList

  test("the sitemap lists fixed pages and readable rows, never the others"):
    val xml = site().sitemap(
      viewerRows(recipe("r2", "Soup"), recipe("r1", "Bread"), recipe("r3", "Mine", "secret"))
    )
    assert(
      xml.contains("""<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">"""),
      xml
    )
    assertEquals(
      locations(xml),
      List("", "recipes/r1", "recipes/r2", "shown/r1", "shown/r2")
        .map("https://cook.example/apps/book/" + _)
    )

  test("a sitemap past 50,000 URLs becomes an index of parts"):
    val many = site(PublicPages((0 to 50000).map(n => DescribedPage(s"/p$n")(PageInfo("T", "D")))*))
    val rows = viewerRows()
    assertEquals(
      locations(many.sitemap(rows)),
      List(1, 2).map(n => s"https://cook.example/apps/book/sitemap-$n.xml")
    )
    assertEquals(
      List(0, 1, 2, 3).map(many.sitemapPart(_, rows).map(locations(_).size)),
      List(None, Some(50000), Some(1), None)
    )
    assertEquals(site().sitemapPart(1, rows), None)

  test("only a part's exact file name names a part"):
    assertEquals(
      List("sitemap-2.xml", "sitemap-02.xml", "sitemap-x.xml", "sitemap.xml").map(
        PublicSite.PartNumber.unapply
      ),
      List(Some(2), None, None, None)
    )

  private def app(declared: PublicPages): Resource[IO, HttpApp[IO]] =
    for
      logPath <- Resource.eval(IO(JFiles.createTempFile("public-site-spec-", ".db")))
      webDir <- Resource.eval(IO.blocking {
        val webDir = JFiles.createTempDirectory("public-site-spec-web-")
        val _ = JFiles.writeString(
          webDir.resolve("index.html"),
          """<!doctype html><html><head><title>Cookbook</title>
            |<meta name="description" content="App"><meta property="og:image" content="/old.png">
            |</head><body><script src="app.js"></script></body></html>""".stripMargin
        )
        webDir
      })
      runtime <- Runtime.create(
        RuntimeOptions[Unit, Unit, Unit](
          appPublicUrl = publicUrl,
          commandPorts = CommandPortRegistry(()),
          readPolicy = RecipePolicy,
          authContextEncoder = io.circe.Encoder.encodeUnit,
          dbPath = logPath,
          entities = List(entityDef),
          ports = ()
        )
      )
      ws <- Resource.eval(WebSocketBuilder2[IO])
    yield MarcelServer
      .routes(
        runtime,
        SchemaDoc(entities = Nil, commands = Nil, secrets = Nil, crons = Nil),
        RecipePolicy,
        io.circe.Encoder.encodeUnit,
        Map(entityDef.name -> entityDef),
        access = DeclaredAccess.inviteOnly,
        scopeRegistry = ScopeRegistry.empty,
        adminJobsEnabled = false,
        webDir = fs2.io.file.Path.fromNioPath(webDir),
        ws = ws,
        servedIndex = ServedIndex.Source(webDir, publicUrl),
        publicPages = declared,
        appPublicUrl = publicUrl
      )
      .orNotFound

  private def get(app: HttpApp[IO], uri: Uri, accept: Option[String] = None) =
    val request = accept
      .map(raw => Accept.parse(raw).toOption.get)
      .fold(Request[IO](Method.GET, uri))(Request[IO](Method.GET, uri).putHeaders(_))
    app.run(request).flatMap(response => response.bodyText.compile.string.map(response.status -> _))

  private def content(document: Document, selector: String): List[String] =
    document.select(selector).asScala.map(_.attr("content")).toList

  test("a public page answers preview robots with its own head"):
    app(pages).use { app =>
      for
        bare <- get(app, uri"/years/2026?utm=x")
        anything <- get(app, uri"/years/2026", Some("*/*"))
        json <- get(app, uri"/years/2026", Some("application/json"))
        refused <- get(app, uri"/years/2026", Some("text/html;q=0, */*"))
        undeclared <- get(app, uri"/other", Some("*/*"))
      yield
        assertEquals(bare._1, Status.Ok)
        assertEquals(anything._2, bare._2)
        assertEquals(
          List(json, refused, undeclared).map(_._1),
          List.fill(3)(Status.NotFound)
        )
        val document = Jsoup.parse(bare._2)
        assertEquals(document.title, "Year 2026")
        assertEquals(content(document, "meta[name=description]"), List("Recipes of a year"))
        assertEquals(content(document, "meta[property=og:title]"), List("Year 2026"))
        assertEquals(
          content(document, "meta[property=og:description]"),
          List("Recipes of a year")
        )
        val url = "https://cook.example/apps/book/years/2026"
        assertEquals(content(document, "meta[property=og:url]"), List(url))
        assertEquals(document.select("link[rel=canonical]").attr("href"), url)
        assertEquals(content(document, "meta[property=og:image]"), List("/old.png"))
        assertEquals(content(document, s"meta[name=${AppTitle.MetaName}]"), List("Cookbook"))
        assertEquals(content(document, "meta[name=robots]"), Nil)
    }

  test("a public page without its row loads the app and asks not to be listed"):
    app(pages).use { app =>
      get(app, uri"/recipes/gone").map { (status, body) =>
        val document = Jsoup.parse(body)
        assertEquals(status, Status.Ok)
        assertEquals(document.title, "Cookbook")
        assertEquals(content(document, "meta[name=robots]"), List("noindex"))
      }
    }

  test("a page whose data function throws still loads the app"):
    val broken = PublicPages(DescribedPage("/broken")(sys.error("bug")))
    app(broken).use { app =>
      get(app, uri"/broken", Some("text/html")).map { (status, body) =>
        assertEquals((status, Jsoup.parse(body).title), (Status.Ok, "Cookbook"))
      }
    }

  test("robots.txt names the sitemap; an app without public pages serves neither"):
    for
      served <- app(pages).use(app =>
        for
          robots <- get(app, uri"/robots.txt")
          sitemap <- app.run(Request[IO](Method.GET, uri"/sitemap.xml"))
          xml <- sitemap.bodyText.compile.string
          part <- get(app, uri"/sitemap-1.xml")
        yield
          assertEquals(
            robots,
            Status.Ok ->
              "User-agent: *\nAllow: /\n\nSitemap: https://cook.example/apps/book/sitemap.xml\n"
          )
          assertEquals(
            sitemap.headers.get[`Content-Type`].map(_.mediaType),
            Some(MediaType.application.xml)
          )
          assertEquals(locations(xml), List("https://cook.example/apps/book/"))
          assertEquals(part._1, Status.NotFound)
      )
      _ <- app(PublicPages.none).use(app =>
        for
          robots <- get(app, uri"/robots.txt")
          sitemap <- get(app, uri"/sitemap.xml")
          home <- get(app, uri"/")
        yield
          assertEquals(List(robots, sitemap).map(_._1), List.fill(2)(Status.NotFound))
          assertEquals(content(Jsoup.parse(home._2), "meta[property=og:title]"), Nil)
      )
    yield served

  test("a page image replaces every image tag of the index"):
    val index =
      """<head><title>App</title><meta property="og:image" content="/old.png">
        |<meta property="og:image:width" content="10"><meta name="twitter:title" content="Old">
        |<meta property="og:site_name" content="Site"></head>""".stripMargin
    val document = Jsoup.parse(
      PageHead(None, None, "https://a.example/", Some("https://a.example/new.png")).in(index)
    )
    assertEquals(content(document, "meta[property^=og:image]"), List("https://a.example/new.png"))
    assertEquals(content(document, "meta[name=twitter:card]"), List("summary_large_image"))
    assertEquals(content(document, "meta[name=twitter:title]"), Nil)
    assertEquals(content(document, "meta[property=og:site_name]"), List("Site"))
    assertEquals(content(document, "meta[property=og:title]"), List("App"))
    assertEquals(content(document, "meta[property=og:description]"), Nil)
