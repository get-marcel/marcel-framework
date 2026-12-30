package marcel.test

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import io.circe.{Encoder, Json}
import io.circe.syntax.*
import marcel.appaccess.DeclaredAccess
import marcel.auth.{AuthConfig, AuthMiddleware, JwtCodec}
import marcel.boot.*
import marcel.core.*
import marcel.effects.CommandPortRegistry
import marcel.entity.{StoredFileRef, User}
import marcel.handlers.PublicLiveQueryHandler
import marcel.i18n.Messages
import marcel.policy.*
import marcel.read.{LiveQueryKey, TypedDb}
import marcel.routes.*
import marcel.runtime.*
import marcel.runtime.publication.{PageHead, ServedIndex}
import marcel.runtime.store.EventStore
import marcel.schema.*
import marcel.server.*
import marcel.sync.SyncBootstrapRequest
import marcel.values.{Email, UrlString}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.circeEntityEncoder
import org.http4s.headers.{Accept, `Content-Type`}
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import org.jsoup.parser.Parser

import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.file.Files as JFiles
import java.time.Instant
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class PublicSiteRoutesSpec extends CatsEffectSuite:
  import PublicPagesFixture.*

  private val publicUrl = AppPublicUrl.parse("https://cook.example/apps/book/").get

  private val isOfferOver = AtomicBoolean(false)

  private object RecipePolicy extends ReadPolicy[Any]:
    type AuthContext = Boolean
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Boolean = actor.isDefined
    def rules: ReadRules[Any, Boolean] = ReadRules.unsafePartial[Any, Boolean](
      ReadRuleEntry.of(
        ReadRule.unsafeOpaque[Any, Boolean, Recipe](Invalidation.selfRowOnly, true)((row, access) =>
          if row.summary == "broken rule" then sys.error("bug")
          else if row.summary == "timed" then !isOfferOver.get
          else row.summary != "secret" || access.authContext
        )
      )
    )

  private object PopularHandler extends PublicLiveQueryHandler(RecipeViews.Popular):
    val runs = AtomicInteger()
    def run(args: RecipeViews.NoArgs)(using db: TypedDb[Any]): List[String] =
      val _ = runs.incrementAndGet()
      val names = db.rawDb.getOrElse(entityDef.name, Map.empty).values.flatMap(_("name").asString)
      if names.exists(_ == "broken") then sys.error("a query that breaks") else names.toList.sorted

  private def viewerRows(recipes: Recipe*): ViewerRows[Boolean] =
    RecipePolicy.viewerRows(
      None,
      TypedDb.detached[Any](rowsOf(recipes*)),
      Map(entityDef.name -> entityDef)
    )

  private def site(declared: PublicPages = pages): PublicSite =
    PublicSite.of(declared, publicUrl).get

  private def pageAt(site: PublicSite, path: String, recipes: Recipe*): Document =
    val index = "<head><title>Cookbook</title></head>"
    Jsoup.parse(
      site.pageAt(path).get.writeInto(index, viewerRows(recipes*).row(_), Messages.source)
    )

  test("a head comes only from rows an anonymous visitor may read"):
    val readable = pageAt(site(), "/recipes/r1", recipe("r1", "Bread"))
    assertEquals(readable.title, "Bread")
    assertEquals(content(readable, "meta[name=description]"), List("Quick"))
    assertEquals(
      content(readable, "meta[property=og:url]"),
      List("https://cook.example/apps/book/recipes/r1")
    )
    assertEquals(content(readable, "meta[property=og:image], meta[name=robots]"), Nil)
    List(
      pageAt(site(), "/recipes/r1", recipe("r1", "Bread", "secret")),
      pageAt(site(), "/recipes/r1")
    ).foreach { unlisted =>
      assertEquals(unlisted.title, "Cookbook")
      assertEquals(content(unlisted, "meta[name=robots]"), List("noindex"))
      assertEquals(content(unlisted, "meta[name=description]"), Nil)
    }

  test("every kind of image gets an absolute URL"):
    def imageUrls(image: PageImage): List[String] =
      val declared = site(PublicPages(DescribedPage("/")(PageInfo("T", "D", Some(image)))))
      content(pageAt(declared, "/"), "meta[property=og:image]")
    assertEquals(
      List(
        PageImage.Asset("share.png"),
        PageImage.Asset("/previews/my photo.png"),
        PageImage.Stored(StoredFileRef.fromKey("covers/a b.png").fold(fail(_), identity)),
        PageImage.External(UrlString("https://cdn.example/x.png"))
      ).flatMap(imageUrls),
      List(
        "https://cook.example/apps/book/assets/share.png",
        "https://cook.example/apps/book/assets/previews/my%20photo.png",
        "https://cook.example/apps/book/__marcel/files/content/covers/a%20b.png",
        "https://cdn.example/x.png"
      )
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
    val many = site(
      PublicPages(DescribedPage(Paths.recipe)(recipe => PageInfo(recipe.name, recipe.summary)))
    )
    val rows = viewerRows((0 to 50000).map(n => recipe(s"r$n", "Bread"))*)
    assertEquals(
      locations(many.sitemap(rows)),
      List(1, 2).map(n => s"https://cook.example/apps/book/sitemap-$n.xml")
    )
    assertEquals(
      List(0, 1, 2, 3).map(many.sitemapPart(_, rows).map(locations(_).size)),
      List(None, Some(50000), Some(1), None)
    )
    assertEquals(site().sitemapPart(1, viewerRows()), None)

  test("only a part's exact file name names a part"):
    assertEquals(
      List("sitemap-2.xml", "sitemap-02.xml", "sitemap-x.xml", "sitemap.xml").map(
        PublicSite.PartNumber.unapply
      ),
      List(Some(2), None, None, None)
    )

  private val secret = Array.fill[Byte](64)(7)
  private val cook = User(
    RefTo("01970000-0000-7000-8000-000000000001"),
    Instant.EPOCH,
    Instant.EPOCH,
    Email.unsafe("cook@example.com"),
    true,
    PermissionScopes.empty
  )
  private def created(recipe: Recipe): Event =
    Event.EntityCreated(
      EventEnvelope(EventId(recipe.id.value), Instant.EPOCH, TxnId("seed")),
      entityDef.name,
      recipe.id.toRef,
      recipe.asJson.asObject.get.toMap,
      Version(1)
    )

  private def app(declared: PublicPages, recipes: Recipe*): Resource[IO, HttpApp[IO]] =
    appWith(None, declared, recipes*)

  private def appWith(
      views: Option[IO[PublicPageViews]],
      declared: PublicPages,
      recipes: Recipe*
  ): Resource[IO, HttpApp[IO]] =
    limitedApp(
      ServerPages.Limits(answer = 30.seconds, rowsAge = 1.second),
      views,
      declared,
      recipes*
    )

  private def limitedApp(
      limits: ServerPages.Limits,
      views: Option[IO[PublicPageViews]],
      declared: PublicPages,
      recipes: Recipe*
  ): Resource[IO, HttpApp[IO]] =
    for
      logPath <- Resource.eval(IO(JFiles.createTempFile("public-site-spec-", ".db")))
      authConfig = AuthConfig(secret = secret)
      _ <- Resource.eval(
        EventStore
          .open(logPath)
          .use(_.append(AppAccessFixtures.memberEvents(cook) ++ recipes.map(created)).void)
      )
      webDir <- Resource.eval(IO.blocking {
        val webDir = JFiles.createTempDirectory("public-site-spec-web-")
        val _ = JFiles.writeString(
          webDir.resolve("index.html"),
          """<!doctype html><html><head><title>Cookbook</title>
            |<meta name="description" content="App"><meta property="og:image" content="/old.png">
            |</head><body><div id="root"></div><script src="app.js"></script></body></html>""".stripMargin
        )
        webDir
      })
      runtime <- Runtime.create(
        RuntimeOptions[Boolean, Unit, Unit](
          appPublicUrl = publicUrl,
          commandPorts = CommandPortRegistry(()),
          readPolicy = RecipePolicy,
          authContextEncoder = Encoder.encodeBoolean,
          authConfig = authConfig,
          dbPath = logPath,
          entities = List(entityDef),
          liveQueries = List(PopularHandler),
          ports = ()
        )
      )
      ws <- Resource.eval(WebSocketBuilder2[IO])
      serverPages <- views.traverse(load =>
        ServerPages.of(
          None,
          load.map(Some(_)),
          ServerPages.AnonymousReads(
            runtime.publishedState,
            state => RecipePolicy.viewerRows(None, state.db, Map(entityDef.name -> entityDef)),
            runtime.admitLiveQuery
          ),
          limits
        )
      )
    yield AuthMiddleware(authConfig, runtime.currentDb)(
      MarcelServer.routes(
        runtime,
        SchemaDoc(entities = Nil, commands = Nil, secrets = Nil, crons = Nil),
        RecipePolicy,
        Encoder.encodeBoolean,
        Map(entityDef.name -> entityDef),
        access = DeclaredAccess.inviteOnly,
        scopeRegistry = ScopeRegistry.empty,
        adminJobsEnabled = false,
        webDir = fs2.io.file.Path.fromNioPath(webDir),
        ws = ws,
        servedIndex = ServedIndex.Source(webDir, publicUrl),
        publicSite = PublicSite.of(declared, publicUrl),
        serverPages = serverPages
      )
    ).orNotFound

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

  test("endless recursion in a page address fails its requests, and the next one works"):
    val recursiveArg = new UrlArg[RefTo[Recipe]]:
      def parse(segment: String): Option[RefTo[Recipe]] = Some(RefTo(show(RefTo(segment))))
      def show(ref: RefTo[Recipe]): String = EndlessRecursion.depth(0).toString
    val declared = PublicPages(
      DescribedPage(Paths.home)(PageInfo("Home", "")),
      DescribedPage("/broken" / arg[RefTo[Recipe]](using recursiveArg))(recipe =>
        PageInfo(recipe.name, "")
      )
    )
    app(declared, recipe("01980000-0000-7000-8000-000000000001", "Bread")).use { app =>
      for
        failures <- List(uri"/broken/r1", uri"/sitemap.xml", uri"/sitemap-1.xml")
          .traverse(get(app, _).attempt)
        home <- get(app, uri"/", Some("text/html"))
      yield
        assertEquals(
          failures.map(_.left.map(_.toString)),
          List.fill(3)(Left("java.lang.StackOverflowError"))
        )
        assertEquals(Jsoup.parse(home._2).title, "Home")
    }

  test("pages and sitemap show a signed-in reader only what an anonymous visitor may read"):
    val open = recipe("01980000-0000-7000-8000-000000000001", "Bread")
    val hidden = recipe("01980000-0000-7000-8000-000000000002", "Mine", "secret")
    def asCook(request: Request[IO]): Request[IO] =
      val token = JwtCodec.sign(secret, cook.id, Instant.now(), 1.hour)
      request.addCookie(AuthMiddleware.SessionCookieName, token)
    app(pages, open, hidden).use { app =>
      def body(request: Request[IO]): IO[String] =
        app.run(request).flatMap(_.bodyText.compile.string)
      def page(path: String): Request[IO] = Request(Method.GET, Uri.unsafeFromString(path))
      val rows = Request[IO](Method.POST, uri"/__marcel/db?sync=2")
        .withEntity(SyncBootstrapRequest(Set.empty, None, Set.empty).asJson)
      for
        readable <- List(rows, asCook(rows)).traverse(body)
        titles <- List(open, hidden)
          .map(row => page(s"/recipes/${row.id.value}"))
          .flatMap(request => List(request, asCook(request)))
          .traverse(body(_).map(html => Jsoup.parse(html).title))
        sitemaps <- List(page("/sitemap.xml"), asCook(page("/sitemap.xml"))).traverse(body)
      yield
        assertEquals(readable.map(_.contains(hidden.name)), List(false, true))
        assertEquals(titles, List("Bread", "Bread", "Cookbook", "Cookbook"))
        assertEquals(
          sitemaps.map(locations),
          List.fill(2)(
            List("", s"recipes/${open.id.value}", s"shown/${open.id.value}")
              .map("https://cook.example/apps/book/" + _)
          )
        )
    }

  test("an undescribed sibling of a described page answers as if it were not declared"):
    val declared = PublicPages(
      UndescribedPage("/recipes/new"),
      DescribedPage(Paths.recipe)(recipe => PageInfo(recipe.name, recipe.summary))
    )
    app(declared).use { app =>
      for
        robot <- get(app, uri"/recipes/new", Some("*/*"))
        browser <- get(app, uri"/recipes/new", Some("text/html"))
        plain <- get(app, uri"/other", Some("text/html"))
      yield
        assertEquals(robot._1, Status.NotFound)
        assertEquals(browser, plain)
        assertEquals(browser._1, Status.Ok)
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

  test("a page whose row the read policy cannot check still loads the app"):
    val unchecked = recipe("01980000-0000-7000-8000-000000000001", "Bread", "broken rule")
    app(pages, unchecked).use { app =>
      get(app, Uri.unsafeFromString(s"/recipes/${unchecked.id.value}"), Some("text/html")).map {
        (status, body) =>
          assertEquals((status, Jsoup.parse(body).title), (Status.Ok, "Cookbook"))
      }
    }

  private def rootAt(app: HttpApp[IO], path: String): IO[String] =
    get(app, Uri.unsafeFromString(path), Some("text/html")).map { (status, body) =>
      assertEquals(status, Status.Ok)
      Jsoup.parse(body).select("body > div#root").text
    }

  test("a described page arrives with its content, from rows an anonymous visitor may read"):
    val open = recipe("01980000-0000-7000-8000-000000000001", "Bread")
    val hidden = recipe("01980000-0000-7000-8000-000000000002", "Mine", "secret")
    appWith(Some(IO.pure(RecipeViews)), pages, open, hidden).use { app =>
      List(s"/shown/${open.id.value}", s"/shown/${hidden.id.value}", "/years/2026", "/other")
        .traverse(rootAt(app, _))
        .assertEquals(List("Bread", "", "Year 2026", ""))
    }

  test("a page's live query answers from every row, and its failure costs only the page"):
    val open = recipe("01980000-0000-7000-8000-000000000001", "Bread")
    val hidden = recipe("01980000-0000-7000-8000-000000000002", "Mine", "secret")
    def popular(recipes: Recipe*): IO[String] =
      appWith(Some(IO.pure(RecipeViews)), pages, recipes*).use(rootAt(_, "/years/0"))
    for
      written <- popular(open, hidden)
      printed <- printedDuring(popular(open.copy(name = "broken")).assertEquals(""))
    yield
      assertEquals(written, "Bread, Mine")
      assert(printed.contains("live query Popular failed"), printed)
      assert(printed.contains("a query that breaks"), printed)

  test("visits share a query's result while nothing changes, also after the rows age"):
    val limits = ServerPages.Limits(answer = 30.seconds, rowsAge = Duration.Zero)
    val bread = recipe("01980000-0000-7000-8000-000000000001", "Bread")
    limitedApp(limits, Some(IO.pure(RecipeViews)), pages, bread).use { app =>
      for
        before <- IO(PopularHandler.runs.get)
        shown <- rootAt(app, "/years/0").replicateA(3)
        after <- IO(PopularHandler.runs.get)
      yield assertEquals((shown, after - before), (List.fill(3)("Bread"), 1))
    }

  test("a page the server cannot write still loads the app"):
    val unloadable = IO.raiseError[PublicPageViews](RuntimeException("no views"))
    for
      thrown <- appWith(Some(IO.pure(RecipeViews)), pages).use(app =>
        List("/years/0", "/years/1", "/years/2", "/years/3").traverse(rootAt(app, _))
      )
      unloaded <- appWith(Some(unloadable), pages).use(rootAt(_, "/years/3"))
    yield assertEquals((thrown, unloaded), (List("", "", "", "Year 3"), ""))

  private final class ViewsVersion(isBroken: Boolean) extends PublicPageViews:
    export RecipeViews.staticSite
    def html(
        path: String,
        rows: SettledRows[?],
        resultOf: LiveQueryKey => Option[Json],
        messages: Messages
    ): Option[String] =
      if isBroken then sys.error("a view that breaks twice")
      else RecipeViews.html(path, rows, resultOf, messages)

  private def printedDuring[A](action: IO[A]): IO[String] =
    IO(System.out).flatMap { terminal =>
      val printed = ByteArrayOutputStream()
      IO(System.setOut(PrintStream(printed, true)))
        .bracket(_ => action)(_ =>
          IO {
            System.setOut(terminal)
            terminal.print(printed)
          }
        ) *> IO(printed.toString)
    }

  test("a page's failure is logged once for each version of the views"):
    for
      latest <- IO.ref[PublicPageViews](ViewsVersion(isBroken = true))
      printed <- printedDuring(appWith(Some(latest.get), pages).use { app =>
        val visits = rootAt(app, "/years/2026").replicateA(2)
        for
          broken <- visits
          _ <- latest.set(ViewsVersion(isBroken = false))
          repaired <- visits
          _ <- latest.set(ViewsVersion(isBroken = true))
          brokenAgain <- visits
        yield assertEquals(
          (broken, repaired, brokenAgain),
          (List("", ""), List("Year 2026", "Year 2026"), List("", ""))
        )
      })
    yield assertEquals(
      printed.linesIterator.count(_.contains("a view that breaks twice")),
      2,
      printed
    )

  test("a row that a rule fails on costs only the pages that read it"):
    val broken = recipe("01980000-0000-7000-8000-000000000001", "Bread", "broken rule")
    val open = recipe("01980000-0000-7000-8000-000000000002", "Soup")
    appWith(Some(IO.pure(RecipeViews)), pages, broken, open).use { app =>
      List("/years/2026", s"/shown/${open.id.value}", s"/shown/${broken.id.value}")
        .traverse(rootAt(app, _))
        .assertEquals(List("Year 2026", "Soup", ""))
    }

  test("settled rows keep the answers of an entity's first read"):
    isOfferOver.set(false)
    val rows = viewerRows(recipe("r1", "Bread", "timed"), recipe("r2", "Mine", "secret"))
    val settled = rows.settled
    val first = settled.readable(entityDef.name)
    isOfferOver.set(true)
    assertEquals(rows.of(entityDef.name).keySet, Set.empty)
    assertEquals(first.keySet.map(_.value), Set("r1"))
    assert(settled.readable(entityDef.name) eq first)
    val keys = List("r1", "r2").map(id => RowKey(entityDef.name, Ref(id)))
    assertEquals(keys.map(settled.row(_).isDefined), List(true, false))
    assertEquals(settled.readable.toList, List(entityDef.name -> first))
    assertEquals(settled.readable.removed(entityDef.name), Map.empty)
    assertEquals(settled.readable.updated(entityDef.name, Map.empty)(entityDef.name), Map.empty)

  test("a row that time takes from anonymous visitors leaves the head and the content at once"):
    val offer = recipe("01980000-0000-7000-8000-000000000001", "Bread", "timed")
    def shown(rowsAge: FiniteDuration): IO[List[(String, List[String], String)]] =
      limitedApp(
        ServerPages.Limits(answer = 30.seconds, rowsAge),
        Some(IO.pure(RecipeViews)),
        pages,
        offer
      ).use { app =>
        List(false, true).traverse(isOver =>
          IO(isOfferOver.set(isOver)) *>
            get(app, Uri.unsafeFromString(s"/shown/${offer.id.value}"), Some("text/html")).map {
              (_, body) =>
                val document = Jsoup.parse(body)
                (
                  document.title,
                  content(document, "meta[name=robots]"),
                  document.select("div#root").text
                )
            }
        )
      }
    val open = ("Shown Bread", Nil, "Bread")
    val over = ("Cookbook", List("noindex"), "")
    for
      aged <- shown(rowsAge = Duration.Zero)
      held <- shown(rowsAge = 1.hour)
    yield assertEquals((aged, held), (List(open, over), List(open, open)))

  test("a view that does not end costs no visitor the page, and pages return when it does"):
    val end = CountDownLatch(1)
    val started = AtomicInteger()
    val views = new PublicPageViews:
      export RecipeViews.staticSite
      def html(
          path: String,
          rows: SettledRows[?],
          resultOf: LiveQueryKey => Option[Json],
          messages: Messages
      ): Option[String] =
        if path == "/years/1" then
          val _ = started.incrementAndGet()
          end.await()
        RecipeViews.html(path, rows, resultOf, messages)
    limitedApp(
      ServerPages.Limits(answer = 1.second, rowsAge = 1.second),
      Some(IO.pure(views)),
      pages
    ).use { app =>
      def afterwards(attempts: Int): IO[String] =
        rootAt(app, "/years/3").flatMap(root =>
          if root.nonEmpty || attempts == 0 then IO.pure(root)
          else IO.sleep(100.millis) *> afterwards(attempts - 1)
        )
      for
        stuck <- List.fill(ServerPages.MaxRenders * 4)("/years/1").parTraverse(rootAt(app, _))
        during <- rootAt(app, "/years/3").timed
        running <- IO(started.get)
        _ <- IO(end.countDown())
        after <- afterwards(attempts = 100)
      yield
        assertEquals((stuck.toSet, during._2, after), (Set(""), "", "Year 3"))
        assertEquals(running, ServerPages.MaxRenders)
        assert(during._1 < 2.seconds, during._1)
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
      PageHead(None, None, "https://a.example/", Some("https://a.example/new.png"))
        .writeInto(index)
    )
    assertEquals(content(document, "meta[property^=og:image]"), List("https://a.example/new.png"))
    assertEquals(content(document, "meta[name=twitter:card]"), List("summary_large_image"))
    assertEquals(content(document, "meta[name=twitter:title]"), Nil)
    assertEquals(content(document, "meta[property=og:site_name]"), List("Site"))
    assertEquals(content(document, "meta[property=og:title]"), List("App"))
    assertEquals(content(document, "meta[property=og:description]"), Nil)
