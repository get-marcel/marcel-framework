package marcel.test

import cats.effect.{IO, Resource}
import cats.syntax.traverse.*
import marcel.boot.*
import marcel.policy.*
import marcel.runtime.*
import marcel.runtime.publication.ServedIndex
import marcel.schema.*
import marcel.server.*
import marcel.appaccess.DeclaredAccess
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.headers.{Accept, ETag, `Content-Type`, `If-None-Match`}
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2
import org.jsoup.Jsoup

import java.nio.charset.StandardCharsets
import java.nio.file.Files as JFiles
import java.security.MessageDigest
import java.util.HexFormat
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class PageNavigationRoutesSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 10.seconds

  private val schema = SchemaDoc(entities = Nil, commands = Nil, secrets = Nil, crons = Nil)

  private val html = Accept(MediaRange.parse("text/html").toOption.get)
  private val browserNavigation = Accept
    .parse(
      "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8"
    )
    .toOption
    .get

  private def stand(publicUrl: String): Resource[IO, HttpApp[IO]] =
    for
      logPath <- Resource.eval(IO(JFiles.createTempFile("page-navigation-spec-", ".db")))
      webDir <- Resource.eval(IO.blocking {
        val webDir = JFiles.createTempDirectory("page-navigation-spec-web-")
        val _ = JFiles.writeString(
          webDir.resolve("index.html"),
          """<!doctype html><html><head><link rel="stylesheet" href="app.css"></head>""" +
            """<body><script src="app.js"></script></body></html>"""
        )
        val _ = JFiles.writeString(webDir.resolve("app.js"), "launch()")
        webDir
      })
      appPublicUrl = AppPublicUrl.parse(publicUrl).get
      runtime <- Runtime.create(
        RuntimeOptions[Unit, Unit, Unit](
          appPublicUrl = appPublicUrl,
          commandPorts = CommandPortRegistry(()),
          readPolicy = ReadPolicy.denyAll,
          authContextEncoder = io.circe.Encoder.encodeUnit,
          dbPath = logPath,
          entities = Nil,
          ports = ()
        )
      )
      ws <- Resource.eval(WebSocketBuilder2[IO])
    yield MarcelServer
      .routes(
        runtime,
        schema,
        ReadPolicy.denyAll,
        io.circe.Encoder.encodeUnit,
        Map.empty,
        access = DeclaredAccess.inviteOnly,
        scopeRegistry = ScopeRegistry.empty,
        adminJobsEnabled = false,
        webDir = fs2.io.file.Path.fromNioPath(webDir),
        ws = ws,
        servedIndex = ServedIndex.Source(webDir, appPublicUrl)
      )
      .orNotFound

  private final case class Answer(status: Status, contentType: Option[String], body: String)

  private def answer(app: HttpApp[IO], request: Request[IO]): IO[Answer] =
    app
      .run(request)
      .flatMap(response =>
        response.bodyText.compile.string.map(
          Answer(response.status, response.headers.get[`Content-Type`].map(_.value), _)
        )
      )

  private def sha256Hex(text: String): String =
    HexFormat
      .of()
      .formatHex(MessageDigest.getInstance("SHA-256").digest(text.getBytes(StandardCharsets.UTF_8)))

  private def baseHrefs(page: String): List[String] =
    Jsoup.parse(page).select("base").asScala.map(_.attr("href")).toList

  test("a page navigation no route answers loads the index, based at the app's path"):
    stand("https://shop.getmarcel.app").use { app =>
      for
        page <- app.run(Request[IO](Method.GET, uri"/orders/123?session_id=x").putHeaders(html))
        body <- page.bodyText.compile.string
      yield
        assertEquals(page.status, Status.Ok)
        assertEquals(
          page.headers.get[`Content-Type`].map(_.value),
          Some("text/html; charset=UTF-8")
        )
        assertEquals(
          page.headers.headers.find(_.name.toString == "Cache-Control").map(_.value),
          Some("no-cache")
        )
        val head = Jsoup.parse(body).head()
        assertEquals(head.child(0).outerHtml(), """<base href="/">""")
        assertEquals(head.select("link").attr("href"), "__marcel/app.css")
    }

  test("an app served under a path prefix bases its index there, on every page URL"):
    stand("http://marcel.localhost:8081/apps/shop/").use { app =>
      for
        home <- answer(app, Request[IO](Method.GET, uri"/").putHeaders(browserNavigation))
        deep <- answer(app, Request[IO](Method.GET, uri"/orders/123").putHeaders(browserNavigation))
      yield
        assertEquals(baseHrefs(home.body), List("/apps/shop/"))
        assertEquals(baseHrefs(deep.body), List("/apps/shop/"))
        assertEquals(deep.body, home.body)
    }

  test("a page navigation revalidates the index by its content hash"):
    stand("https://shop.getmarcel.app/").use { app =>
      val navigation = Request[IO](Method.GET, uri"/orders/123").putHeaders(html)
      for
        first <- app.run(navigation)
        body <- first.bodyText.compile.string
        tag = first.headers.get[ETag].map(_.tag).get
        revalidated <- answer(app, navigation.putHeaders(`If-None-Match`(tag)))
        stale <- answer(app, navigation.putHeaders(`If-None-Match`(EntityTag("stale"))))
      yield
        assertEquals(tag.tag, sha256Hex(body))
        assertEquals((revalidated.status, revalidated.body), (Status.NotModified, ""))
        assertEquals((stale.status, stale.body), (Status.Ok, body))
    }

  test("a request that is not a page navigation keeps the plain 404"):
    stand("https://shop.getmarcel.app/").use { app =>
      for
        bare <- answer(app, Request[IO](Method.GET, uri"/orders/123"))
        json <- answer(
          app,
          Request[IO](Method.GET, uri"/orders/123").putHeaders(Accept(MediaType.application.json))
        )
        anything <- answer(
          app,
          Request[IO](Method.GET, uri"/orders/123").putHeaders(Accept(MediaRange.`*/*`))
        )
        refused <- answer(
          app,
          Request[IO](Method.GET, uri"/orders/123")
            .putHeaders(Accept.parse("text/html;q=0").toOption.get)
        )
        post <- answer(app, Request[IO](Method.POST, uri"/orders/123").putHeaders(html))
      yield
        val plainNotFound = Answer(Status.NotFound, Some("text/plain; charset=UTF-8"), "Not found")
        assertEquals(List(bare, json, anything, refused, post), List.fill(5)(plainNotFound))
    }

  test("a page navigation to an unanswered server path keeps the plain 404"):
    stand("https://shop.getmarcel.app/").use { app =>
      List(
        uri"/webhooks/stripe",
        uri"/auth/unknown",
        uri"/__marcel/unknown",
        uri"/%5F_marcel/unknown"
      )
        .traverse(uri => answer(app, Request[IO](Method.GET, uri).putHeaders(browserNavigation)))
        .map(answers =>
          assertEquals(
            answers,
            List.fill(4)(Answer(Status.NotFound, Some("text/plain; charset=UTF-8"), "Not found"))
          )
        )
    }

  test("a route that answers a page navigation keeps its own answer"):
    stand("https://shop.getmarcel.app/").use { app =>
      for
        script <- answer(
          app,
          Request[IO](Method.GET, uri"/__marcel/app.js").putHeaders(browserNavigation)
        )
        missingCatalog <- answer(
          app,
          Request[IO](Method.GET, uri"/__marcel/i18n/fr.json").putHeaders(browserNavigation)
        )
        missingAsset <- answer(
          app,
          Request[IO](Method.GET, uri"/assets/missing.png").putHeaders(browserNavigation)
        )
      yield
        assertEquals(script.body, "launch()")
        assertEquals((missingCatalog.status, missingCatalog.body), (Status.NotFound, ""))
        assertEquals((missingAsset.status, missingAsset.body), (Status.NotFound, ""))
    }
