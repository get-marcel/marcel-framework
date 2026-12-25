package marcel.test

import marcel.effects.CommandPortRegistry
import cats.effect.{IO, Resource}
import cats.syntax.apply.*
import io.circe.Json
import marcel.boot.*
import marcel.policy.*
import marcel.runtime.*
import marcel.runtime.publication.{
  IndexRequirement,
  PublishedIndex,
  PublishedIndexError,
  PublishedIndexPreparer,
  UiRuntime,
  ServedIndex,
  ServedIndexError
}
import marcel.schema.*
import marcel.server.*
import marcel.appaccess.DeclaredAccess
import marcel.i18n.{
  Catalog,
  FrameworkCopy,
  I18nBootstrap,
  I18nCatalogs,
  I18nLoadError,
  Locale,
  Locales
}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.circeEntityDecoder
import org.http4s.headers.{ETag, `If-None-Match`}
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2
import org.jsoup.Jsoup

import java.nio.charset.StandardCharsets
import java.nio.file.{Files as JFiles, Path}
import java.security.MessageDigest
import scala.concurrent.duration.*

class I18nRoutesSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 10.seconds

  private val schema = SchemaDoc(entities = Nil, commands = Nil, secrets = Nil, crons = Nil)

  private def webDirWithIndex(): IO[Path] =
    IO.blocking {
      val webDir = JFiles.createTempDirectory("i18n-routes-spec-web-")
      JFiles.writeString(
        webDir.resolve("index.html"),
        sourceIndex
      )
      JFiles.writeString(webDir.resolve("app.js"), "launch()")
      webDir
    }

  private def writeAppCatalog(webDir: Path, connecting: String): IO[Unit] =
    IO.blocking {
      JFiles.createDirectories(webDir.resolve("i18n"))
      val _ = JFiles.writeString(
        webDir.resolve("i18n").resolve("pt-BR.json"),
        s"""{"locale":"pt-BR","messages":{"Connecting...":"$connecting"},"enums":{}}"""
      )
    }

  private def stand(): Resource[IO, HttpApp[IO]] =
    Resource.eval(webDirWithIndex()).flatMap(stand(_, Locales.frameworkDefault))

  private def stand(webDir: Path, locales: Locales): Resource[IO, HttpApp[IO]] =
    for
      logPath <- Resource.eval(IO(JFiles.createTempFile("i18n-routes-spec-", ".db")))
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = logPath,
        entities = Nil,
        ports = ()
      )
      runtime <- Runtime.create(opts)
      catalogs <- Resource.eval(I18nCatalogs.load(webDir, locales))
      i18n <- Resource.eval(IO.fromEither(catalogs.left.map(e => new RuntimeException(e.render))))
      served <- Resource.eval(
        ServedIndex.settle(
          webDir,
          locales,
          IndexRequirement.PublishedOrSource,
          AppPublicUrl.forScenarios
        )
      )
      servedIndex <- Resource.eval(
        IO.fromEither(served.left.map(e => new RuntimeException(e.toString)))
      )
      ws <- Resource.eval(WebSocketBuilder2[IO])
      app = MarcelServer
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
          i18n = i18n,
          servedIndex = servedIndex
        )
        .orNotFound
    yield app

  test("GET /__marcel/i18n answers the default locale and its catalog"):
    stand().use { app =>
      app.run(Request[IO](Method.GET, uri"/__marcel/i18n")).flatMap { resp =>
        assertEquals(resp.status, Status.Ok)
        resp.as[Json].map { body =>
          assertEquals(body.hcursor.get[String]("locale"), Right("pt-BR"))
          val catalog = body.hcursor.get[Catalog]("catalog").toOption.get
          assertEquals(catalog.locale, Locale.PtBr)
          assertEquals(
            catalog.messages.get(FrameworkCopy.connecting.key),
            Some(marcel.i18n.CatalogEntry.Text("Conectando..."))
          )
        }
      }
    }

  test("GET /__marcel/i18n is revalidated, never cached"):
    stand().use { app =>
      app.run(Request[IO](Method.GET, uri"/__marcel/i18n")).map { resp =>
        assertEquals(resp.headers.get[ETag].isDefined, true)
        assertEquals(
          resp.headers.headers.find(_.name.toString == "Cache-Control").map(_.value),
          Some("no-cache")
        )
      }
    }

  test("a matching If-None-Match gets 304 and no body"):
    stand().use { app =>
      for
        first <- app.run(Request[IO](Method.GET, uri"/__marcel/i18n"))
        tag = first.headers.get[ETag].get.tag
        second <- app.run(
          Request[IO](Method.GET, uri"/__marcel/i18n").putHeaders(`If-None-Match`(tag))
        )
        body <- second.bodyText.compile.string
      yield
        assertEquals(second.status, Status.NotModified)
        assertEquals(body, "")
    }

  test("a stale If-None-Match gets the full body"):
    stand().use { app =>
      app
        .run(
          Request[IO](Method.GET, uri"/__marcel/i18n")
            .putHeaders(`If-None-Match`(EntityTag("stale")))
        )
        .map(resp => assertEquals(resp.status, Status.Ok))
    }

  test("GET /__marcel/i18n/pt-BR.json serves the merged catalog"):
    stand().use { app =>
      app.run(Request[IO](Method.GET, uri"/__marcel/i18n/pt-BR.json")).flatMap { resp =>
        assertEquals(resp.status, Status.Ok)
        resp.as[Catalog].map(catalog => assertEquals(catalog.locale, Locale.PtBr))
      }
    }

  test("GET /__marcel/i18n/en.json serves the empty source catalog"):
    stand().use { app =>
      app
        .run(Request[IO](Method.GET, uri"/__marcel/i18n/en.json"))
        .flatMap(_.as[Catalog])
        .map(catalog => assertEquals(catalog, Catalog.empty(Locale.En)))
    }

  test("an unknown locale tag is a 404"):
    stand().use { app =>
      app
        .run(Request[IO](Method.GET, uri"/__marcel/i18n/fr.json"))
        .map(resp => assertEquals(resp.status, Status.NotFound))
    }

  private val sourceIndex =
    "<!doctype html>\n<html lang=\"en\">\n<body>hi<script src=\"app.js\"></script></body>\n</html>"

  private final case class PageLoad(
      html: String,
      metaLocale: String,
      metaRevision: String,
      appJsUrl: String,
      entityTag: String,
      body: String
  )

  private def pageLoad(app: HttpApp[IO]): IO[PageLoad] =
    for
      html <- app.run(Request[IO](Method.GET, uri"/")).flatMap(_.bodyText.compile.string)
      catalog <- app.run(Request[IO](Method.GET, uri"/__marcel/i18n"))
      body <- catalog.bodyText.compile.string
      index = Jsoup.parse(html)
    yield PageLoad(
      html,
      index.select(s"meta[name=${I18nBootstrap.LocaleMetaName}]").attr("content"),
      index.select(s"meta[name=${I18nBootstrap.RevisionMetaName}]").attr("content"),
      index.select("script[src*=app.js]").attr("src"),
      catalog.headers.get[ETag].get.tag.tag,
      body
    )

  private def sha256Hex(body: String): String =
    MessageDigest
      .getInstance("SHA-256")
      .digest(body.getBytes(StandardCharsets.UTF_8))
      .map(byte => f"${byte & 0xff}%02x")
      .mkString

  private def settlePublished(
      webDir: Path,
      locales: Locales
  ): IO[Either[ServedIndexError, ServedIndex]] =
    ServedIndex.settle(webDir, locales, IndexRequirement.Published, AppPublicUrl.forScenarios)

  private def servedLocales(servedIndex: ServedIndex): Set[Locale] = servedIndex match
    case ServedIndex.Published(pages) => pages.keySet
    case ServedIndex.Source(_, _) => Set.empty

  private def published(webDir: Path): IO[Unit] =
    PublishedIndexPreparer.prepare(webDir).flatMap(result => IO(assertEquals(result, Right(Nil))))

  private def publishedLoad(webDir: Path, locales: Locales): IO[PageLoad] =
    published(webDir) *> stand(webDir, locales).use(pageLoad)

  test("GET / serves the prepared variant with its base, naming the served catalog's revision"):
    for
      webDir <- webDirWithIndex()
      load <- publishedLoad(webDir, Locales.frameworkDefault)
      variant <- IO.blocking(JFiles.readString(PublishedIndex.variant(webDir, Locale.PtBr)))
      source <- IO.blocking(JFiles.readString(webDir.resolve("index.html")))
    yield
      assertEquals(load.html, variant.replace("<head>", """<head><base href="/">"""))
      assertEquals(load.metaLocale, "pt-BR")
      assert(load.html.contains("<html lang=\"pt-BR\">"), load.html)
      assertEquals(load.metaRevision, load.entityTag)
      assertEquals(load.metaRevision, sha256Hex(load.body))
      assertEquals(load.appJsUrl, s"__marcel/app.js?v=${sha256Hex("launch()")}")
      assertEquals(source, sourceIndex)

  test("a published index is read at boot and revalidated by its content hash"):
    for
      webDir <- webDirWithIndex()
      _ <- published(webDir)
      variant <- IO.blocking(JFiles.readString(PublishedIndex.variant(webDir, Locale.PtBr)))
      answers <- stand(webDir, Locales.frameworkDefault).use { app =>
        for
          _ <- IO.blocking(JFiles.writeString(PublishedIndex.variant(webDir, Locale.PtBr), "x"))
          first <- app.run(Request[IO](Method.GET, uri"/"))
          body <- first.bodyText.compile.string
          tag = first.headers.get[ETag].map(_.tag).get
          revalidated <- app.run(Request[IO](Method.GET, uri"/").putHeaders(`If-None-Match`(tag)))
        yield (body, tag.tag, revalidated.status)
      }
    yield
      val (body, tag, revalidatedStatus) = answers
      assertEquals(body, variant.replace("<head>", """<head><base href="/">"""))
      assertEquals(tag, sha256Hex(body))
      assertEquals(revalidatedStatus, Status.NotModified)

  test("a translation change moves the revision while the asset version stays"):
    for
      webDir <- webDirWithIndex()
      _ <- writeAppCatalog(webDir, "Conectando agora")
      before <- publishedLoad(webDir, Locales.frameworkDefault)
      _ <- writeAppCatalog(webDir, "Conectando já")
      after <- publishedLoad(webDir, Locales.frameworkDefault)
    yield
      assertEquals(after.appJsUrl, before.appJsUrl)
      assertNotEquals(after.metaRevision, before.metaRevision)
      assertEquals(before.metaRevision, before.entityTag)
      assertEquals(after.metaRevision, after.entityTag)
      assert(before.body.contains("Conectando agora"), before.body)
      assert(after.body.contains("Conectando já"), after.body)

  test("the app's resolved locale selects its own variant and revision"):
    for
      webDir <- webDirWithIndex()
      ptBr <- publishedLoad(webDir, Locales.frameworkDefault)
      english <- publishedLoad(webDir, Locales.frameworkDefault.shownIn(Locale.En))
    yield
      assertEquals(ptBr.metaLocale, "pt-BR")
      assertEquals(english.metaLocale, "en")
      assert(english.html.contains("<html lang=\"en\">"), english.html)
      assertNotEquals(english.metaRevision, ptBr.metaRevision)
      assertEquals(english.metaRevision, english.entityTag)
      assertEquals(english.metaRevision, sha256Hex(english.body))

  test("a web dir that was never published serves its source index at the served asset paths"):
    for
      webDir <- webDirWithIndex()
      load <- stand(webDir, Locales.frameworkDefault).use(pageLoad)
    yield
      assertEquals(
        load.html,
        "<!doctype html>\n<html lang=\"en\">\n<head><base href=\"/\">" +
          s"<script src=\"${UiRuntime.versionedPath}\" data-marcel-ui-runtime=\"\"></script></head><body>hi" +
          "<script src=\"__marcel/app.js\"></script></body>\n</html>"
      )
      assertEquals(load.metaRevision, "")

  test("a broken catalog skips only its own locale, which a runtime serving it refuses"):
    val withEnglish = Locales.frameworkDefault.shownIn(Locale.En)
    for
      webDir <- webDirWithIndex()
      _ <- IO.blocking {
        JFiles.createDirectories(webDir.resolve("i18n"))
        JFiles.writeString(webDir.resolve("i18n").resolve("en.json"), "{")
      }
      result <- PublishedIndexPreparer.prepare(webDir)
      variants <- IO.blocking(
        Locale.values.toList.filter(locale => JFiles.exists(PublishedIndex.variant(webDir, locale)))
      )
      ptBrOnly <- settlePublished(webDir, Locales.frameworkDefault)
      englishIndex <- settlePublished(webDir, withEnglish)
      englishCatalogs <- I18nCatalogs.load(webDir, withEnglish)
    yield
      assertEquals(
        result.map(_.collect { case I18nLoadError.Malformed(source, _) => source }),
        Right(List(webDir.resolve("i18n").resolve("en.json").toString))
      )
      assertEquals(variants, List(Locale.PtBr))
      assertEquals(ptBrOnly.map(servedLocales), Right(Set(Locale.PtBr)))
      assertEquals(englishIndex, Left(ServedIndexError.MissingVariant(Locale.En)))
      assertEquals(englishCatalogs.swap.toOption, result.toOption.flatMap(_.headOption))

  test("preparing a web dir without an index fails"):
    for
      webDir <- IO.blocking(JFiles.createTempDirectory("i18n-routes-spec-empty-"))
      result <- PublishedIndexPreparer.prepare(webDir)
    yield assertEquals(result, Left(PublishedIndexError.MissingIndex))

  test("a publication missing a variant of a locale the app serves is refused at boot"):
    for
      webDir <- webDirWithIndex()
      _ <- published(webDir)
      _ <- IO.blocking(JFiles.delete(PublishedIndex.variant(webDir, Locale.En)))
      served <- ServedIndex.settle(
        webDir,
        Locales.frameworkDefault.shownIn(Locale.En),
        IndexRequirement.PublishedOrSource,
        AppPublicUrl.forScenarios
      )
    yield assertEquals(served, Left(ServedIndexError.MissingVariant(Locale.En)))

  test("only a dev run may serve a web dir that was never published"):
    for
      webDir <- webDirWithIndex()
      publication <- settlePublished(webDir, Locales.frameworkDefault)
      devRun <- ServedIndex.settle(
        webDir,
        Locales.frameworkDefault,
        IndexRequirement.PublishedOrSource,
        AppPublicUrl.forScenarios
      )
    yield
      assertEquals(publication, Left(ServedIndexError.Unpublished))
      assertEquals(devRun, Right(ServedIndex.Source(webDir, AppPublicUrl.forScenarios)))

  test("an unpublished web dir names the main class that prepares its index"):
    val preparer =
      marcel.runtime.publication.PublishedIndexPreparer.getClass.getName.stripSuffix("$")
    assert(ServedIndexError.Unpublished.toString.contains(s"run $preparer "))

  private def cacheControl(app: HttpApp[IO], uri: Uri): IO[Option[String]] =
    app
      .run(Request[IO](Method.GET, uri))
      .map(_.headers.headers.find(_.name.toString == "Cache-Control").map(_.value))

  test("a shell asset is immutable only under a versioned URL"):
    for
      webDir <- webDirWithIndex()
      caching <- stand(webDir, Locales.frameworkDefault).use(app =>
        (
          cacheControl(app, uri"/__marcel/app.js?v=abc"),
          cacheControl(app, uri"/__marcel/app.js")
        ).tupled
      )
    yield assertEquals(
      caching,
      (Some("public, max-age=31536000, immutable"), Some("no-cache"))
    )

  test("the injected UI runtime is served from the framework with its content revision"):
    stand().use { app =>
      for
        first <- app.run(
          Request[IO](Method.GET, Uri.unsafeFromString("/" + UiRuntime.versionedPath))
        )
        body <- first.bodyText.compile.string
        mismatch <- app.run(
          Request[IO](
            Method.GET,
            Uri.unsafeFromString("/" + UiRuntime.servedPath + "?v=old-digest")
          )
        )
        mismatchBody <- mismatch.bodyText.compile.string
        unversioned <- app.run(
          Request[IO](Method.GET, Uri.unsafeFromString("/" + UiRuntime.servedPath))
        )
        cached <- app.run(
          Request[IO](Method.GET, Uri.unsafeFromString("/" + UiRuntime.versionedPath))
            .putHeaders(`If-None-Match`(first.headers.get[ETag].get.tag))
        )
      yield
        assertEquals(first.status, Status.Ok)
        assertEquals(body, UiRuntime.script.body)
        assertEquals(first.headers.get[ETag].get.tag.tag, sha256Hex(body))
        assertEquals(
          first.headers.headers.find(_.name.toString == "Cache-Control").map(_.value),
          Some("public, max-age=31536000, immutable")
        )
        assertEquals(cached.status, Status.NotModified)
        assertEquals(mismatch.status, Status.Ok)
        assertEquals(mismatchBody, UiRuntime.script.body)
        List(mismatch, unversioned).foreach { response =>
          assertEquals(
            response.headers.headers.find(_.name.toString == "Cache-Control").map(_.value),
            Some("no-cache")
          )
        }
    }
