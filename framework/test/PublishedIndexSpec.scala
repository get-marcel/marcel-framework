package marcel.test

import cats.effect.unsafe.implicits.global
import marcel.runtime.publication.{PublishedIndex, PublishedIndexError, ServedIndex, UiRuntime}
import marcel.server.AppPublicUrl
import marcel.sync.ContentRevision
import marcel.runtime.publication.ShellAsset
import marcel.i18n.{I18nBootstrap, Locale}
import munit.FunSuite
import org.jsoup.Jsoup
import org.jsoup.nodes.Document

import java.nio.file.Files as JFiles
import scala.jdk.CollectionConverters.*

class PublishedIndexSpec extends FunSuite:

  private val revision = ContentRevision.parse("c" * 64).get
  private val bootstrap = I18nBootstrap(Locale.PtBr, revision)
  private val versions = Map(
    ShellAsset.AppJs -> "js1",
    ShellAsset.AppCss -> "css1",
    ShellAsset.BootJs -> "boot1",
    ShellAsset.ThemePresetsCss -> "theme1"
  )

  private def prepared(index: String): String =
    PublishedIndex.prepare(index, bootstrap, versions).fold(error => fail(error.toString), identity)

  private def parsed(index: String): Document = Jsoup.parse(prepared(index))

  private def metaContents(document: Document, name: String): List[String] =
    document.select(s"meta[name=$name]").asScala.map(_.attr("content")).toList

  test("each shell asset links at its served path with its own version; other URLs stay"):
    val document = parsed(
      """<!DOCTYPE html><html lang="en"><head>
        |<link rel="stylesheet" href="app.css"><link rel="stylesheet" href="theme-presets.css">
        |<link rel="icon" href="/assets/favicon.png"></head>
        |<body><script src="app.js"></script><script src="boot.js"></script></body></html>""".stripMargin
    )
    assertEquals(
      document.select("link[href]").asScala.map(_.attr("href")).toList,
      List("__marcel/app.css?v=css1", "__marcel/theme-presets.css?v=theme1", "/assets/favicon.png")
    )
    assertEquals(
      document.select("script[src]").asScala.map(_.attr("src")).toList,
      List(UiRuntime.versionedPath, "__marcel/app.js?v=js1", "__marcel/boot.js?v=boot1")
    )

  test("a shell asset named by any spelling of its root-relative URL links at its served path"):
    val document = parsed(
      """<head><link rel="stylesheet" href="./app.css?v=custom#top">
        |<link rel="stylesheet" href="https://cdn.example/theme-presets.css"></head>
        |<body><script src="/app.js"></script><script src=" ./boot.js?x=1 "></script>
        |<script src="vendor/app.js"></script></body>""".stripMargin
    )
    assertEquals(
      document.select("link[href]").asScala.map(_.attr("href")).toList,
      List("__marcel/app.css?v=css1", "https://cdn.example/theme-presets.css")
    )
    assertEquals(
      document.select("script[src]").asScala.map(_.attr("src")).toList,
      List(
        UiRuntime.versionedPath,
        "__marcel/app.js?v=js1",
        "__marcel/boot.js?v=boot1",
        "vendor/app.js"
      )
    )

  test("a source index links its shell assets at their served paths, unversioned"):
    val webDir = JFiles.createTempDirectory("source-index")
    val _ = JFiles.writeString(
      webDir.resolve("index.html"),
      """<html><head><link rel="stylesheet" href="app.css?v=custom"></head>""" +
        """<body><script src="./app.js"></script></body></html>"""
    )
    val page = ServedIndex
      .Source(webDir, AppPublicUrl.parse("http://shop.localhost:8080/").get)
      .page(Locale.En)
      .unsafeRunSync()
    assertEquals(
      page.map(_.body),
      Some(
        s"""<html><head><base href="/"><script src="${UiRuntime.versionedPath}" data-marcel-ui-runtime=""></script><link rel="stylesheet" href="__marcel/app.css"></head>""" +
          """<body><script src="__marcel/app.js"></script></body></html>"""
      )
    )

  test("a referenced shell asset without a version is refused"):
    assertEquals(
      PublishedIndex.prepare("""<script src="app.js"></script>""", bootstrap, Map.empty),
      Left(PublishedIndexError.MissingAsset(ShellAsset.AppJs))
    )

  test("an index that references no shell asset needs no versions"):
    assertEquals(
      PublishedIndex.prepare("<p>bare</p>", bootstrap, Map.empty),
      Right(
        s"""<html lang="pt-BR"><head><script src="${UiRuntime.versionedPath}" data-marcel-ui-runtime=""></script><meta name="${I18nBootstrap.LocaleMetaName}" content="pt-BR">""" +
          s"""<meta name="${I18nBootstrap.RevisionMetaName}" content="${"c" * 64}"></head>""" +
          "<body><p>bare</p></body></html>"
      )
    )

  test("the html element declares the bootstrap locale whatever the file wrote"):
    assertEquals(
      parsed("""<!DOCTYPE html><html class="dark" lang="en-US"><body></body></html>""")
        .select("html")
        .attr("lang"),
      "pt-BR"
    )
    assertEquals(parsed("<p>bare</p>").select("html").attr("lang"), "pt-BR")

  test("the head names the bootstrap locale and revision exactly once"):
    val document = parsed(
      s"""<!DOCTYPE html><html><head>
         |<meta name="${I18nBootstrap.LocaleMetaName}" content="en">
         |<meta name="${I18nBootstrap.RevisionMetaName}" content="${"d" * 64}">
         |</head><body></body></html>""".stripMargin
    )
    assertEquals(metaContents(document, I18nBootstrap.LocaleMetaName), List("pt-BR"))
    assertEquals(metaContents(document, I18nBootstrap.RevisionMetaName), List("c" * 64))
    assertEquals(
      document.head().select("meta").asScala.map(_.attr("name")).toList,
      List(I18nBootstrap.LocaleMetaName, I18nBootstrap.RevisionMetaName)
    )

  test("a document without a head still gets the metadata in one"):
    val document = parsed("<body><div id=\"root\"></div></body>")
    assertEquals(metaContents(document, I18nBootstrap.LocaleMetaName), List("pt-BR"))
    assertEquals(metaContents(document, I18nBootstrap.RevisionMetaName), List("c" * 64))
    assertEquals(document.select("#root").size, 1)

  test("custom metadata, theme attributes, font links and vendored scripts survive verbatim"):
    val custom = List(
      """<meta name="description" content="Agenda do salão">""",
      """<meta property="og:title" content="Salão">""",
      """<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>""",
      """<link href="https://fonts.googleapis.com/css2?family=Inter:wght@400;600&amp;display=swap" rel="stylesheet">""",
      """<script src="/assets/vendor/chart.umd.min.js"></script>""",
      """<body class="min-h-screen bg-background" data-theme="sunset">"""
    )
    val html = prepared(
      s"""<!DOCTYPE html>
         |<html lang="en" class="dark" data-theme="sunset">
         |<head>
         |  ${custom(0)}
         |  ${custom(1)}
         |  ${custom(2)}
         |  ${custom(3)}
         |</head>
         |${custom(5)}
         |  ${custom(4)}
         |  <script src="app.js"></script>
         |</body>
         |</html>""".stripMargin
    )
    custom.foreach(fragment => assert(html.contains(fragment), s"$fragment missing from\n$html"))
    assert(html.contains("""<html lang="pt-BR" class="dark" data-theme="sunset">"""), html)

  test("the doctype survives, so the page keeps standards mode"):
    assert(
      prepared("<!DOCTYPE html><html><body></body></html>").toLowerCase.startsWith(
        "<!doctype html>"
      )
    )

  test("the base names the app's path ahead of every other head element, replacing any base"):
    val based = PublishedIndex.withBase(
      """<!DOCTYPE html><html><head><meta charset="utf-8"><base href="/old/">""" +
        """<link rel="stylesheet" href="app.css"></head><body></body></html>""",
      AppPublicUrl.parse("http://marcel.localhost:8081/apps/shop/").get
    )
    assertEquals(
      based,
      """<!doctype html><html><head><base href="/apps/shop/"><meta charset="utf-8">""" +
        """<link rel="stylesheet" href="app.css"></head><body></body></html>"""
    )

  test("publication loads a blocking runtime before deferred app scripts"):
    val original = """<script src="app.js" defer></script><script src="boot.js" defer></script>"""
    val document = parsed(original)
    val scripts = document.select("script[src]").asScala.toList
    assertEquals(scripts.head.attr("src"), UiRuntime.versionedPath)
    assertEquals(scripts.head.hasAttr("defer"), false)
    assertEquals(scripts(1).hasAttr("defer"), true)
    assertEquals(scripts(2).attr("src"), "__marcel/boot.js?v=boot1")

  test("re-preparing a served index injects the UI runtime once"):
    val once = prepared("""<script src="app.js" defer></script>""")
    val twice = Jsoup.parse(prepared(once))
    assertEquals(twice.select("script[data-marcel-ui-runtime]").size(), 1)
    assertEquals(twice.select("script[src]").get(0).attr("src"), UiRuntime.versionedPath)

  test("runtime precedes loaders and already-served script URL spellings"):
    List("__marcel/app.js", "./__marcel/app.js?v=old", "/__marcel/app.js").foreach { source =>
      val document = parsed(
        s"""<head><script src="loader.js"></script></head><body><script src="$source"></script></body>"""
      )
      val scripts = document.select("script[src]").asScala.toList
      assertEquals(scripts.map(_.attr("src")), List(UiRuntime.versionedPath, "loader.js", source))
    }
