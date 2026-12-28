package marcel.runtime.publication

import marcel.runtime.*

import marcel.server.*

import cats.data.EitherT
import cats.effect.{ExitCode, IO, IOApp}
import cats.syntax.all.*
import marcel.i18n.{
  CopyCatalog,
  I18nBootstrap,
  I18nCatalogs,
  I18nLoadError,
  Locale,
  Locales,
  Messages
}
import marcel.routes.PublicPages
import org.jsoup.Jsoup
import org.jsoup.nodes.{DataNode, Document, Element}

import java.net.URI
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import java.util.HexFormat
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** The `index.html` variants a publication serves, prepared once from a copy of the app's editable
  * one. The runtime serves them with only its `<base href>` added.
  */
object PublishedIndex:

  private val UiRuntimeMark = "data-marcel-ui-runtime"

  private val UrlAttributes = List("src", "href")

  val VariantDirectory = "index"

  def variant(webDir: Path, locale: Locale): Path =
    webDir.resolve(VariantDirectory).resolve(s"${locale.tag}.html")

  /** `index` with every URL that names a [[ShellAsset]] from the app's root (`app.js`,
    * `./app.js?v=1`, `/app.js`) at its served path suffixed `?v=<that asset's version>`,
    * `<html lang>` set to the bootstrap locale, and the bootstrap's locale and revision in `<head>`
    * metas named by [[I18nBootstrap]], replacing any metas of those names the file carried. The
    * framework UI runtime loads before any app script; other markup stays as written.
    */
  def prepare(
      index: String,
      bootstrap: I18nBootstrap,
      assetVersions: Map[ShellAsset, String]
  ): Either[PublishedIndexError, String] =
    val document = parse(index)
    shellAssetReferences(document)
      .traverse((element, attribute, asset) =>
        assetVersions
          .get(asset)
          .toRight(PublishedIndexError.MissingAsset(asset))
          .map(version => element.attr(attribute, s"${asset.servedPath}?v=$version"))
      )
      .map { _ =>
        val _ = document.select("html").attr("lang", bootstrap.locale.tag)
        val _ = document
          .select(
            s"meta[name=${I18nBootstrap.LocaleMetaName}], meta[name=${I18nBootstrap.RevisionMetaName}]"
          )
          .remove()
        val _ = document
          .head()
          .appendElement("meta")
          .attr("name", I18nBootstrap.LocaleMetaName)
          .attr("content", bootstrap.locale.tag)
        val _ = document
          .head()
          .appendElement("meta")
          .attr("name", I18nBootstrap.RevisionMetaName)
          .attr("content", bootstrap.revision.value)
        injectUiRuntime(document)
        document.outerHtml()
      }

  /** Rewrites shell assets to unversioned URLs and loads the UI runtime first. */
  private[marcel] def prepareSource(index: String): String =
    val document = parse(index)
    shellAssetReferences(document).foreach((element, attribute, asset) =>
      element.attr(attribute, asset.servedPath)
    )
    injectUiRuntime(document)
    document.outerHtml()

  private def injectUiRuntime(document: Document): Unit =
    val _ = document.select(s"script[$UiRuntimeMark]").remove()
    val _ = document
      .head()
      .prependElement("script")
      .attr("src", UiRuntime.versionedPath)
      .attr(UiRuntimeMark, "")

  /** `index` with a `<base href>` naming the path of `publicUrl` first in `<head>`, replacing any
    * base it carried.
    */
  def withBase(index: String, publicUrl: AppPublicUrl): String =
    val document = parse(index)
    val _ = document.select("base").remove()
    val _ = document.head().prependElement("base").attr("href", publicUrl.basePath)
    document.outerHtml()

  /** `index` with `root` in place of its empty `<div id="root">`; `None` when it has none. */
  private[marcel] def withRoot(index: String, root: String): Option[String] =
    withRoot(parse(index), root)

  private def withRoot(document: Document, root: String): Option[String] =
    Option(document.selectFirst("div#root")).filter(_.childNodeSize == 0).map { empty =>
      empty.replaceWith(DataNode(root))
      document.outerHtml()
    }

  /** A served `index` as the document of `page`: without the app's scripts, and with the page's
    * content, scripts and styles.
    */
  private[marcel] def staticDocument(
      index: String,
      page: WrittenStaticPage
  ): Either[StaticPagesError, String] =
    val document = parse(index)
    val _ = document.select(s"script[$UiRuntimeMark]").remove()
    document
      .select("script[src]")
      .asScala
      .toList
      .filter(script => shellAssetAt(script.attr("src"))(_.servedPath).isDefined)
      .foreach(_.remove())
    page.styleUrls.foreach { url =>
      val _ = document.head().appendElement("link").attr("rel", "stylesheet").attr("href", url)
    }
    page.scriptUrls.foreach { url =>
      val _ = document.body().appendElement("script").attr("type", "module").attr("src", url)
    }
    withRoot(document, page.html).toRight(StaticPagesError.IndexWithoutRoot)

  private[publication] def parse(index: String): Document =
    val document = Jsoup.parse(index)
    document.outputSettings().prettyPrint(false)
    document

  private def shellAssetReferences(document: Document): List[(Element, String, ShellAsset)] =
    for
      element <- document.select("[src], [href]").asScala.toList
      attribute <- UrlAttributes
      asset <- shellAssetAt(element.attr(attribute))(_.fileName)
    yield (element, attribute, asset)

  private val AppRoot = URI.create("http://index.invalid/")

  private def shellAssetAt(url: String)(pathOf: ShellAsset => String): Option[ShellAsset] =
    Try(AppRoot.resolve(url.trim)).toOption
      .filter(resolved =>
        resolved.getScheme == AppRoot.getScheme && resolved.getRawAuthority == AppRoot.getRawAuthority
      )
      .flatMap(resolved =>
        ShellAsset.values.find(asset => resolved.normalize().getPath == s"/${pathOf(asset)}")
      )

/** A built file the index links at [[servedPath]]; a prepared index adds `?v=<hash>`. */
enum ShellAsset(val fileName: String):
  case AppJs extends ShellAsset("app.js")
  case AppCss extends ShellAsset("app.css")
  case BootJs extends ShellAsset("boot.js")
  case ThemePresetsCss extends ShellAsset("theme-presets.css")

  def servedPath: String = s"${ShellAsset.Directory}/$fileName"

  /** The file beside this one that holds it in Brotli, absent when the build wrote none. */
  def brotliFileName: String = s"$fileName.br"

object ShellAsset:
  /** The app-root directory the server answers shell files from. */
  val Directory = "__marcel"

  /** The asset a request names under [[Directory]]. */
  object Served:
    def unapply(fileName: String): Option[ShellAsset] = values.find(_.fileName == fileName)

enum PublishedIndexError:
  case MissingIndex
  case MissingAsset(asset: ShellAsset)

  override def toString: String = this match
    case MissingIndex => "the publication has no web/index.html"
    case MissingAsset(asset) =>
      s"web/index.html references ${asset.fileName}, which the publication lacks"

/** What `GET /` and page navigations serve from a web dir, settled once at boot. */
enum ServedIndex:
  /** The prepared variant of each supported locale, read at boot. */
  case Published(pages: Map[Locale, RevisedBody])

  /** The web dir's own `index.html`, read on every request. */
  case Source(webDir: Path, publicUrl: AppPublicUrl)

  /** The page for `locale`; `None` when the web dir has no index for it. */
  def page(locale: Locale): IO[Option[RevisedBody]] = this match
    case Published(pages) => IO.pure(pages.get(locale))
    case Source(webDir, publicUrl) =>
      IO.blocking {
        val file = webDir.resolve("index.html")
        Option.when(Files.isRegularFile(file))(
          RevisedBody.of(
            PublishedIndex.withBase(
              PublishedIndex.prepareSource(Files.readString(file)),
              publicUrl
            )
          )
        )
      }

object ServedIndex:

  def settle(
      webDir: Path,
      locales: Locales,
      requirement: IndexRequirement,
      publicUrl: AppPublicUrl
  ): IO[Either[ServedIndexError, ServedIndex]] =
    IO.blocking {
      if !Files.isDirectory(webDir.resolve(PublishedIndex.VariantDirectory)) then
        requirement match
          case IndexRequirement.Published => Left(ServedIndexError.Unpublished)
          case IndexRequirement.PublishedOrSource => Right(Source(webDir, publicUrl))
      else
        locales.supported.toList
          .traverse(locale =>
            val variant = PublishedIndex.variant(webDir, locale)
            Either.cond(
              Files.isRegularFile(variant),
              locale -> RevisedBody.of(
                PublishedIndex.withBase(Files.readString(variant), publicUrl)
              ),
              ServedIndexError.MissingVariant(locale)
            )
          )
          .map(pages => Published(pages.toMap))
    }

enum ServedIndexError:
  case MissingVariant(locale: Locale)
  case Unpublished

  override def toString: String = this match
    case MissingVariant(locale) => s"the publication has no prepared index for ${locale.tag}"
    case Unpublished =>
      "the web dir holds no prepared index; run marcel.runtime.publication.PublishedIndexPreparer on its copy"

enum IndexRequirement:
  case Published
  case PublishedOrSource

/** Prepares a publication's web directory, run inside the app's own assembly:
  *
  * {{{
  * java -cp <app.jar> marcel.runtime.publication.PublishedIndexPreparer <publication web dir>
  * }}}
  *
  * For every [[Locale]] whose catalog loads it writes [[PublishedIndex.variant]], naming the
  * revision of that locale's `GET /__marcel/i18n` body, read through the runtime's own loader. A
  * locale whose catalog fails to load gets no variant and is reported: a runtime serving it refuses
  * to boot on that catalog. The directory's own `index.html` is left as it is.
  *
  * For an app with static pages it also writes them for each of those locales, with the views
  * packaged in the assembly. It fails when a page has a problem or the views are missing.
  */
object PublishedIndexPreparer extends IOApp:

  private val FailureExitCode = ExitCode(3)
  private val UsageExitCode = ExitCode(2)

  def run(args: List[String]): IO[ExitCode] =
    args match
      case List(webDir) =>
        def fail(error: Any): IO[ExitCode] =
          IO.blocking(System.err.println(error)).as(FailureExitCode)
        prepare(Path.of(webDir)).flatMap(
          _.fold(
            fail,
            skipped =>
              IO.blocking(
                skipped.foreach(error => System.err.println(s"no index prepared: ${error.render}"))
              ) *> writeStaticPages(Path.of(webDir))
                .flatMap(_.fold(fail, _ => IO.pure(ExitCode.Success)))
          )
        )
      case _ =>
        IO.blocking(System.err.println("usage: PublishedIndexPreparer <web dir>")).as(UsageExitCode)

  private def writeStaticPages(webDir: Path): IO[Either[StaticPagesError, Unit]] =
    val server = getClass.getClassLoader
    GeneratedApp.load.flatMap { app =>
      val paths = app.publicPages.staticPaths
      if paths.isEmpty then IO.pure(Right(()))
      else if !ViewsLoader.isPackaged(server) then
        IO.pure(Left(StaticPagesError.ViewsNotPackaged(paths)))
      else
        IO.blocking(ViewsLoader.load(server))
          .flatMap(
            writeStaticPages(webDir, app.publicPages, app.copy, _)
          )
    }

  /** Writes the static pages for every locale whose catalog loads, then settles them as a server
    * does when it starts, so that what would stop that server stops the build.
    */
  private[marcel] def writeStaticPages(
      webDir: Path,
      publicPages: PublicPages,
      copy: CopyCatalog,
      views: PublicPageViews
  ): IO[Either[StaticPagesError, Unit]] =
    def write(messages: Messages): IO[Either[StaticPagesError, Unit]] = IO.blocking(
      views
        .staticSite(messages)
        .left
        .map(StaticPagesError.Site(_))
        .flatMap(WrittenStaticSite.of(_, webDir))
        .map(WrittenStaticSite.save(_, webDir, messages.locale))
    )
    def check(messages: Messages): IO[Either[StaticPagesError, Unit]] =
      ServedIndex
        .settle(
          webDir,
          Locales.only(messages.locale),
          IndexRequirement.Published,
          AppPublicUrl.whileBuilding
        )
        .flatMap(
          _.fold(
            _ => IO.pure(Left(StaticPagesError.MissingIndex)),
            StaticPages
              .settle(
                webDir,
                publicPages,
                None,
                _,
                PublicSite.of(publicPages, AppPublicUrl.whileBuilding),
                messages
              )
              .map(_.void)
          )
        )
    Locale.values.toList
      .traverse(locale => I18nCatalogs.load(webDir, Locales.only(locale), copy).map(_.toOption))
      .flatMap(
        _.flatten
          .map(_.default)
          .traverse(messages => EitherT(write(messages)) *> EitherT(check(messages)))
          .void
          .value
      )

  /** Writes the variants and answers the catalog errors of the locales it skipped. */
  def prepare(webDir: Path): IO[Either[PublishedIndexError, List[I18nLoadError]]] =
    Locale.values.toList
      .traverse(locale =>
        I18nCatalogs
          .load(webDir, Locales.only(locale))
          .map(_.map(catalogs => I18nBootstrap(locale, catalogs.payload(locale).revision)))
      )
      .flatMap { loaded =>
        val (skipped, bootstraps) = loaded.partitionMap(identity)
        IO.blocking(writeVariants(webDir, bootstraps)).map(_.map(_ => skipped))
      }

  private def writeVariants(
      webDir: Path,
      bootstraps: List[I18nBootstrap]
  ): Either[PublishedIndexError, Unit] =
    val indexPath = webDir.resolve("index.html")
    if !Files.isRegularFile(indexPath) then Left(PublishedIndexError.MissingIndex)
    else
      val index = Files.readString(indexPath)
      val assetVersions = ShellAsset.values.toList
        .filter(asset => Files.isRegularFile(webDir.resolve(asset.fileName)))
        .map(asset => asset -> ContentHash.of(Files.readAllBytes(webDir.resolve(asset.fileName))))
        .toMap
      bootstraps
        .traverse(bootstrap =>
          PublishedIndex.prepare(index, bootstrap, assetVersions).map(bootstrap.locale -> _)
        )
        .map(_.foreach((locale, prepared) =>
          val variant = PublishedIndex.variant(webDir, locale)
          val _ = Files.createDirectories(variant.getParent)
          val _ = Files.writeString(variant, prepared, StandardCharsets.UTF_8)
        ))

private[publication] object ContentHash:
  /** The SHA-256 of `bytes` in hexadecimal. */
  def of(bytes: Array[Byte]): String =
    HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes))
