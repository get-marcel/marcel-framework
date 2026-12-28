package marcel.runtime.publication

import cats.syntax.all.*
import io.circe.Codec
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.i18n.Locale
import marcel.routes.{StaticPageContent, StaticSite, StaticSiteProblem}
import org.jsoup.Jsoup

import java.net.URI
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** The static pages of one language, ready to serve: every URL in them that names a file under
  * `web/assets/` carries `?v=<hash of that file>`. `assetVersions` holds those hashes by path.
  */
private[marcel] final case class WrittenStaticSite(
    signedInPath: String,
    pages: List[WrittenStaticPage],
    assetVersions: Map[String, String]
) derives Codec.AsObject

private[marcel] final case class WrittenStaticPage(
    path: String,
    html: String,
    scriptUrls: List[String],
    styleUrls: List[String]
) derives Codec.AsObject

private[marcel] object WrittenStaticSite:
  private val Directory = "static-pages"
  private val UrlAttributes = List("src", "href", "poster")
  private val AppRoot = URI.create("http://index.invalid/")
  private val AssetsPath = "/assets/"

  private[marcel] def file(webDir: Path, locale: Locale): Path =
    webDir.resolve(Directory).resolve(s"${locale.tag}.json")

  /** Reads the files that the pages name from `webDir`. */
  def of(site: StaticSite, webDir: Path): Either[StaticPagesError, WrittenStaticSite] =
    val assets = webDir.resolve("assets").normalize()

    def versionOf(page: StaticPageContent, path: String): Either[StaticPagesError, String] =
      val asset = assets.resolve(path).normalize()
      Either.cond(
        asset.startsWith(assets) && Files.isRegularFile(asset),
        ContentHash.of(Files.readAllBytes(asset)),
        StaticPagesError.MissingAsset(page.path, path)
      )

    def written(
        page: StaticPageContent
    ): Either[StaticPagesError, (WrittenStaticPage, List[(String, String)])] =
      val body = Jsoup.parseBodyFragment(page.html).body()
      val _ = body.ownerDocument().outputSettings().prettyPrint(false)
      val references =
        for
          element <- body.select("[src], [href], [poster]").asScala.toList
          attribute <- UrlAttributes
          (path, url) <- assetNamedBy(element.attr(attribute))
        yield (element, attribute, path, url)
      for
        inContent <- references.traverse((element, attribute, path, url) =>
          versionOf(page, path).map { version =>
            val _ = element.attr(attribute, versioned(url, version))
            path -> version
          }
        )
        inHead <- (page.scripts ++ page.styles).traverse(path =>
          versionOf(page, path).map(path -> _)
        )
        urlOf = inHead.toMap.map((path, version) => path -> versioned(assetUrl(path), version))
      yield WrittenStaticPage(
        page.path,
        html = body.html(),
        scriptUrls = page.scripts.map(urlOf),
        styleUrls = page.styles.map(urlOf)
      ) -> (inContent ++ inHead)

    site.pages
      .traverse(written)
      .map(pages =>
        WrittenStaticSite(site.signedInPath, pages.map(_._1), pages.flatMap(_._2).toMap)
      )

  /** The path under `web/assets/` that `url` names, and `url` as an absolute one. */
  private def assetNamedBy(url: String): Option[(String, URI)] =
    // Browsers accept a raw space in a URL, which `URI` does not.
    Try(AppRoot.resolve(url.trim.replace(" ", "%20"))).toOption
      .filter(_.getRawAuthority == AppRoot.getRawAuthority)
      .map(_.normalize())
      .filter(resolved => Option(resolved.getPath).exists(_.startsWith(AssetsPath)))
      .map(resolved => resolved.getPath.stripPrefix(AssetsPath) -> resolved)

  private def assetUrl(path: String): URI = URI(null, null, AssetsPath + path, null)

  // Relative, because the app may be served under a path.
  private def versioned(url: URI, version: String): String =
    val fragment = Option(url.getRawFragment).fold("")(value => s"#$value")
    s"${url.getRawPath.stripPrefix("/")}?v=$version$fragment"

  def save(written: WrittenStaticSite, webDir: Path, locale: Locale): Unit =
    val target = file(webDir, locale)
    val _ = Files.createDirectories(target.getParent)
    val _ = Files.writeString(target, written.asJson.noSpaces, StandardCharsets.UTF_8)

  /** The pages a build saved for `locale`, which must be those the app declares. */
  def read(
      webDir: Path,
      locale: Locale,
      declaredPaths: List[String]
  ): Either[StaticPagesError, WrittenStaticSite] =
    val source = file(webDir, locale)
    if !Files.isRegularFile(source) then Left(StaticPagesError.NotBuilt(declaredPaths))
    else
      decode[WrittenStaticSite](Files.readString(source)).left
        .map(error => StaticPagesError.Unreadable(source, error.getMessage))
        .filterOrElse(
          _.pages.map(_.path) == declaredPaths,
          StaticPagesError.NotBuilt(declaredPaths)
        )

private[marcel] enum StaticPagesError:
  case Site(problem: StaticSiteProblem)
  case MissingAsset(page: String, path: String)
  case ViewsNotPackaged(pages: List[String])
  case NotBuilt(pages: List[String])
  case Unreadable(source: Path, reason: String)
  case MissingIndex
  case IndexWithoutRoot

  override def toString: String = this match
    case Site(problem) => problem.toString
    case MissingAsset(page, path) =>
      s"the static page $page uses assets/$path, which web/assets does not have"
    case ViewsNotPackaged(pages) =>
      s"the static pages ${pages.mkString(", ")} cannot be written, because the app jar holds no " +
        "views for the server; the build says above why it did not add them"
    case NotBuilt(pages) =>
      s"the app declares the static pages ${pages.mkString(", ")}, but its web directory does not " +
        "hold them; build the app again"
    case Unreadable(source, reason) => s"$source cannot be read: $reason"
    case MissingIndex => "the app's web directory has no index.html"
    case IndexWithoutRoot => "web/index.html has no empty <div id=\"root\"></div>"
