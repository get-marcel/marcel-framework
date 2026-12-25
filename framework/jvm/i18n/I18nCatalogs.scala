package marcel.i18n

import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.traverse.*
import io.circe.Json
import io.circe.syntax.*
import marcel.server.RevisedBody

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** The merged catalogs an app process serves and renders with: the framework's own strings as the
  * base, the app's `web/i18n/<tag>.json` on top.
  */
final class I18nCatalogs(
    val locales: Locales,
    private val byLocale: Map[Locale, Catalog],
    val sourceCopy: CopyCatalog
):

  /** The renderer for `locale`. A locale with no catalog renders as the English source, which is
    * correct for `Locale.En` and the honest degradation for anything else.
    */
  def messages(locale: Locale): Messages =
    Messages.of(locale, byLocale.getOrElse(locale, Catalog.empty(locale)), sourceCopy)

  /** The renderer for the app's declared language. What emails and server-rendered copy use until
    * per-user locales arrive.
    */
  def default: Messages = messages(locales.default)

  def catalog(locale: Locale): Option[Catalog] = byLocale.get(locale)

  private val payloads: Map[Locale, RevisedBody] =
    locales.supported.toList.map(locale => locale -> payloadOf(locale)).toMap

  private[marcel] def payload(locale: Locale): RevisedBody =
    payloads.getOrElse(locale, payloadOf(locale))

  private def payloadOf(locale: Locale): RevisedBody =
    RevisedBody.of(
      I18nPayload(locale, byLocale.getOrElse(locale, Catalog.empty(locale))).asJson.noSpaces
    )

  /** The catalog the client downloads. `None` for a locale this app does not render. */
  def catalogJson(locale: Locale): Option[Json] =
    Option.when(locales.canRender(locale))(
      byLocale.getOrElse(locale, Catalog.empty(locale)).asJson
    )

/** Which language to answer a request in: the app default. */
object LocaleResolution:
  def resolve(
      @scala.annotation.unused request: org.http4s.Request[IO],
      locales: Locales
  ): Locale =
    locales.default

object I18nCatalogs:

  /** No catalogs at all — every locale renders as the English source. The default for the
    * `MarcelServer.routes` overloads framework tests call directly.
    */
  def empty(locales: Locales): I18nCatalogs =
    new I18nCatalogs(locales, Map.empty, CopyCatalog.empty)

  /** Renders only the English source, for a runtime that loads no catalogs. */
  def sourceOnly(locales: Locales): I18nCatalogs = empty(locales)

  /** Read one merged catalog per supported locale: the framework catalog shipped as a classpath
    * resource, with the app's `web/i18n/<tag>.json` overlaid on it. Both halves are optional (an
    * absent file is an empty catalog — English source everywhere); a PRESENT but broken one fails
    * boot, because silently ignoring it would ship an app half in the wrong language.
    */
  def load(
      webDir: Path,
      locales: Locales,
      sourceCopy: CopyCatalog = CopyCatalog.empty
  ): IO[Either[I18nLoadError, I18nCatalogs]] =
    locales.supported.toList
      .traverse(locale =>
        for
          framework <- frameworkCatalog(locale)
          app <- appCatalog(webDir, locale)
        yield for
          frameworkCatalog <- framework
          appCatalog <- app
        yield locale -> Catalog.merge(frameworkCatalog, appCatalog)
      )
      .map(_.sequence.map(pairs => new I18nCatalogs(locales, pairs.toMap, sourceCopy)))

  private def frameworkCatalog(locale: Locale): IO[Either[I18nLoadError, Catalog]] =
    val resource = s"marcel-i18n/${locale.tag}.json"
    IO.blocking(Option(getClass.getClassLoader.getResourceAsStream(resource))).flatMap {
      case None => IO.pure(Right(Catalog.empty(locale)))
      case Some(stream) =>
        IO.blocking {
          try new String(stream.readAllBytes(), StandardCharsets.UTF_8)
          finally stream.close()
        }.attempt
          .map {
            case Left(failure) =>
              Left(I18nLoadError.Unreadable(resource, describe(failure)))
            case Right(body) => parseAndValidate(resource, locale, body)
          }
    }

  private def appCatalog(webDir: Path, locale: Locale): IO[Either[I18nLoadError, Catalog]] =
    val file = webDir.resolve("i18n").resolve(s"${locale.tag}.json")
    IO.blocking(Files.exists(file)).flatMap {
      case false => IO.pure(Right(Catalog.empty(locale)))
      case true =>
        IO.blocking(Files.readString(file)).attempt.map {
          case Left(failure) =>
            Left(I18nLoadError.Unreadable(file.toString, describe(failure)))
          case Right(body) => parseAndValidate(file.toString, locale, body)
        }
    }

  private def parseAndValidate(
      source: String,
      expected: Locale,
      body: String
  ): Either[I18nLoadError, Catalog] =
    for
      json <- io.circe.parser
        .parse(body)
        .left
        .map(failure => I18nLoadError.Malformed(source, failure.getMessage))
      catalog <- json
        .as[Catalog]
        .left
        .map(failure => I18nLoadError.Malformed(source, failure.getMessage))
      _ <- Either.cond(
        catalog.locale == expected,
        (),
        I18nLoadError.LocaleMismatch(source, catalog.locale, expected)
      )
      // Pending entries render as English and must boot; only the rest fail.
      _ <- NonEmptyList
        .fromList(Catalog.validate(catalog).filterNot(_.isPending))
        .map(problems => I18nLoadError.Invalid(source, problems))
        .toLeft(())
    yield catalog

  private def describe(failure: Throwable): String =
    s"${failure.getClass.getSimpleName}: ${failure.getMessage}"

/** Why an app cannot boot with the catalogs it was given. Rendered into `app.log`, one line per
  * problem, because that log is what the coding agent reads to fix it.
  */
enum I18nLoadError:
  case Unreadable(source: String, reason: String)
  case Malformed(source: String, reason: String)
  case LocaleMismatch(source: String, declared: Locale, expected: Locale)
  case Invalid(source: String, problems: NonEmptyList[CatalogProblem])

  def render: String = this match
    case Unreadable(source, reason) => s"i18n catalog $source could not be read: $reason"
    case Malformed(source, reason) => s"i18n catalog $source is malformed: $reason"
    case LocaleMismatch(source, declared, expected) =>
      s"i18n catalog $source declares locale '${declared.tag}' but must declare '${expected.tag}'"
    case Invalid(source, problems) =>
      problems.toList.map(problem => s"i18n catalog $source: ${problem.render}").mkString("\n")
