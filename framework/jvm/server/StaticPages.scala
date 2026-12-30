package marcel.server

import cats.effect.IO
import cats.syntax.all.*
import marcel.core.AppCodeFailure
import marcel.i18n.Messages
import marcel.routes.{PublicPages, Routes}
import marcel.runtime.blockingAppCode
import marcel.runtime.publication.{
  PublishedIndex,
  ServedIndex,
  StaticPagesError,
  WrittenStaticPage,
  WrittenStaticSite
}

import java.nio.file.Path

/** The app's static pages as the server answers them, the same document for every visitor.
  *
  * @param signedInPath
  *   the app page where a person without a page to return to goes after signing in
  * @param assetVersions
  *   the hash of each file under `web/assets/` that a page names, by path
  */
private[marcel] final class StaticPages private (
    publicPages: PublicPages,
    answers: Map[String, IO[StaticPages.Answer]],
    val signedInPath: IO[String],
    val assetVersions: Map[String, String]
):
  def isEmpty: Boolean = answers.isEmpty

  def at(path: String): Option[IO[StaticPages.Answer]] =
    publicPages.staticPathAt(path).flatMap(answers.get)

private[marcel] object StaticPages:
  enum Answer:
    case Written(document: RevisedBody)

    /** Only in development, while the views are building or after they failed. */
    case NotReady(reason: String)

  // `s-maxage`, `no-cache` or `must-revalidate` would forbid stale answers.
  val SharedCaching: (String, String) =
    "CDN-Cache-Control" ->
      "public, max-age=60, stale-while-revalidate=86400, stale-if-error=86400"

  val none: StaticPages =
    StaticPages(PublicPages.none, Map.empty, IO.pure(Routes.RootPath), Map.empty)

  /** Reads the pages the build wrote to `webDir`; with `developmentViews`, writes them again for
    * each request instead.
    */
  def settle(
      webDir: Path,
      publicPages: PublicPages,
      developmentViews: Option[IO[Option[PublicPageViews]]],
      servedIndex: ServedIndex,
      publicSite: Option[PublicSite],
      messages: Messages
  ): IO[Either[StaticPagesError, StaticPages]] =
    val declaredPaths = publicPages.staticPaths

    def documentOf(page: WrittenStaticPage): IO[Either[StaticPagesError, RevisedBody]] =
      def withHead(index: String): String =
        AppCodeFailure.contained(
          publicSite
            .flatMap(_.pageAt(page.path))
            .fold(index)(_.writeInto(index, _ => None, messages))
        )
      servedIndex
        .page(messages.locale)
        .map(
          _.toRight(StaticPagesError.MissingIndex)
            .flatMap(index => PublishedIndex.staticDocument(withHead(index.body), page))
            .map(RevisedBody.of)
        )

    def built: IO[Either[StaticPagesError, StaticPages]] =
      IO.blocking(WrittenStaticSite.read(webDir, messages.locale, declaredPaths))
        .flatMap(
          _.flatTraverse(written =>
            written.pages
              .traverse(page => documentOf(page).map(_.map(page.path -> _)))
              .map(
                _.sequence.map(documents =>
                  StaticPages(
                    publicPages,
                    documents.toMap.fmap(document => IO.pure(Answer.Written(document))),
                    IO.pure(written.signedInPath),
                    written.assetVersions
                  )
                )
              )
          )
        )

    def inDevelopment(views: IO[Option[PublicPageViews]]): StaticPages =
      val site = views
        .flatMap(
          _.traverse(loaded =>
            blockingAppCode(loaded.staticSite(messages).left.map(StaticPagesError.Site(_)))
          )
        )
        .attempt
        .map {
          case Left(error) => Left(s"The static pages failed: $error")
          case Right(None) =>
            Left("The static pages are building. If this takes long, see the marcel dev output.")
          case Right(Some(drawn)) => drawn.left.map(_.toString)
        }
      def answer(path: String): IO[Answer] =
        site.flatMap {
          case Left(reason) => IO.pure(Answer.NotReady(reason))
          case Right(drawn) =>
            IO.blocking(WrittenStaticSite.of(drawn, webDir))
              .flatMap(
                _.flatTraverse(written =>
                  written.pages
                    .find(_.path == path)
                    .toRight(StaticPagesError.NotBuilt(List(path)))
                    .flatTraverse(page =>
                      documentOf(
                        page.copy(scriptUrls = page.scriptUrls :+ StaticPageReload.ScriptPath)
                      )
                    )
                )
              )
              .map(_.fold(error => Answer.NotReady(error.toString), Answer.Written(_)))
        }
      StaticPages(
        publicPages,
        declaredPaths.map(path => path -> answer(path)).toMap,
        site.map(_.fold(_ => Routes.RootPath, _.signedInPath)),
        Map.empty
      )

    if declaredPaths.isEmpty then IO.pure(Right(none))
    else developmentViews.fold(built)(views => IO.pure(Right(inDevelopment(views))))

// `marcel dev` runs without the libraries that `StaticPages` needs.
object StaticPageReload:
  /** Where `marcel dev` puts the script that reloads an open static page. */
  val ScriptPath = "assets/marcel-dev/reload.js"
