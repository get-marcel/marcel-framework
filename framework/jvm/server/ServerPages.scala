package marcel.server

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Semaphore
import cats.syntax.all.*
import marcel.core.RawDb
import marcel.i18n.Messages
import marcel.policy.ViewerRows
import marcel.sync.AuthorizedViewer
import marcel.runtime.{MarcelLog, PublishedState}
import marcel.runtime.publication.PublishedIndex

import scala.util.control.NonFatal

/** Writes public pages into the index, so a visitor reads them before the app's JavaScript runs.
  *
  * Every failure leaves the index as it was: the browser then draws the page by itself.
  */
private[marcel] final class ServerPages private[server] (
    appName: Option[String],
    views: IO[PublicPageViews],
    renders: Semaphore[IO],
    latest: Ref[IO, Option[ServerPages.Visible]],
    logged: Ref[IO, Set[String]]
):
  import ServerPages.*

  /** `index` with the page at `path` in its root. `anonymousRows` are those of `state`. */
  def writeInto(
      index: String,
      path: String,
      state: PublishedState,
      anonymousRows: => ViewerRows[?],
      messages: Messages
  ): IO[String] =
    val written =
      for
        appViews <- views
        visible <- visibleIn(state, anonymousRows)
        page <- renders.permit.surround(
          IO.blocking(attempt(appViews.html(path, visible.rows, visible.visitor, messages))).rethrow
        )
      yield page.flatMap(PublishedIndex.withRoot(index, _)).getOrElse(index)
    written.handleErrorWith(logOnce(path, _).as(index))

  // Filtering every row is the slow part, and visits outnumber commits.
  private def visibleIn(state: PublishedState, rows: => ViewerRows[?]): IO[Visible] =
    latest.modify {
      case current @ Some(visible) if visible.state eq state => current -> visible
      case _ =>
        val next = Visible(state, rows)
        Some(next) -> next
    }

  private def logOnce(path: String, error: Throwable): IO[Unit] =
    val stack = error.getStackTrace.take(10).mkString("\n  ")
    val failure = s"$error\n  $stack"
    logged
      .modify(known =>
        if known(failure) || known.size >= MaxLogged then known -> false
        else (known + failure) -> true
      )
      .flatMap(
        MarcelLog
          .line(appName, s"public page $path served without its HTML: $failure")
          .whenA(_)
      )

private[marcel] object ServerPages:
  private val MaxLogged = 100

  private[server] final class Visible(val state: PublishedState, anonymousRows: => ViewerRows[?]):
    private lazy val readable: ViewerRows[?] = anonymousRows
    lazy val rows: RawDb = readable.ofEntities(_ => true)
    def visitor: AuthorizedViewer[?] = readable.viewer

  /** `None` when the build packaged no views. Loading them continues after this returns. */
  def packaged(appName: Option[String]): Resource[IO, Option[ServerPages]] =
    val server = getClass.getClassLoader
    Resource
      .eval(IO.blocking(ViewsLoader.isPackaged(server)))
      .flatMap(isPackaged =>
        Option
          .when(isPackaged)(IO.blocking(attempt(ViewsLoader.load(server))).rethrow)
          .traverse(of(appName, _))
      )

  private[marcel] def of(
      appName: Option[String],
      load: IO[PublicPageViews]
  ): Resource[IO, ServerPages] =
    for
      views <- Resource.eval(load.memoize)
      renders <- Resource.eval(
        Semaphore[IO](java.lang.Runtime.getRuntime.availableProcessors.toLong)
      )
      latest <- Resource.eval(Ref[IO].of(Option.empty[Visible]))
      logged <- Resource.eval(Ref[IO].of(Set.empty[String]))
      _ <- views.attempt.background
    yield ServerPages(appName, views, renders, latest, logged)

  // The runtime stops the process on errors that here only cost one page.
  private def attempt[A](body: => A): Either[Throwable, A] =
    try Right(body)
    catch
      case NonFatal(error) => Left(error)
      case error: (LinkageError | StackOverflowError) => Left(ViewsUnusable(error))

  private final class ViewsUnusable(cause: Throwable)
      extends RuntimeException(cause.toString, cause):
    setStackTrace(cause.getStackTrace)
    override def toString: String = getMessage
