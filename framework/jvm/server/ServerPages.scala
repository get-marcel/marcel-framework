package marcel.server

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Semaphore
import cats.syntax.all.*
import marcel.i18n.Messages
import marcel.policy.ViewerRows
import marcel.runtime.{MarcelLog, PublishedState}

import scala.concurrent.duration.*
import scala.util.control.NonFatal

/** Writes the content of public pages, so a visitor reads them before the app's JavaScript runs. */
private[marcel] final class ServerPages private (
    appName: Option[String],
    limits: ServerPages.Limits,
    views: IO[PublicPageViews],
    publishedState: IO[PublishedState],
    anonymousRowsOf: PublishedState => ViewerRows[?],
    renderPermits: Semaphore[IO],
    overdueRenders: Ref[IO, Int],
    latestRows: Ref[IO, Option[ServerPages.AnonymousRows]],
    loggedFailures: Ref[IO, Set[String]]
):
  import ServerPages.*

  /** The page at `path`, or `None` when the browser has to draw it: also after any failure, and
    * when `limits.answer` has passed.
    */
  def pageAt(path: String, messages: Messages): IO[Option[ServerPage]] =
    val written =
      for
        appViews <- views
        anonymous <- currentRows
        root <- rendered(appViews.html(path, anonymous.rows, messages))
      yield root.map(ServerPage(_, anonymous.rows))
    written
      .timeoutTo(limits.answer, IO.raiseError(PageUnwritten(s"not ready in ${limits.answer}")))
      .handleErrorWith(logOnce(path, _).as(None))

  // A read rule may read the clock, so the rows of one state also age.
  private def currentRows: IO[AnonymousRows] =
    (publishedState, IO.monotonic).flatMapN((state, now) =>
      latestRows.modify {
        case current @ Some(held) if (held.state eq state) && now - held.since < limits.rowsAge =>
          current -> held
        case _ =>
          val next = AnonymousRows(state, now, anonymousRowsOf)
          Some(next) -> next
      }
    )

  // Nothing stops a running render: past its time it gives up its permit.
  private def rendered[A](render: => A): IO[A] =
    overdueRenders.get.flatMap(count =>
      IO.raiseWhen(count >= MaxOverdueRenders)(
        PageUnwritten(s"$count earlier renders have not ended")
      )
    ) *> renderPermits.permit.surround(
      IO.uncancelable(poll =>
        IO.blocking(attempt(render))
          .rethrow
          .start
          .flatMap(running =>
            poll(running.joinWithNever).onCancel(
              overdueRenders.update(_ + 1) *>
                running.join.guarantee(overdueRenders.update(_ - 1)).start.void
            )
          )
      )
    )

  private def logOnce(path: String, error: Throwable): IO[Unit] =
    val failure = (error.toString :: error.getStackTrace.take(10).toList).mkString("\n  ")
    loggedFailures
      .modify(known =>
        if known(failure) || known.size >= MaxLogged then known -> false
        else (known + failure) -> true
      )
      .flatMap(
        MarcelLog
          .line(appName, s"public page $path served without its HTML: $failure")
          .whenA(_)
      )

/** A page's root element, and the rows it shows. */
private[marcel] final case class ServerPage(root: String, rows: ViewerRows[?])

private[marcel] object ServerPages:
  /** `answer` bounds what a visitor waits for the page, and `rowsAge` how long after a commit-free
    * change of a read rule's answer a page may still show the old one.
    */
  final case class Limits(answer: FiniteDuration, rowsAge: FiniteDuration)

  private val DefaultLimits = Limits(answer = 2.seconds, rowsAge = 1.second)

  private val MaxLogged = 100

  private val Processors = java.lang.Runtime.getRuntime.availableProcessors

  // Leaves half of the machine to the rest of the server.
  private val MaxOverdueRenders = (Processors / 2).max(1)

  private final class AnonymousRows(
      val state: PublishedState,
      val since: FiniteDuration,
      rowsOf: PublishedState => ViewerRows[?]
  ):
    lazy val rows: ViewerRows[?] = rowsOf(state).settled

  /** `None` when the build packaged no views. Loading them continues after this returns. */
  def packaged(
      appName: Option[String],
      publishedState: IO[PublishedState],
      anonymousRowsOf: PublishedState => ViewerRows[?]
  ): Resource[IO, Option[ServerPages]] =
    val server = getClass.getClassLoader
    Resource
      .eval(IO.blocking(ViewsLoader.isPackaged(server)))
      .flatMap(isPackaged =>
        Option
          .when(isPackaged)(IO.blocking(attempt(ViewsLoader.load(server))).rethrow)
          .traverse(of(appName, _, publishedState, anonymousRowsOf))
      )

  private[marcel] def of(
      appName: Option[String],
      load: IO[PublicPageViews],
      publishedState: IO[PublishedState],
      anonymousRowsOf: PublishedState => ViewerRows[?],
      limits: Limits = DefaultLimits
  ): Resource[IO, ServerPages] =
    for
      views <- Resource.eval(load.memoize)
      renderPermits <- Resource.eval(Semaphore[IO](Processors.toLong))
      overdueRenders <- Resource.eval(Ref[IO].of(0))
      latestRows <- Resource.eval(Ref[IO].of(Option.empty[AnonymousRows]))
      loggedFailures <- Resource.eval(Ref[IO].of(Set.empty[String]))
      _ <- views.attempt.background
    yield ServerPages(
      appName,
      limits,
      views,
      publishedState,
      anonymousRowsOf,
      renderPermits,
      overdueRenders,
      latestRows,
      loggedFailures
    )

  // The runtime stops the process on errors that here only cost one page.
  private def attempt[A](body: => A): Either[Throwable, A] =
    try Right(body)
    catch
      case NonFatal(error) => Left(error)
      case error: (LinkageError | StackOverflowError) => Left(ViewsUnusable(error))

  private final class PageUnwritten(reason: String)
      extends RuntimeException(reason, null, false, false):
    override def toString: String = getMessage

  private final class ViewsUnusable(cause: Throwable)
      extends RuntimeException(cause.toString, cause):
    setStackTrace(cause.getStackTrace)
    override def toString: String = getMessage
