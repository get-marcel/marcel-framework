package marcel.server

import cats.effect.{Deferred, IO, Ref, Resource}
import cats.effect.std.Semaphore
import cats.syntax.all.*
import marcel.i18n.Messages
import marcel.policy.{SettledRows, ViewerRows}
import marcel.runtime.{MarcelLog, PublishedState}

import java.nio.file.attribute.{BasicFileAttributes, FileTime}
import java.nio.file.{Files, NoSuchFileException, Path}
import scala.concurrent.duration.*
import scala.util.control.NonFatal

/** Writes the content of public pages, so a visitor reads them before the app's JavaScript runs. */
private[marcel] final class ServerPages private (
    appName: Option[String],
    limits: ServerPages.Limits,
    views: IO[Option[PublicPageViews]],
    publishedState: IO[PublishedState],
    anonymousRowsOf: PublishedState => ViewerRows[?],
    renderPermits: Semaphore[IO],
    latestRows: Ref[IO, Option[ServerPages.AnonymousRows]],
    loggedFailures: Ref[IO, Set[String]]
):
  import ServerPages.*

  /** The page at `path`, or `None` when the browser has to draw it: also after any failure, and
    * when `limits.answer` has passed.
    */
  def pageAt(path: String, messages: Messages): IO[Option[ServerPage]] =
    IO.ref[Step](Step.LoadingViews).flatMap { step =>
      def written(appViews: PublicPageViews): IO[Option[ServerPage]] =
        for
          anonymous <- currentRows
          _ <- step.set(Step.AwaitingPermit)
          root <- rendered(step.set(Step.Drawing(path)))(
            appViews.html(path, anonymous.rows, messages)
          )
        yield root.map(ServerPage(_, anonymous.rows))
      views
        .flatMap(_.flatTraverse(written))
        .timeoutTo(limits.answer, step.get.flatMap(late => IO.raiseError(PageUnwritten(late))))
        .handleErrorWith(logOnce(path, _).as(None))
    }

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

  // Nothing stops a running render, so one past its time keeps its permit.
  private def rendered[A](started: IO[Unit])(render: => A): IO[A] =
    IO.uncancelable(poll =>
      poll(renderPermits.acquire) *> started *>
        IO.blocking(attempt(render))
          .rethrow
          .guarantee(renderPermits.release)
          .start
          .flatMap(running => poll(running.joinWithNever))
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
private[marcel] final case class ServerPage(root: String, rows: SettledRows[?])

private[marcel] object ServerPages:
  /** `answer` bounds what a visitor waits for the page, and `rowsAge` how long after a commit-free
    * change of a read rule's answer a page may still show the old one.
    */
  final case class Limits(answer: FiniteDuration, rowsAge: FiniteDuration)

  private val DefaultLimits = Limits(answer = 2.seconds, rowsAge = 1.second)

  private val MaxLogged = 100

  private[marcel] val MaxRenders: Int =
    (java.lang.Runtime.getRuntime.availableProcessors / 2).max(1)

  private final class AnonymousRows(
      val state: PublishedState,
      val since: FiniteDuration,
      rowsOf: PublishedState => ViewerRows[?]
  ):
    lazy val rows: SettledRows[?] = rowsOf(state).settled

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
          .traverse(load =>
            Resource
              .eval(load.memoize)
              .flatMap(views => of(appName, views.map(Some(_)), publishedState, anonymousRowsOf))
          )
      )

  /** Pages from the views in the jar at `viewsJar`, which may be replaced or absent at any time.
    * While it is absent the browser draws every page.
    */
  def replaceable(
      appName: Option[String],
      viewsJar: Path,
      publishedState: IO[PublishedState],
      anonymousRowsOf: PublishedState => ViewerRows[?]
  ): Resource[IO, ServerPages] =
    Resource
      .eval(replaceableViews(viewsJar))
      .flatMap(of(appName, _, publishedState, anonymousRowsOf))

  private[marcel] def replaceableViews(viewsJar: Path): IO[IO[Option[PublicPageViews]]] =
    IO.ref(Option.empty[(JarVersion, LoadedViews)]).map { latest =>
      val load = IO.blocking(attempt(ViewsLoader.loadJar(viewsJar, getClass.getClassLoader)))
      IO.blocking(JarVersion.of(viewsJar))
        .flatMap(_.traverse { version =>
          IO.deferred[Either[Throwable, PublicPageViews]]
            .flatMap { fresh =>
              // A visitor who leaves must not stop the load for the next one.
              latest.flatModify {
                case held @ Some((`version`, views)) => held -> IO.pure(views)
                case _ => Some(version -> fresh) -> load.flatMap(fresh.complete).start.as(fresh)
              }
            }
            .flatMap(_.get)
            .rethrow
        })
    }

  private type LoadedViews = Deferred[IO, Either[Throwable, PublicPageViews]]

  private final case class JarVersion(modifiedAt: FileTime, size: Long) derives CanEqual

  private object JarVersion:
    def of(jar: Path): Option[JarVersion] =
      try
        val attributes = Files.readAttributes(jar, classOf[BasicFileAttributes])
        Some(JarVersion(attributes.lastModifiedTime, attributes.size))
      catch case _: NoSuchFileException => None

  private[marcel] def of(
      appName: Option[String],
      views: IO[Option[PublicPageViews]],
      publishedState: IO[PublishedState],
      anonymousRowsOf: PublishedState => ViewerRows[?],
      limits: Limits = DefaultLimits
  ): Resource[IO, ServerPages] =
    for
      renderPermits <- Resource.eval(Semaphore[IO](MaxRenders.toLong))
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
      latestRows,
      loggedFailures
    )

  // The runtime stops the process on errors that here only cost one page.
  private def attempt[A](body: => A): Either[Throwable, A] =
    try Right(body)
    catch
      case NonFatal(error) => Left(error)
      case error: (LinkageError | StackOverflowError) => Left(ViewsUnusable(error))

  private enum Step:
    case LoadingViews
    case AwaitingPermit
    case Drawing(path: String)

    override def toString: String = this match
      case LoadingViews => "its time ended while the app's views were loading"
      case AwaitingPermit => "its time ended before earlier pages made room for it"
      case Drawing(path) => s"its time ended while $path was being drawn"

  private final class PageUnwritten(lastStep: Step)
      extends RuntimeException(lastStep.toString, null, false, false):
    override def toString: String = getMessage

  private final class ViewsUnusable(cause: Throwable)
      extends RuntimeException(cause.toString, cause):
    setStackTrace(cause.getStackTrace)
    override def toString: String = getMessage
