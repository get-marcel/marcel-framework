package marcel.cli.dev

import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.concurrent.Executors
import java.util.concurrent.atomic.AtomicReference
import scala.util.control.NonFatal

/** The views the development server draws public pages with. They build after the app is ready, so
  * no save waits for them; until then the browser draws those pages.
  *
  * @param build
  *   writes a jar with the views of an app, or none when it describes no page
  * @param savedPageSources
  *   the sources of the page as they are on disk
  */
final class DevViews(
    viewsJar: Path,
    build: BuiltApp => Either[ViewsFailure, Option[Path]],
    savedPageSources: () => Fingerprint
):
  import DevViews.*

  private val builder = Executors.newSingleThreadExecutor(Thread.ofVirtual().factory())
  // Changes under this object's monitor, together with the jar it describes.
  private val state = AtomicReference(State(Request.Missing, servedPage = None))

  /** Call before serving `app`: views of other sources would show an earlier page. */
  def withdrawUnlessFrom(app: BuiltApp): Unit = synchronized {
    val kept = state.updateAndGet(_.keepingOnly(Sources.of(app)))
    if kept.servedPage.isEmpty then
      val _ = Files.deleteIfExists(viewsJar)
  }

  /** Builds the views of `app` in the background, unless a newer app replaces it. */
  def buildAfterwards(app: BuiltApp)(say: String => Unit): Unit = synchronized {
    val sources = Sources.of(app)
    if !state.get.covers(sources) then
      become(Request.Pending(sources))
      builder.execute(() => buildViews(app, sources, say))
  }

  private def buildViews(app: BuiltApp, sources: Sources, say: String => Unit): Unit =
    def whilePending(action: => Unit): Unit = synchronized {
      if state.get.request == Request.Pending(sources) then action
    }
    def fail(failure: ViewsFailure): Unit =
      become(failure match
        case ViewsFailure.Rejected(_) => Request.Answered(sources)
        case ViewsFailure.BuildUnavailable(_) => Request.Missing)
      say(failure.toString)
    if state.get.request == Request.Pending(sources) then
      try
        val built = build(app)
        whilePending {
          // The build may have read a newer save, so these sources need another.
          if savedPageSources() != sources.page then become(Request.Missing)
          else built.fold(fail, serve(_, sources))
        }
      catch
        case NonFatal(error) =>
          whilePending(fail(ViewsFailure.BuildUnavailable(error.toString)))

  private def become(request: Request): Unit =
    state.set(state.get.copy(request = request))

  private def serve(built: Option[Path], sources: Sources): Unit =
    built.foreach(Files.move(_, viewsJar, StandardCopyOption.ATOMIC_MOVE))
    state.set(State(Request.Answered(sources), servedPage = built.map(_ => sources.page)))

object DevViews:
  // A server change can describe an app's first public page.
  private final case class Sources(server: Fingerprint, page: Fingerprint) derives CanEqual

  private object Sources:
    def of(app: BuiltApp): Sources = Sources(app.server.sources, app.page.sources)

  private enum Request derives CanEqual:
    case Missing
    case Pending(sources: Sources)
    case Answered(sources: Sources)

    def isFor(wanted: Sources): Boolean = this match
      case Missing => false
      case Pending(sources) => sources == wanted
      case Answered(sources) => sources == wanted

  private final case class State(request: Request, servedPage: Option[Fingerprint]):
    // Building the sources again would give the same answer.
    def covers(sources: Sources): Boolean =
      request.isFor(sources) || servedPage.contains(sources.page)

    def keepingOnly(sources: Sources): State =
      State(
        if request.isFor(sources) then request else Request.Missing,
        servedPage.filter(_ == sources.page)
      )
