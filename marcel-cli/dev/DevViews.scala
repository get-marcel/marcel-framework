package marcel.cli.dev

import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.concurrent.Executors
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
    build: BuiltApp => Either[String, Option[Path]],
    savedPageSources: () => Fingerprint
):
  import DevViews.*

  private val builder = Executors.newSingleThreadExecutor(Thread.ofVirtual().factory())
  // Both are read and written under this object's monitor.
  private var requestedSources = Option.empty[Sources]
  private var servedPageSources = Option.empty[Fingerprint]

  /** Call before serving `app`: views of other sources would show an earlier page. */
  def withdrawUnlessFrom(app: BuiltApp): Unit = synchronized {
    if !requestedSources.contains(Sources.of(app)) then requestedSources = None
    if !servedPageSources.contains(app.page.sources) then
      servedPageSources = None
      val _ = Files.deleteIfExists(viewsJar)
  }

  /** Builds the views of `app` in the background, unless a newer app replaces it. */
  def buildAfterwards(app: BuiltApp)(say: String => Unit): Unit = synchronized {
    val sources = Sources.of(app)
    if !requestedSources.contains(sources) then
      requestedSources = Some(sources)
      builder.execute(() => if needsBuild(sources) then buildViews(app, sources, say))
  }

  private def needsBuild(sources: Sources): Boolean = synchronized {
    requestedSources.contains(sources) && !servedPageSources.contains(sources.page)
  }

  private def buildViews(app: BuiltApp, sources: Sources, say: String => Unit): Unit =
    val built =
      try build(app)
      catch case NonFatal(error) => Left(error.toString)
    synchronized {
      if requestedSources.contains(sources) then
        // The build may have read a newer save, so these sources need another one.
        if savedPageSources() != sources.page then requestedSources = None
        else
          built match
            case Right(jar) => jar.foreach(serve(_, sources.page))
            case Left(reason) =>
              say(s"the browser draws the public pages, not the server:\n$reason")
    }

  private def serve(jar: Path, page: Fingerprint): Unit =
    val _ = Files.move(jar, viewsJar, StandardCopyOption.ATOMIC_MOVE)
    servedPageSources = Some(page)

object DevViews:
  // A server change can describe an app's first public page.
  private final case class Sources(server: Fingerprint, page: Fingerprint) derives CanEqual

  private object Sources:
    def of(app: BuiltApp): Sources = Sources(app.server.sources, app.page.sources)
