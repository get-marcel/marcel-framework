package marcel.cli.dev

import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.concurrent.Executors
import scala.util.control.NonFatal

/** The views the development server draws public pages with. They build after the app is ready, so
  * no save waits for them; until then the browser draws those pages.
  *
  * @param build
  *   writes a jar with the views of an app, or none when it describes no page
  * @param savedSources
  *   the sources of the page as they are on disk
  */
final class DevViews(
    viewsJar: Path,
    build: BuiltApp => Either[String, Option[Path]],
    savedSources: () => Fingerprint
):
  import DevViews.*

  private val builder = Executors.newSingleThreadExecutor(Thread.ofVirtual().factory())
  // Both are read and written under this object's monitor.
  private var wanted = Option.empty[Sources]
  private var served = Option.empty[Fingerprint]

  /** Call before serving `app`: views of other sources would show an earlier page. */
  def withdrawUnlessFrom(app: BuiltApp): Unit = synchronized {
    if !wanted.contains(Sources.of(app)) then wanted = None
    if !served.contains(app.page.sources) then
      served = None
      val _ = Files.deleteIfExists(viewsJar)
  }

  /** Builds the views of `app` in the background, unless a newer app replaces it. */
  def buildAfterwards(app: BuiltApp)(say: String => Unit): Unit = synchronized {
    val sources = Sources.of(app)
    if !wanted.contains(sources) then
      wanted = Some(sources)
      builder.execute(() => if needsBuild(sources) then buildViews(app, sources, say))
  }

  private def needsBuild(sources: Sources): Boolean = synchronized {
    wanted.contains(sources) && !served.contains(sources.page)
  }

  private def buildViews(app: BuiltApp, sources: Sources, say: String => Unit): Unit =
    val built =
      try build(app)
      catch case NonFatal(error) => Left(error.toString)
    val isCurrent = savedSources() == sources.page
    synchronized {
      if wanted.contains(sources) then
        // The build may have read a newer save, so these sources need another one.
        if !isCurrent then wanted = None
        else
          built match
            case Right(jar) => jar.foreach(serve(_, sources.page))
            case Left(reason) =>
              say(s"the browser draws the public pages, not the server:\n$reason")
    }

  private def serve(jar: Path, page: Fingerprint): Unit =
    val _ = Files.move(jar, viewsJar, StandardCopyOption.ATOMIC_MOVE)
    served = Some(page)

object DevViews:
  /** What the views of an app depend on; a server change can describe its first public page. */
  private final case class Sources(server: Fingerprint, page: Fingerprint) derives CanEqual

  private object Sources:
    def of(app: BuiltApp): Sources = Sources(app.server.sources, app.page.sources)
