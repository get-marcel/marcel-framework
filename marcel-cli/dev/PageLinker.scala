package marcel.cli.dev

import org.scalajs.linker.interface.{ESVersion, IRFileCache, Semantics, StandardConfig}
import org.scalajs.linker.{PathIRContainer, PathOutputDirectory, StandardImpl}
import org.scalajs.logging.{Level, Logger}

import java.nio.file.{Files, Path}
import java.util.concurrent.ConcurrentLinkedQueue
import scala.concurrent.duration.Duration
import scala.concurrent.{Await, ExecutionContext}
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** Links the page to one script. Reuse one instance: its first link is slow. */
final class PageLinker:
  private given ExecutionContext = PageLinker.endingOn { error =>
    System.err.println(
      s"[marcel dev] linking the page failed with $error. " +
        "More memory may help, for example: MARCEL_CLI_HEAP=2g marcel dev"
    )
    sys.exit(1)
  }

  private val linker = StandardImpl.clearableLinker(PageLinker.Config)
  private val libraries: IRFileCache.Cache = StandardImpl.irFileCache().newCache

  /** Writes the script to a file in `directory`, which it answers. */
  def link(classpath: List[Path], directory: Path): Either[String, Path] =
    val errors = LinkerErrors()
    val linked = for
      (containers, _) <- PathIRContainer.fromClasspath(classpath)
      files <- libraries.cached(containers)
      report <- linker.link(files, Nil, PathOutputDirectory(directory), errors)
    yield report.publicModules.headOption
      .map(module => directory.resolve(module.jsFileName))
      .toRight(PageLinker.NoExport)
    try
      val _ = Files.createDirectories(directory)
      Await.result(linked, Duration.Inf)
    catch
      case NonFatal(error) =>
        // A linker that failed half way must not be reused.
        linker.clear()
        Left((errors.messages :+ Option(error.getMessage).getOrElse(error.toString)).mkString("\n"))

object PageLinker:
  private val NoExport =
    "The page exports nothing. js/App.scala needs an object with @JSExportTopLevel."

  // A Future whose body throws a fatal error never completes.
  private[dev] def endingOn(end: Throwable => Unit): ExecutionContext =
    ExecutionContext.fromExecutor(task =>
      ExecutionContext.global.execute { () =>
        try task.run()
        catch case error if !NonFatal(error) => end(error)
      }
    )

  private[dev] val Config: StandardConfig = StandardConfig()
    .withSemantics(Semantics.Defaults)
    .withESFeatures(_.withESVersion(ESVersion.ES2018))
    .withSourceMap(false)

private final class LinkerErrors extends Logger:
  private val logged = ConcurrentLinkedQueue[String]()

  def messages: List[String] = logged.asScala.toList

  def log(level: Level, message: => String): Unit =
    if level == Level.Error then
      val _ = logged.add(message)

  def trace(error: => Throwable): Unit = ()
