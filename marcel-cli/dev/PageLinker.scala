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

/** Links the page's compiled code to one script. It keeps the linked libraries in memory, so only
  * the first link is slow.
  */
final class PageLinker:
  private given ExecutionContext = ExecutionContext.global

  // Matches the js/project.scala template.
  private val linker = StandardImpl.clearableLinker(
    StandardConfig()
      .withSemantics(Semantics.Defaults)
      .withESFeatures(_.withESVersion(ESVersion.ES2018))
      .withSourceMap(false)
  )
  private val libraries: IRFileCache.Cache = StandardImpl.irFileCache().newCache

  /** Writes the script to `<directory>/main.js`. */
  def link(classpath: List[Path], directory: Path): Either[String, Path] =
    val errors = LinkerErrors()
    val linked = for
      (containers, _) <- PathIRContainer.fromClasspath(classpath)
      files <- libraries.cached(containers)
      _ <- linker.link(files, Nil, PathOutputDirectory(directory), errors)
    yield directory.resolve("main.js")
    try
      val _ = Files.createDirectories(directory)
      Right(Await.result(linked, Duration.Inf))
    catch
      case NonFatal(error) =>
        // A linker that failed half way must not be reused.
        linker.clear()
        Left((errors.messages :+ Option(error.getMessage).getOrElse(error.toString)).mkString("\n"))

private final class LinkerErrors extends Logger:
  private val logged = ConcurrentLinkedQueue[String]()

  def messages: List[String] = logged.asScala.toList

  def log(level: Level, message: => String): Unit =
    if level == Level.Error then
      val _ = logged.add(message)

  def trace(error: => Throwable): Unit = ()
