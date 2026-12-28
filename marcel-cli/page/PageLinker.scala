package marcel.cli.page

import org.scalajs.linker.interface.{ESVersion, IRFileCache, Semantics, StandardConfig}
import org.scalajs.linker.{PathIRContainer, PathOutputDirectory, StandardImpl}
import org.scalajs.logging.{Level, Logger}

import java.nio.file.{Files, Path}
import java.util.concurrent.ConcurrentLinkedQueue
import scala.annotation.nowarn
import scala.concurrent.duration.Duration
import scala.concurrent.{Await, ExecutionContext}
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** Links the page to one script. Reuse one instance: its first link is slow. `command` is the one
  * the person ran, which the advice about memory names.
  */
final class PageLinker(config: StandardConfig, command: String):
  private given ExecutionContext = PageLinker.endingOn { error =>
    System.err.println(
      s"[$command] linking the page failed with $error. " +
        s"More memory may help, for example: MARCEL_CLI_HEAP=4g $command"
    )
    sys.exit(1)
  }

  private val linker = StandardImpl.clearableLinker(config)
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
  private[page] def endingOn(end: Throwable => Unit): ExecutionContext =
    ExecutionContext.fromExecutor(task =>
      ExecutionContext.global.execute { () =>
        try task.run()
        catch case error if !NonFatal(error) => end(error)
      }
    )

  /** Links fast, for `marcel dev`. */
  val DevelopmentConfig: StandardConfig = StandardConfig()
    .withSemantics(Semantics.Defaults)
    .withESFeatures(_.withESVersion(ESVersion.ES2018))
    .withSourceMap(false)

  /** Links the smallest script, for a build, which starts with `header`. */
  // Without this deprecated compiler the script is much bigger.
  @nowarn("msg=Google Closure Compiler is deprecated")
  def releaseConfig(header: String): StandardConfig = DevelopmentConfig
    .withSemantics(Semantics.Defaults.optimized)
    // Classes and lets take fewer bytes than what replaces them.
    .withESFeatures(_.withAvoidClasses(false).withAvoidLetsAndConsts(false))
    .withClosureCompiler(true)
    .withMinify(true)
    .withJSHeader(header)

private final class LinkerErrors extends Logger:
  private val logged = ConcurrentLinkedQueue[String]()

  def messages: List[String] = logged.asScala.toList

  def log(level: Level, message: => String): Unit =
    if level == Level.Error then
      val _ = logged.add(message)

  def trace(error: => Throwable): Unit = ()
