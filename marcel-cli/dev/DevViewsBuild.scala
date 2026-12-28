package marcel.cli.dev

import marcel.cli.compile.ScalaCliCompiler
import marcel.cli.env.CliEnv
import marcel.cli.workspace.WorkspaceLayout
import marcel.server.ViewsPackager

import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicReference

/** Why the server has no views to draw pages with. */
enum ViewsFailure:
  /** Fails again until the app's sources change. */
  case Rejected(findings: String)
  case BuildUnavailable(reason: String)

  override def toString: String = this match
    case Rejected(findings) =>
      "the views do not compile for the server, so the browser draws the public pages and " +
        s"static pages do not open:\n$findings"
    case BuildUnavailable(reason) =>
      "the views for the server could not be built, so the browser draws the public pages " +
        s"and static pages do not open. The next save tries again:\n$reason"

/** Compiles an app's views for the JVM, as a production build does.
  *
  * @param scratch
  *   kept between builds, so that each compiles only what changed
  * @param removedVariables
  *   the environment variables that the app's classes must not see
  */
final class DevViewsBuild(
    workspace: WorkspaceLayout,
    scratch: Path,
    compileScript: Path,
    removedVariables: Set[String]
):
  import DevViewsBuild.*

  private val describesPagesAnswer = AtomicReference(Option.empty[BuiltPart[Boolean]])

  /** The jar with the views, or none when `app` describes no public page. */
  def jarOf(app: BuiltApp): Either[ViewsFailure, Option[Path]] =
    val serverClasspath = app.server.output
    describesPages(app.server).flatMap {
      case false => Right(None)
      case true =>
        // A compiler that outlived an earlier run may still write its classes.
        val classes = Files.createTempDirectory(scratch, "classes-")
        try
          compile(serverClasspath, classes).map { classpath =>
            val jar = scratch.resolve("views.jar")
            ViewsPackager.writeViews(classes, classpath, serverClasspath, jar)
            Some(jar)
          }
        finally ScalaCliCompiler.cleanupBestEffort(classes)
    }

  private def describesPages(server: BuiltPart[List[Path]]): Either[ViewsFailure, Boolean] =
    describesPagesAnswer.get.filter(_.sources == server.sources) match
      case Some(known) => Right(known.output)
      case None =>
        askWhetherDescribesPages(server.output).map { answer =>
          describesPagesAnswer.set(Some(BuiltPart(server.sources, answer)))
          answer
        }

  private def askWhetherDescribesPages(
      serverClasspath: List[Path]
  ): Either[ViewsFailure, Boolean] =
    val _ = Files.createDirectories(scratch)
    val log = scratch.resolve("described-pages.log")
    val command = ProcessBuilder(
      "java",
      "-XX:TieredStopAtLevel=1",
      "-cp",
      joined(serverClasspath),
      PagesPrinter
    ).redirectError(log.toFile)
    removedVariables.foreach(command.environment().remove)
    val process = command.start()
    val output = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    val exitCode = process.waitFor()
    output.linesIterator.toList.lastOption.filter(_ => exitCode == 0) match
      case Some("true") => Right(true)
      case Some("false") => Right(false)
      case _ =>
        Left(
          ViewsFailure.BuildUnavailable(
            s"cannot tell whether the app describes pages (exit code $exitCode):\n" +
              (output + Files.readString(log)).trim
          )
        )

  private def compile(
      serverClasspath: List[Path],
      classes: Path
  ): Either[ViewsFailure, List[Path]] =
    val log = scratch.resolve("compiler.log")
    val command = ProcessBuilder(
      "bash",
      compileScript.toString,
      workspace.root.toString,
      joined(serverClasspath),
      scratch.resolve("sources").toString,
      classes.toString
    ).redirectError(log.toFile)
    val _ = command.environment().put("MARCEL_BUILD_HEAP", CliEnv.bloopHeap())
    val process = command.start()
    val classpath = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8).trim
    process.waitFor() match
      case 0 => Right(classpath.split(File.pathSeparator).toList.map(Path.of(_)))
      case exitCode =>
        val output = Files.readString(log)
        val findings = CompilerLog.findings(output)
        // scala-cli fails a download with the exit code of a rejected source.
        val isRejected = exitCode == CompilerFails && CompilerLog.blamesSource(output)
        Left(
          if isRejected then ViewsFailure.Rejected(findings)
          else ViewsFailure.BuildUnavailable(findings)
        )

object DevViewsBuild:
  private val CompilerFails = 3
  private val PagesPrinter = "marcel.server.DescribedPagesPrinter"

  private def joined(classpath: List[Path]): String = classpath.mkString(File.pathSeparator)
