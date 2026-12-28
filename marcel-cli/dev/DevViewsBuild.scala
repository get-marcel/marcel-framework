package marcel.cli.dev

import marcel.cli.compile.ScalaCliCompiler
import marcel.cli.env.CliEnv
import marcel.cli.workspace.WorkspaceLayout
import marcel.server.ViewsPackager

import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicReference

/** Compiles an app's views for the JVM, as a production build does.
  *
  * @param scratch
  *   kept between builds, so that each compiles only what changed
  */
final class DevViewsBuild(workspace: WorkspaceLayout, scratch: Path, compileScript: Path):
  import DevViewsBuild.*

  private val classes = scratch.resolve("classes")
  private val describesPagesAnswer = AtomicReference(Option.empty[BuiltPart[Boolean]])

  /** The jar with the views, or none when `app` describes no public page. */
  def jarOf(app: BuiltApp): Either[String, Option[Path]] =
    val serverClasspath = app.server.output
    describesPages(app.server).flatMap {
      case false => Right(None)
      case true =>
        compile(serverClasspath).map { classpath =>
          val jar = scratch.resolve("views.jar")
          ViewsPackager.writeViews(classes, classpath, serverClasspath, jar)
          Some(jar)
        }
    }

  private def describesPages(server: BuiltPart[List[Path]]): Either[String, Boolean] =
    describesPagesAnswer.get.filter(_.sources == server.sources) match
      case Some(known) => Right(known.output)
      case None =>
        askWhetherDescribesPages(server.output).map { answer =>
          describesPagesAnswer.set(Some(BuiltPart(server.sources, answer)))
          answer
        }

  private def askWhetherDescribesPages(serverClasspath: List[Path]): Either[String, Boolean] =
    val _ = Files.createDirectories(scratch)
    val log = scratch.resolve("described-pages.log")
    val process = ProcessBuilder(
      "java",
      "-XX:TieredStopAtLevel=1",
      "-cp",
      joined(serverClasspath),
      PagesPrinter
    ).redirectError(log.toFile).start()
    val output = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    val exitCode = process.waitFor()
    output.linesIterator.toList.lastOption.filter(_ => exitCode == 0) match
      case Some("true") => Right(true)
      case Some("false") => Right(false)
      case _ =>
        Left(
          s"cannot tell whether the app describes pages (exit code $exitCode):\n" +
            (output + Files.readString(log)).trim
        )

  private def compile(serverClasspath: List[Path]): Either[String, List[Path]] =
    val _ = Files.createDirectories(scratch)
    ScalaCliCompiler.cleanupBestEffort(classes)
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
    if process.waitFor() == 0 then Right(classpath.split(File.pathSeparator).toList.map(Path.of(_)))
    else Left(CompilerLog.findings(ScalaCliCompiler.stripAnsiEscapes(Files.readString(log))))

object DevViewsBuild:
  private val PagesPrinter = "marcel.server.DescribedPagesPrinter"

  private def joined(classpath: List[Path]): String = classpath.mkString(File.pathSeparator)
