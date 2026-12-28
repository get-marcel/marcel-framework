package marcel.cli.dev

import marcel.cli.compile.ScalaCliCompiler
import marcel.cli.env.CliEnv
import marcel.cli.workspace.WorkspaceLayout
import marcel.server.ViewsPackager

import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** Compiles an app's views for the JVM, as a production build does.
  *
  * @param scratch
  *   kept between builds, so that each compiles only what changed
  */
final class DevViewsBuild(workspace: WorkspaceLayout, scratch: Path, compileScript: Path):
  import DevViewsBuild.*

  private val classes = scratch.resolve("classes")

  /** The jar with the views, or none when `app` describes no public page. */
  def jarOf(app: BuiltApp): Either[String, Option[Path]] =
    val serverClasspath = app.server.output
    if !describesPages(serverClasspath) then Right(None)
    else
      compile(serverClasspath).map { classpath =>
        val jar = scratch.resolve("views.jar")
        ViewsPackager.writeViews(classes, classpath, serverClasspath, jar)
        Some(jar)
      }

  private def describesPages(serverClasspath: List[Path]): Boolean =
    val process = ProcessBuilder(
      "java",
      "-XX:TieredStopAtLevel=1",
      "-cp",
      joined(serverClasspath),
      PagesPrinter
    ).redirectError(ProcessBuilder.Redirect.DISCARD).start()
    val answer = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    process.waitFor() == 0 && answer.linesIterator.toList.lastOption.contains("true")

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
