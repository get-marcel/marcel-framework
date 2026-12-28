package marcel.cli.dev

import cats.data.NonEmptyList
import cats.syntax.all.*
import marcel.cli.compile.{Platform, ScalaCliCompiler}
import marcel.cli.page.PageLinker
import marcel.cli.workspace.WorkspaceLayout

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.{Callable, Executors, Future}
import scala.util.Using

final case class BuiltPart[A](sources: Fingerprint, output: A)

final case class BuiltApp(
    server: BuiltPart[List[Path]],
    page: BuiltPart[Path],
    style: BuiltPart[Path]
)

/** The newest build of each part, reused while its sources stay the same. */
final case class BuiltParts(
    server: Option[BuiltPart[List[Path]]] = None,
    page: Option[BuiltPart[Path]] = None,
    style: Option[BuiltPart[Path]] = None
)

/** Rebuilds only the parts whose sources changed. */
final class DevBuild(
    workspace: WorkspaceLayout,
    directory: DevDirectory,
    tailwindScript: Path,
    tailwindConfig: Path
):
  private val pageLinker = PageLinker(PageLinker.DevelopmentConfig, "marcel dev", largerHeap = "2g")

  def update(
      snapshot: SourceSnapshot,
      previous: BuiltParts
  ): (BuiltParts, Either[NonEmptyList[DevProblem], BuiltApp]) =
    Using.resource(Executors.newVirtualThreadPerTaskExecutor()) { executor =>
      def start[A](part: BuildPart, built: Option[BuiltPart[A]])(
          build: => Either[DevProblem, A]
      ): Future[Either[DevProblem, BuiltPart[A]]] =
        val sources = snapshot.fingerprintOf(part)
        val task: Callable[Either[DevProblem, BuiltPart[A]]] = () =>
          built
            .filter(_.sources == sources)
            .fold(build.map(BuiltPart(sources, _)))(Right(_))
        executor.submit(task)
      val buildingServer = start(BuildPart.Server, previous.server)(compileServer())
      val buildingPage = start(BuildPart.Page, previous.page)(buildPage())
      val buildingStyle = start(BuildPart.Style, previous.style)(buildStyle())
      val server = buildingServer.get()
      val page = buildingPage.get()
      val style = buildingStyle.get()
      val parts = BuiltParts(
        server.toOption.orElse(previous.server),
        page.toOption.orElse(previous.page),
        style.toOption.orElse(previous.style)
      )
      val app =
        (server.toEitherNel, page.toEitherNel, style.toEitherNel).parMapN(BuiltApp(_, _, _))
      parts -> app.left.map(CompilerLog.withoutRepeats)
    }

  private def compileServer(): Either[DevProblem, List[Path]] =
    compile(Platform.Jvm, freshDirectory("server"), DevStep.CompileServer)

  private def buildPage(): Either[DevProblem, Path] =
    val classes = freshDirectory("page")
    val script = directory.build.resolve("app.js")
    try
      for
        classpath <- compile(Platform.ScalaJs, classes, DevStep.BuildPage)
        linked <- pageLinker
          .link(classpath, directory.build.resolve("linked"))
          .left
          .map(DevProblem(DevStep.BuildPage, _))
      yield Files.writeString(script, ReloadScript.prependedTo(Files.readString(linked)))
    finally ScalaCliCompiler.cleanupBestEffort(classes)

  private def compile(
      platform: Platform,
      classes: Path,
      step: DevStep
  ): Either[DevProblem, List[Path]] =
    ScalaCliCompiler
      .compileInto(workspace, platform, classes)
      .map(output =>
        // scala-cli rewrites its own class directory under a running app.
        val libraries = output.classpath.filterNot(_.startsWith(workspace.resolve(".scala-build")))
        classes :: libraries
      )
      .left
      .map {
        case ScalaCliCompiler.Failure.SourcesRejected(log) =>
          val blamed = if CompilerLog.blamesSource(log) then step else DevStep.RunBuild
          DevProblem(blamed, CompilerLog.findings(log))
        case ScalaCliCompiler.Failure.DestinationUnavailable(reason) =>
          DevProblem(DevStep.RunBuild, reason)
        case ScalaCliCompiler.Failure.CompilerUnavailable(reason) =>
          DevProblem(DevStep.RunBuild, reason)
      }

  private def buildStyle(): Either[DevProblem, Path] =
    val output = directory.build.resolve("app.css")
    val process = ProcessBuilder(
      "bash",
      tailwindScript.toString,
      "-i",
      BuildPart.StyleSource,
      "-o",
      output.toString,
      "-c",
      tailwindConfig.toString
    ).directory(workspace.root.toFile).redirectErrorStream(true).start()
    process.getOutputStream.close()
    val log = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    process.waitFor() match
      case 0 => Right(output)
      case DevBuild.TailwindRejects =>
        Left(DevProblem(DevStep.BuildStyle, CompilerLog.findings(log)))
      case _ => Left(DevProblem(DevStep.RunBuild, CompilerLog.findings(log)))

  /** Deletes the server classes that `app`, the one running, does not use. */
  def deleteUnused(app: BuiltApp): Unit =
    val inUse = app.server.output.toSet
    Using
      .resource(Files.list(directory.build))(
        _.filter(path =>
          path.getFileName.toString.startsWith("server-") && !inUse.contains(path)
        ).toList
      )
      .forEach(ScalaCliCompiler.cleanupBestEffort(_))

  private def freshDirectory(name: String): Path =
    Files.createTempDirectory(Files.createDirectories(directory.build), s"$name-")

object DevBuild:
  // Any other code comes from the script or its download.
  private val TailwindRejects = 1
