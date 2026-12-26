package marcel.cli.dev

import marcel.cli.compile.{Platform, ScalaCliCompiler}
import marcel.cli.workspace.WorkspaceLayout

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.{Callable, Executors, Future}
import scala.util.Using

/** A built part of the app and the sources it was built from. */
final case class Built[A](sources: Fingerprint, output: A)

/** The app built from one snapshot. */
final case class BuiltApp(serverClasspath: List[Path], pageScript: Path, stylesheet: Path)

/** The newest build of each part, reused while its sources stay the same. */
final case class BuiltParts(
    server: Option[Built[List[Path]]] = None,
    page: Option[Built[Path]] = None,
    style: Option[Built[Path]] = None
)

/** Builds the parts of the app whose sources changed, all at the same time. */
final class DevBuild(
    workspace: WorkspaceLayout,
    directory: DevDirectory,
    tailwindScript: Path,
    tailwindConfig: Path
):
  private val pageLinker = PageLinker()

  def update(
      snapshot: SourceSnapshot,
      previous: BuiltParts
  ): (BuiltParts, Either[List[DevProblem], BuiltApp]) =
    Using.resource(Executors.newVirtualThreadPerTaskExecutor()) { executor =>
      def start[A](part: BuildPart, built: Option[Built[A]])(
          build: => Either[DevProblem, A]
      ): Future[Either[DevProblem, Built[A]]] =
        val sources = snapshot.fingerprintOf(part)
        val task: Callable[Either[DevProblem, Built[A]]] = () =>
          built
            .filter(_.sources == sources)
            .fold(build.map(Built(sources, _)))(Right(_))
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
      val problems = List(server, page, style).flatMap(_.left.toOption)
      val app = for
        newServer <- server
        newPage <- page
        newStyle <- style
      yield BuiltApp(newServer.output, newPage.output, newStyle.output)
      parts -> app.left.map(_ => CompilerLog.withoutRepeats(problems))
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
          DevProblem(step, CompilerLog.findings(log))
        case ScalaCliCompiler.Failure.DestinationUnavailable(reason) => DevProblem(step, reason)
        case ScalaCliCompiler.Failure.CompilerUnavailable(reason) => DevProblem(step, reason)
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
    Either.cond(
      process.waitFor() == 0,
      output,
      DevProblem(DevStep.BuildStyle, CompilerLog.findings(log))
    )

  /** Deletes the classes no app runs any more. */
  def deleteUnused(app: BuiltApp): Unit =
    val inUse = app.serverClasspath.toSet
    Using
      .resource(Files.list(directory.build))(
        _.filter(path =>
          path.getFileName.toString.startsWith("server-") && !inUse.contains(path)
        ).toList
      )
      .forEach(ScalaCliCompiler.cleanupBestEffort(_))

  private def freshDirectory(name: String): Path =
    Files.createTempDirectory(Files.createDirectories(directory.build), s"$name-")
