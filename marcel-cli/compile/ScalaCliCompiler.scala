package marcel.cli.compile

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.UUID
import marcel.cli.env.*
import marcel.cli.workspace.*
import scala.util.control.NonFatal

enum Platform(val cliName: String, val sourceRoot: SourceRoot):
  case Jvm extends Platform("jvm", SourceRoot.Jvm)
  case ScalaJs extends Platform("scala-js", SourceRoot.Js)

private[cli] object ScalaCliCompiler:
  final case class Output(classpath: List[Path], tastyFiles: List[Path])

  enum Failure:
    case SourcesRejected(log: String)
    case DestinationUnavailable(reason: String)
    case CompilerUnavailable(reason: String)

  def withCompiled[A](workspace: WorkspaceLayout, platform: Platform)(
      use: Output => A
  ): Either[Failure, A] =
    val destination = workspace.compileOutputs
      .resolve(s"${platform.cliName}-${UUID.randomUUID().toString.take(8)}")
    try compileInto(workspace, platform, destination).map(use)
    finally cleanupBestEffort(destination)

  /** Compiles and leaves the classes in `destination`, which the caller owns. */
  def compileInto(
      workspace: WorkspaceLayout,
      platform: Platform,
      destination: Path
  ): Either[Failure, Output] =
    val sharedDirectory = SourceRoot.Shared.directory
    val inputs = List(WorkspaceLayout.ProjectFile, sharedDirectory, platform.sourceRoot.directory)
      .filter(input => Files.exists(workspace.resolve(input)))
    if !inputs.contains(sharedDirectory) then
      Left(Failure.SourcesRejected("shared source directory not found"))
    else
      val command = List("scala-cli", "--power", "compile") ++ inputs ++ List(
        s"--bloop-java-opt=-Xmx${CliEnv.bloopHeap()}",
        "--platform",
        platform.cliName,
        "--scalac-option",
        "-Wconf:any:error",
        "--destination",
        destination.toString,
        "--print-class-path",
        "--quiet",
        "--suppress-outdated-dependency-warning",
        "--suppress-experimental-feature-warning",
        "--suppress-directives-in-multiple-files-warning"
      )
      for
        _ <- createDestination(destination)
        (exitCode, log) <- runToCompletion(workspace, command)
        _ <- Either.cond(exitCode == 0, (), Failure.SourcesRejected(stripAnsiEscapes(log)))
        output <- compiledOutput(destination, log)
      yield output

  private def compiledOutput(destination: Path, log: String): Either[Failure, Output] =
    try
      if !Files.isDirectory(destination) then
        Left(Failure.DestinationUnavailable(s"cannot read $destination: $destination"))
      else
        Right(
          Output(
            extractClasspath(log).map(Path.of(_)),
            WorkspaceLayout
              .filesUnder(destination)
              .filter(_.getFileName.toString.endsWith(".tasty"))
          )
        )
    catch
      case NonFatal(error) =>
        Left(Failure.DestinationUnavailable(s"cannot read $destination: ${error.getMessage}"))

  private def createDestination(destination: Path): Either[Failure, Unit] =
    try
      val _ = Files.createDirectories(destination)
      Right(())
    catch
      case NonFatal(error) =>
        Left(Failure.DestinationUnavailable(s"cannot create $destination: ${error.getMessage}"))

  private def runToCompletion(
      workspace: WorkspaceLayout,
      command: List[String]
  ): Either[Failure, (Int, String)] =
    try
      val process =
        new ProcessBuilder(command*)
          .directory(workspace.root.toFile)
          .redirectErrorStream(true)
          .start()
      try
        val log = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
        Right(process.waitFor() -> log)
      finally
        if process.isAlive then
          val _ = process.destroyForcibly()
    catch
      case NonFatal(error) =>
        Left(Failure.CompilerUnavailable(s"failed to invoke scala-cli: ${error.getMessage}"))

  private val AnsiEscape = "\u001b\\[[0-9;?]*[ -/]*[@-~]".r

  /** Remove ANSI colors from piped scala-cli output. */
  def stripAnsiEscapes(text: String): String = AnsiEscape.replaceAllIn(text, "")

  private def extractClasspath(log: String): List[String] =
    log.linesIterator
      .map(line => stripAnsiEscapes(line).trim)
      .filter(line => line.contains(java.io.File.pathSeparator) && !line.startsWith("["))
      .map(_.split(java.io.File.pathSeparator).toList.filter(_.nonEmpty))
      .filter(parts => parts.nonEmpty && parts.forall(value => Files.exists(Path.of(value))))
      .toList
      .lastOption
      .getOrElse(Nil)

  def cleanupBestEffort(destination: Path): Unit =
    try deleteRecursively(destination)
    catch case NonFatal(_) => ()

  private def deleteRecursively(root: Path): Unit =
    if Files.exists(root) then
      val stream = Files.walk(root)
      try
        stream.sorted(java.util.Comparator.reverseOrder()).forEach(Files.deleteIfExists(_))
      finally stream.close()
