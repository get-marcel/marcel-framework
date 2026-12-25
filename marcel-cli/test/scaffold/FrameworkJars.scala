package marcel.cli.scaffold

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

object FrameworkJars:
  private val repository = Path.of(".").toAbsolutePath.normalize
  private val framework = repository.resolve("framework")
  private val ensuredJvmJar = repository.resolve("marcel-cli/.lib/marcel-framework-jvm.jar")

  private lazy val artifacts: Path =
    val directory = Files.createTempDirectory("marcel-scaffold-framework")
    Runtime.getRuntime.addShutdownHook(Thread(() => deleteTree(directory)))
    directory

  lazy val jvmJar: Path =
    if Files.isRegularFile(ensuredJvmJar) then ensuredJvmJar
    else packageFramework("jvm", VersionKind.Dev, artifacts.resolve("marcel-framework-jvm.jar"))

  lazy val jsJar: Path =
    packageFramework("js", VersionKind.Dev, artifacts.resolve("marcel-framework-js.jar"))

  private lazy val devPublication: Unit =
    val (status, output) = runVersionTool("publish", VersionKind.Dev.flag, "--local")
    if status != 0 then
      throw IllegalStateException(s"framework publish to ivy-local failed:\n$output")

  def renderDevProject(workspace: Path): Unit =
    devPublication
    val (status, output) = runVersionTool("render", VersionKind.Dev.flag, workspace.toString)
    if status != 0 then throw IllegalStateException(s"app project render failed:\n$output")

  enum VersionKind(val flag: String):
    case Release extends VersionKind("--release")
    case Dev extends VersionKind("--dev")

  val versionTool: Path = framework.resolve("scripts/framework-version.sh")

  def runVersionTool(arguments: String*): (Int, String) =
    runScript(versionTool, Map.empty, arguments*)

  def runScript(
      script: Path,
      environment: Map[String, String],
      arguments: String*
  ): (Int, String) =
    val process = ProcessBuilder(("bash" +: script.toString +: arguments)*)
      .directory(framework.toFile)
      .redirectErrorStream(true)
    environment.foreach((name, value) => process.environment().put(name, value): Unit)
    val started = process.start()
    val output = String(started.getInputStream.readAllBytes(), StandardCharsets.UTF_8).trim
    (started.waitFor(), output)

  def packageFramework(platform: String, versionKind: VersionKind, output: Path): Path =
    val (status, captured) =
      runVersionTool("package", platform, versionKind.flag, output.toString)
    if status != 0 then
      throw IllegalStateException(s"framework $platform package failed:\n$captured")
    output

  def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      val stream = Files.walk(root)
      try stream.sorted(Ordering[Path].reverse).forEach(path => Files.deleteIfExists(path): Unit)
      finally stream.close()
