package marcel.cli.scaffold

import marcel.server.FrameworkVersion
import marcel.cli.inspection.AppWorkspace
import marcel.cli.scaffold.FrameworkJars.VersionKind
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.attribute.{BasicFileAttributes, FileTime}
import java.nio.file.{FileVisitResult, Files, Path, SimpleFileVisitor, StandardOpenOption}
import java.util.zip.{ZipEntry, ZipOutputStream}
import scala.concurrent.duration.*
import scala.util.Using

/** Packages the framework as the build scripts do and reads the version out. */
final class FrameworkVersionResourceSpec extends FunSuite:
  override val munitTimeout: Duration = 20.minutes

  private val repository = Path.of(".").toAbsolutePath.normalize
  private val framework = repository.resolve("framework")

  private def workDirectory(): Path = Files.createTempDirectory("framework-version-spec")

  private def releaseFromVersionFile: FrameworkVersion.Release =
    FrameworkVersion
      .parseRelease(Files.readString(framework.resolve("version.txt")).trim)
      .getOrElse(fail("framework/version.txt is not MAJOR.MINOR.PATCH"))

  private def versionIn(jar: Path): FrameworkVersion =
    FrameworkVersion.readFromJar(jar).getOrElse(fail(s"$jar carries no framework version"))

  private def devVersionOf(jar: Path): FrameworkVersion.Dev =
    versionIn(jar) match
      case dev: FrameworkVersion.Dev => dev
      case other => fail(s"$jar carries ${other.text}, not a dev version")

  test("a local jvm build carries the dev version of version.txt") {
    assertEquals(devVersionOf(FrameworkJars.jvmJar).release, releaseFromVersionFile)
  }

  test("a local js build carries the same dev version as the jvm build") {
    assertEquals(versionIn(FrameworkJars.jsJar), versionIn(FrameworkJars.jvmJar))
  }

  test("a release build carries exactly version.txt") {
    val jar =
      FrameworkJars.packageFramework("jvm", VersionKind.Release, workDirectory().resolve("fw.jar"))

    assertEquals(versionIn(jar), releaseFromVersionFile)
    assertEquals(FrameworkJars.runVersionTool("verify", "--release", jar.toString)._1, 0)
  }

  test("verify fails for a jar without the resource") {
    val jar = workDirectory().resolve("empty.jar")
    Using.resource(ZipOutputStream(Files.newOutputStream(jar))) { zip =>
      zip.putNextEntry(ZipEntry("marcel/Other.class"))
      zip.closeEntry()
    }

    val (status, message) = FrameworkJars.runVersionTool("verify", "--dev", jar.toString)

    assertNotEquals(status, 0)
    assert(message.contains("does not carry marcel/framework-version.txt"), message)
  }

  test("verify fails for a jar built as the other kind") {
    val (status, message) =
      FrameworkJars.runVersionTool("verify", "--release", FrameworkJars.jvmJar.toString)

    assertNotEquals(status, 0)
    assert(message.contains(s"expected '${releaseFromVersionFile.text}'"), message)
  }

  test("an app assembly built against the framework carries its resource") {
    val app = workDirectory()
    Files.writeString(
      app.resolve("project.scala"),
      s"""//> using scala 3.9.0
         |//> using jar "${FrameworkJars.jvmJar}"
         |""".stripMargin
    )
    Files.writeString(app.resolve("Main.scala"), "@main def run(): Unit = ()\n")
    val assembly = app.resolve("app.jar")
    val process = ProcessBuilder(
      "scala-cli",
      "--power",
      "package",
      app.toString,
      AppWorkspace.bloopHeapOpt,
      "--assembly",
      "--preamble=false",
      "--main-class",
      "run",
      "--force",
      "-o",
      assembly.toString
    ).redirectErrorStream(true).start()
    val output = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    assertEquals(process.waitFor(), 0, output)

    assertEquals(versionIn(assembly), versionIn(FrameworkJars.jvmJar))
  }

  private def copiedFrameworkInputs(): Path =
    val copy = workDirectory().resolve("framework")
    val (_, inputs) = FrameworkJars.runVersionTool("inputs")
    inputs.linesIterator.foreach { input =>
      val target = copy.resolve(input).normalize
      Files.createDirectories(target.getParent)
      copyWithoutBuildOutput(framework.resolve(input).normalize, target)
    }
    Files.copy(framework.resolve("version.txt"), copy.resolve("version.txt"))
    copy

  // A running sbt may be writing under target/.
  private def copyWithoutBuildOutput(source: Path, target: Path): Unit =
    Files.walkFileTree(
      source,
      new SimpleFileVisitor[Path]:
        override def preVisitDirectory(
            directory: Path,
            attributes: BasicFileAttributes
        ): FileVisitResult =
          if directory.getFileName.toString == "target" then FileVisitResult.SKIP_SUBTREE
          else
            Files.createDirectories(target.resolve(source.relativize(directory).toString))
            FileVisitResult.CONTINUE

        override def visitFile(file: Path, attributes: BasicFileAttributes): FileVisitResult =
          Files.copy(file, target.resolve(source.relativize(file).toString))
          FileVisitResult.CONTINUE
    ): Unit

  private def runCopiedTool(copy: Path, arguments: String*): (Int, String) =
    val process =
      ProcessBuilder(
        ("bash" +: copy.resolve("scripts/framework-version.sh").toString +: arguments)*
      )
        .redirectErrorStream(true)
        .start()
    val output = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8).trim
    (process.waitFor(), output)

  private def devVersionIn(copy: Path): String =
    val (status, output) = runCopiedTool(copy, "print", "--dev")
    assertEquals(status, 0, output)
    output

  test("equal sources give the same dev version wherever they live") {
    val first = copiedFrameworkInputs()
    val second = copiedFrameworkInputs()
    Files.setLastModifiedTime(second.resolve("../project/plugins.sbt"), FileTime.fromMillis(0))

    assertEquals(devVersionIn(first), devVersionIn(second))
    assertEquals(devVersionIn(first), FrameworkJars.runVersionTool("print", "--dev")._2)
  }

  test("a changed input, tailwind config or generator included, changes the dev version") {
    val unchanged = devVersionIn(copiedFrameworkInputs())
    val inputs = FrameworkJars.runVersionTool("inputs")._2.linesIterator.toList
    val changedFiles = List(
      "../project/FrameworkBuild.scala",
      "../project/plugins.sbt",
      "../.jvmopts",
      "shared/core/ids.scala",
      ".skeleton/tailwind.config.js"
    )

    assert(inputs.contains(".skeleton/tailwind.config.js"), inputs.toString)
    assert(inputs.contains("scripts/framework-version.sh"), inputs.toString)
    (changedFiles :+ "scripts/framework-version.sh").foreach { input =>
      val copy = copiedFrameworkInputs()
      Files.writeString(copy.resolve(input), "\n# changed\n", StandardOpenOption.APPEND)
      assertNotEquals(devVersionIn(copy), unchanged, input)
    }
  }

  test("build output under target does not change the dev version") {
    val unchanged = devVersionIn(copiedFrameworkInputs())
    val copy = copiedFrameworkInputs()
    Files.createDirectories(copy.resolve("../project/target"))
    Files.writeString(copy.resolve("../project/target/output.txt"), "compiled\n")

    assertEquals(devVersionIn(copy), unchanged)
  }

  test("a Metals-generated build file does not change the dev version") {
    val unchanged = devVersionIn(copiedFrameworkInputs())
    val copy = copiedFrameworkInputs()
    Files.writeString(copy.resolve("../project/metals.sbt"), "addSbtPlugin(\"x\" % \"y\" % \"1\")")

    assertEquals(devVersionIn(copy), unchanged)
  }

  test("a malformed version.txt or a missing input fails instead of printing") {
    val badVersion = copiedFrameworkInputs()
    Files.writeString(badVersion.resolve("version.txt"), "44.1\n")
    val missingInput = copiedFrameworkInputs()
    Files.delete(missingInput.resolve(".skeleton/tailwind.config.js"))

    List(badVersion, missingInput).foreach { copy =>
      val (status, output) = runCopiedTool(copy, "print", "--dev")
      assertNotEquals(status, 0, output)
    }
  }
