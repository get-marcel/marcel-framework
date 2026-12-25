package marcel.test

import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

class AppProjectCompilerOptionsSpec extends FunSuite:

  private val repoRoot: Path =
    val workingDirectory = Paths.get("").toAbsolutePath
    if Files.exists(workingDirectory.resolve("build.sbt")) then workingDirectory
    else fail(s"could not resolve repo root from cwd=$workingDirectory")

  private val OptionsDirective = """//> using options (.*)""".r
  private val QuotedOption = """"([^"]+)"""".r

  private def compilerOptions(projectScala: String): List[String] =
    OptionsDirective
      .findFirstMatchIn(projectScala)
      .map(directive => QuotedOption.findAllMatchIn(directive.group(1)).map(_.group(1)).toList)
      .getOrElse(fail(s"no compiler options directive in:\n$projectScala"))

  private val testScopePins =
    List("framework/.skeleton/test/project.scala", "framework/.skeleton/test-js/project.scala")

  test("compiler options: every test scope pin carries the options of the app project template"):
    val templateOptions = compilerOptions(
      Files.readString(
        repoRoot.resolve("framework/app-project/project.scala.template"),
        StandardCharsets.UTF_8
      )
    )
    assert(templateOptions.nonEmpty)
    testScopePins.foreach { relativePath =>
      val pinnedProjectScala =
        Files.readString(repoRoot.resolve(relativePath), StandardCharsets.UTF_8)
      assertEquals(compilerOptions(pinnedProjectScala), templateOptions, relativePath)
    }
