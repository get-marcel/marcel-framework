package marcel.test

import marcel.test.ScalaProbeCompiler.compile
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

class PageRouteExhaustivenessSpec extends FunSuite:

  private val repoRoot: Path =
    val workingDirectory = Paths.get("").toAbsolutePath
    if Files.exists(workingDirectory.resolve("build.sbt")) then workingDirectory
    else fail(s"could not resolve repo root from cwd=$workingDirectory")

  test("build options reject a non-exhaustive match"):
    val result = compile(
      "object WarningOnly { def value(option: Option[Int]): Int = option match " +
        "{ case Some(value) => value } }"
    )
    assert(result.hasErrors, result.output)
    assert(result.output.contains("It would fail on pattern case: None"), result.output)

  test("build options accept an exhaustive match"):
    val result = compile(
      "object Clean { def value(option: Option[Int]): Int = option match " +
        "{ case Some(value) => value; case None => 0 } }"
    )
    assert(!result.hasErrors, result.output)

  test("the app project template enables the fatal warning policy"):
    val text = Files.readString(
      repoRoot.resolve("framework/app-project/project.scala.template"),
      StandardCharsets.UTF_8
    )
    assert(text.contains("\"-Wconf:any:error\""), text)

  test("build options reject a warning-only suite"):
    val result = compile(
      """class WarningOnlySpec extends munit.FunSuite:
        |  private def discardEither(): Unit = Left("discarded")
        |  test("warning"):
        |    discardEither()
        |""".stripMargin
    )
    assert(result.hasErrors, result.output)
    assert(result.output.contains("Discarded non-Unit value"), result.output)

  test("build options accept a clean suite"):
    val result = compile(
      """class CleanSpec extends munit.FunSuite:
        |  test("clean"):
        |    assertEquals(1, 1)
        |""".stripMargin
    )
    assert(!result.hasErrors, result.output)
    assert(result.hasClassFiles, result.output)
