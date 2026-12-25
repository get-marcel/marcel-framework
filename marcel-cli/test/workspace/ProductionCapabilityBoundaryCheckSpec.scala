package marcel.cli.workspace

import marcel.cli.commands.AppVerifyCommand
import marcel.cli.report.*
import munit.FunSuite

import java.nio.file.Files

class ProductionCapabilityBoundaryCheckSpec extends FunSuite:

  private def workspaceWith(sources: (String, String)*): WorkspaceLayout =
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-capability-boundary"))
    sources.foreach { (path, text) =>
      val file = workspace.resolve(path)
      Files.createDirectories(file.getParent)
      Files.writeString(file, text)
    }
    workspace

  test("an app that keeps the test grant in test/ and its own package has nothing to report") {
    val workspace = workspaceWith(
      "shared/Production.scala" -> "package app\nobject Production\n",
      "jvm/Handlers.scala" -> "package app.handlers\nobject Handlers\n",
      "test/Spec.scala" ->
        "package marcel\nimport marcel.effects.TestOnlyEffectCapabilities.given\nobject Spec\n",
      "test-js/Spec.scala" -> "import marcel.effects.TestOnlyEffectCapabilities.given\n"
    )

    assertEquals(ProductionCapabilityBoundaryCheck.inspect(workspace), Nil)
  }

  test("production code importing the test grant is a blocking error at the import") {
    val workspace = workspaceWith(
      "shared/Production.scala" ->
        ("package app\n" +
          "import marcel.effects.{TestOnlyEffectCapabilities as TestCaps}\n" +
          "import TestCaps.given\nobject Production\n")
    )

    val issues = ProductionCapabilityBoundaryCheck.inspect(workspace)

    assertEquals(issues.map(_.code), List(ProductionCapabilityBoundaryCheck.Code))
    assertEquals(issues.map(_.path), List("shared/Production.scala"))
    assertEquals(issues.flatMap(_.source), List(SourceLocation("shared/Production.scala", 2)))
    assertEquals(issues.map(_.severity), List(Severity.Error))
  }

  test("a source in the framework's package is a blocking error in every production root") {
    val workspace = workspaceWith(
      "shared/A.scala" -> "package marcel\nobject A\n",
      "jvm/B.scala" -> "package marcel.effects\nobject B\n",
      "js/C.scala" -> "package marcel { object C }\n"
    )

    assertEquals(
      ProductionCapabilityBoundaryCheck.inspect(workspace).map(issue => issue.path -> issue.source),
      List(
        "shared/A.scala" -> Some(SourceLocation("shared/A.scala", 1)),
        "jvm/B.scala" -> Some(SourceLocation("jvm/B.scala", 1)),
        "js/C.scala" -> Some(SourceLocation("js/C.scala", 1))
      )
    )
  }

  test("names that only look like the boundary are not violations") {
    val workspace = workspaceWith(
      "shared/A.scala" ->
        ("package marcelo\n// TestOnlyEffectCapabilities is for tests\n" +
          "object A { val note = \"TestOnlyEffectCapabilities\"; val marcel = 1 }\n"),
      "jvm/B.scala" -> "package app.marcel\nobject B\n"
    )

    assertEquals(ProductionCapabilityBoundaryCheck.inspect(workspace), Nil)
  }

  test("the line fallback flags the test grant and a framework package declaration") {
    val violations = ProductionCapabilityBoundaryCheck.lineViolations(
      "package marcel.app\nimport marcel.effects.TestOnlyEffectCapabilities.given\nobject A\n"
    )

    assertEquals(
      violations.map(violation => violation -> violation.line),
      List(
        ProductionCapabilityBoundaryCheck.Violation.FrameworkPackageDeclared(1) -> 1,
        ProductionCapabilityBoundaryCheck.Violation.TestGrantMentioned(2) -> 2
      )
    )
  }

  test("the line fallback leaves look-alike package names alone") {
    assertEquals(
      ProductionCapabilityBoundaryCheck.lineViolations("package marcelous\npackage app.marcel\n"),
      Nil
    )
  }

  test("project.scala is checked like the application sources") {
    val workspace = workspaceWith("project.scala" -> "package marcel\n")

    assertEquals(
      ProductionCapabilityBoundaryCheck.inspect(workspace).map(_.path),
      List("project.scala")
    )
  }

  test("app verify reports the boundary even when the contract is missing") {
    val workspace = workspaceWith("shared/A.scala" -> "package marcel\nobject A\n")

    val report = AppVerifyCommand.run(workspace)

    assert(
      report.issues.exists(_.code == ProductionCapabilityBoundaryCheck.Code),
      report.issues.toString
    )
  }
