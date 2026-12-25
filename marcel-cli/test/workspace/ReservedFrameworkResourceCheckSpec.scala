package marcel.cli.workspace

import marcel.cli.report.*
import munit.FunSuite

import java.nio.file.Files

class ReservedFrameworkResourceCheckSpec extends FunSuite:

  private def freshWorkspace(): WorkspaceLayout =
    WorkspaceLayout(Files.createTempDirectory("marcel-reserved-resource"))

  private def write(workspace: WorkspaceLayout, relativePath: String): Unit =
    val file = workspace.resolve(relativePath)
    Files.createDirectories(file.getParent)
    Files.writeString(file, "1.0.0")
    ()

  test("a workspace without the resource has nothing to report") {
    val workspace = freshWorkspace()
    write(workspace, "jvm/Handlers.scala")
    write(workspace, "resources/marcel/other.txt")

    assertEquals(ReservedFrameworkResourceCheck.inspect(workspace), Nil)
  }

  test("a resource at the reserved path is a blocking error naming the file") {
    val workspace = freshWorkspace()
    write(workspace, "resources/marcel/framework-version.txt")

    val issues = ReservedFrameworkResourceCheck.inspect(workspace)

    assertEquals(issues.map(_.code), List(ReservedFrameworkResourceCheck.Code))
    assertEquals(issues.head.path, "resources/marcel/framework-version.txt")
    assertEquals(issues.head.severity, Severity.Error)
  }

  test("every resource root is checked, whatever it is called") {
    val workspace = freshWorkspace()
    write(workspace, "marcel/framework-version.txt")
    write(workspace, "jvm/assets/marcel/framework-version.txt")

    assertEquals(
      ReservedFrameworkResourceCheck.inspect(workspace).map(_.path),
      List("jvm/assets/marcel/framework-version.txt", "marcel/framework-version.txt")
    )
  }

  test("a file with the same name outside a marcel directory is not the resource") {
    val workspace = freshWorkspace()
    write(workspace, "docs/framework-version.txt")
    write(workspace, "notmarcel/framework-version.txt")

    assertEquals(ReservedFrameworkResourceCheck.inspect(workspace), Nil)
  }

  test("a hidden resource root is still the app's own") {
    val workspace = freshWorkspace()
    write(workspace, ".assets/marcel/framework-version.txt")

    assertEquals(
      ReservedFrameworkResourceCheck.inspect(workspace).map(_.path),
      List(".assets/marcel/framework-version.txt")
    )
  }

  test("build output and dependency directories are not the app's sources") {
    val workspace = freshWorkspace()
    write(workspace, ".scala-build/classes/marcel/framework-version.txt")
    write(workspace, "node_modules/pkg/marcel/framework-version.txt")
    write(workspace, ".bsp/marcel/framework-version.txt")

    assertEquals(ReservedFrameworkResourceCheck.inspect(workspace), Nil)
  }
