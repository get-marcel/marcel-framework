package marcel.cli.inspection.tasty

import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.file.Path

class WorkspaceSourcesSpec extends FunSuite:
  private val workspace = WorkspaceLayout(Path.of("/work/app"))
  private val sources = WorkspaceSources(workspace)

  test("an absolute source inside the workspace is workspace-relative") {
    assertEquals(sources.relativeFile("/work/app/jvm/Handlers.scala"), Some("jvm/Handlers.scala"))
  }

  test("a relative source resolves against the workspace and is normalized") {
    assertEquals(sources.relativeFile("shared/../jvm/App.scala"), Some("jvm/App.scala"))
  }

  test("a source outside the workspace has no workspace file") {
    assertEquals(sources.relativeFile("/work/other/App.scala"), None)
    assertEquals(sources.relativeFile("/work/app/../lib/Dep.scala"), None)
  }
