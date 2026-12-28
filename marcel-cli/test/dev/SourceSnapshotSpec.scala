package marcel.cli.dev

import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.nio.file.Files
import java.nio.file.attribute.FileTime

class SourceSnapshotSpec extends FunSuite:

  private def saved(path: String, at: Long = 1L, size: Long = 10L) = SourceFile(path, at, size)

  private val app = SourceSnapshot(
    List(
      "project.scala",
      "app.css.src",
      "shared/Copy.scala",
      "jvm/AppMain.scala",
      "js/App.scala",
      "web/index.html",
      "web/i18n/pt-BR.json"
    ).map(saved(_))
  )

  private def afterSaving(path: String): SourceSnapshot =
    SourceSnapshot(app.files.map(file => if file.path == path then saved(path, at = 2L) else file))

  private def rebuilt(path: String): Set[BuildPart] =
    BuildPart.values.toSet.filter(part =>
      afterSaving(path).fingerprintOf(part) != app.fingerprintOf(part)
    )

  test("a save rebuilds only the parts that read the file") {
    assertEquals(rebuilt("shared/Copy.scala"), BuildPart.values.toSet)
    assertEquals(rebuilt("project.scala"), Set(BuildPart.Server, BuildPart.Page))
    assertEquals(rebuilt("jvm/AppMain.scala"), Set(BuildPart.Server))
    assertEquals(rebuilt("js/App.scala"), Set(BuildPart.Page, BuildPart.Style))
    assertEquals(rebuilt("app.css.src"), Set(BuildPart.Style))
    assertEquals(rebuilt("web/index.html"), Set.empty[BuildPart])
  }

  test("only what the server reads at startup restarts it") {
    def restarts(path: String) = afterSaving(path).startupFingerprint != app.startupFingerprint
    List("shared/Copy.scala", "jvm/AppMain.scala", "project.scala", "web/i18n/pt-BR.json")
      .foreach(path => assert(restarts(path), path))
    List("js/App.scala", "app.css.src", "web/index.html")
      .foreach(path => assert(!restarts(path), path))
  }

  test("a fingerprint ignores the order of the files") {
    assertEquals(SourceSnapshot(app.files.reverse).fingerprint, app.fingerprint)
  }

  test("changedSince names saved, new and removed files once") {
    val next = SourceSnapshot(
      saved("js/New.scala") :: afterSaving("js/App.scala").files.filterNot(_.path == "app.css.src")
    )
    assertEquals(next.changedSince(app), List("app.css.src", "js/App.scala", "js/New.scala"))
    assertEquals(app.changedSince(app), Nil)
  }

  test("read sees the app's sources, not built files, tests, data or an editor's own files") {
    val root = Files.createTempDirectory("marcel-dev-snapshot")
    val workspace = WorkspaceLayout(root)
    List(
      "project.scala",
      "js/pages/HomePage.scala",
      "web/index.html",
      "web/app.js",
      "web/app.css",
      "web/app.js.br",
      "web/app.css.br",
      "web/boot.js.br",
      "web/theme-presets.css.br",
      "test/AppSpec.scala",
      "data/dev/app.db",
      "jvm/services/README.md",
      "jvm/.AppMain.scala.swp",
      "jvm/.#AppMain.scala",
      "shared/Copy.scala~",
      "web/.DS_Store",
      "web/index.html~"
    ).foreach(workspace.write(_, "x"))
    val before = SourceSnapshot.read(workspace)
    assertEquals(
      before.files.map(_.path).sorted,
      List("js/pages/HomePage.scala", "project.scala", "web/index.html")
    )
    Files.setLastModifiedTime(root.resolve("web/index.html"), FileTime.fromMillis(1000L))
    assertEquals(SourceSnapshot.read(workspace).changedSince(before), List("web/index.html"))
  }
