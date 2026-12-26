package marcel.cli.dev

import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.nio.file.Files
import java.util.concurrent.atomic.AtomicBoolean

class WebDirectorySpec extends FunSuite:

  test("sync serves the sources and the built files, and drops what is gone") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-dev-web"))
    root.write("web/index.html", "new page")
    root.write("web/app.js", "left by an earlier build")
    root.write("web/img/logo.svg", "logo")
    root.write("build/app.js", "built")
    root.write("served/index.html", "old page")
    root.write("served/removed.html", "removed")
    root.write(s"served/${ReloadScript.StatePath}", "state")

    WebDirectory.sync(
      root.resolve("web"),
      Map("app.js" -> root.resolve("build/app.js")),
      root.resolve("served")
    )

    assertEquals(root.read("served/index.html"), Some("new page"))
    assertEquals(root.read("served/img/logo.svg"), Some("logo"))
    assertEquals(root.read("served/app.js"), Some("built"))
    assertEquals(root.read(s"served/${ReloadScript.StatePath}"), Some("state"))
    assert(Files.notExists(root.resolve("served/removed.html")))
  }

  test("a source removed while it is copied is left out") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-dev-web"))
    root.write("web/index.html", "page")
    val temporary = root.resolve("web/temporary")
    val isSyncing = AtomicBoolean(true)
    val editor = Thread.ofPlatform().start { () =>
      while isSyncing.get do
        Files.writeString(temporary, "saving")
        Files.deleteIfExists(temporary)
    }
    try
      (1 to 2000).foreach(_ =>
        WebDirectory.sync(root.resolve("web"), Map.empty, root.resolve("served"))
      )
    finally
      isSyncing.set(false)
      editor.join()
    WebDirectory.sync(root.resolve("web"), Map.empty, root.resolve("served"))
    assertEquals(
      WorkspaceLayout.filesUnder(root.resolve("served")).map(root.relativePath),
      List("served/index.html")
    )
  }

  test("sync works for an app without a web directory") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-dev-web"))
    root.write("build/app.css", "built")
    WebDirectory.sync(
      root.resolve("web"),
      Map("app.css" -> root.resolve("build/app.css")),
      root.resolve("served")
    )
    assertEquals(root.read("served/app.css"), Some("built"))
  }
