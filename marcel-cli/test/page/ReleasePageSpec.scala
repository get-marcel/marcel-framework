package marcel.cli.page

import com.aayushatharva.brotli4j.Brotli4jLoader
import com.aayushatharva.brotli4j.decoder.Decoder
import marcel.cli.compile.ScalaCliCompiler
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.nio.file.Files

class ReleasePageSpec extends FunSuite:

  private val script = "console.log('marcel');".repeat(200)

  private val workspace = FunFixture[WorkspaceLayout](
    setup = _ =>
      val app = WorkspaceLayout(Files.createTempDirectory("release-page-spec-"))
      app.write("linked/main.js", script)
      app
    ,
    teardown = app => ScalaCliCompiler.cleanupBestEffort(app.root)
  )

  workspace.test("the script is replaced, and each shell asset gets a smaller copy") { app =>
    val style = "body { color: black; }".repeat(200)
    app.write("web/app.js", "the previous script")
    app.write("web/app.js.br", "its copy")
    app.write("web/app.css", style)
    app.write("web/logo.svg", "<svg/>")
    app.write("web/boot.js.br", "a copy without its file")

    assertEquals(ReleasePage.write(app, app.resolve("linked/main.js")), Right(()))

    assertEquals(app.read("web/app.js"), Some(script))
    Brotli4jLoader.ensureAvailability()
    List("app.js.br" -> script, "app.css.br" -> style).foreach { (name, original) =>
      val copy = Files.readAllBytes(app.resolve(s"web/$name"))
      assert(copy.length < original.length / 10, s"$name has ${copy.length} bytes")
      assertEquals(String(Decoder.decompress(copy).getDecompressedData), original)
    }
    assertEquals(app.read("web/logo.svg.br"), None)
    assertEquals(app.read("web/boot.js.br"), None)
  }

  workspace.test("a script that cannot be replaced is a failure, and keeps no old copy") { app =>
    app.write("web/app.js/file", "app.js is a folder")
    app.write("web/app.js.br", "an old copy")
    val written = ReleasePage.write(app, app.resolve("linked/main.js"))
    assert(written.left.exists(_.startsWith("the page could not be written: ")), written.toString)
    assertEquals(app.read("web/app.js.br"), None)
  }
