package marcel.cli.page

import com.aayushatharva.brotli4j.Brotli4jLoader
import com.aayushatharva.brotli4j.decoder.Decoder
import munit.FunSuite

import java.nio.file.{Files, Path}

class BrotliCopySpec extends FunSuite:

  private val webDirectory = FunFixture[Path](
    setup = _ => Files.createTempDirectory("brotli-copy-spec-"),
    teardown = marcel.cli.compile.ScalaCliCompiler.cleanupBestEffort(_)
  )

  webDirectory.test("each shell asset gets a smaller copy that holds the same text") { web =>
    val script = "console.log('marcel');".repeat(200)
    val style = "body { color: black; }".repeat(200)
    Files.writeString(web.resolve("app.js"), script)
    Files.writeString(web.resolve("app.css"), style)
    Files.writeString(web.resolve("logo.svg"), "<svg/>")

    BrotliCopy.writeAll(web)

    Brotli4jLoader.ensureAvailability()
    List("app.js.br" -> script, "app.css.br" -> style).foreach { (name, original) =>
      val copy = Files.readAllBytes(web.resolve(name))
      assert(copy.length < original.length / 10, s"$name has ${copy.length} bytes")
      assertEquals(String(Decoder.decompress(copy).getDecompressedData), original)
    }
    assert(!Files.exists(web.resolve("logo.svg.br")))
  }

  webDirectory.test("deleteAll deletes the copies and keeps the assets") { web =>
    Files.writeString(web.resolve("app.js"), "script")
    BrotliCopy.writeAll(web)
    BrotliCopy.deleteAll(web)
    assert(!Files.exists(web.resolve("app.js.br")))
    assertEquals(Files.readString(web.resolve("app.js")), "script")
  }

  webDirectory.test("a copy whose asset is gone is deleted") { web =>
    Files.writeString(web.resolve("boot.js.br"), "stale")
    BrotliCopy.writeAll(web)
    assert(!Files.exists(web.resolve("boot.js.br")))
  }
