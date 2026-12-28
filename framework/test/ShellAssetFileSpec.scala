package marcel.test

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import fs2.Stream
import fs2.io.file.{Files, Path}
import marcel.runtime.publication.ShellAsset
import marcel.server.{HttpSecurityEnv, MarcelServer, ShellAssetFile}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.headers.ETag
import org.http4s.implicits.*
import org.typelevel.ci.CIString

class ShellAssetFileSpec extends CatsEffectSuite:

  private val script = "console.log('marcel');".repeat(200)
  // Only the encoding of the response matters, not the bytes.
  private val brotliCopy = "the brotli copy"

  private def webDirectory(files: (String, String)*): Resource[IO, Path] =
    Files[IO].tempDirectory.evalTap(directory =>
      files.toList.traverse_((name, content) =>
        Stream(content)
          .through(fs2.text.utf8.encode)
          .through(Files[IO].writeAll(directory / name))
          .compile
          .drain
      )
    )

  private def appServing(webDir: Path): HttpApp[IO] =
    MarcelServer.secureApp(
      HttpRoutes.of[IO] { case request @ GET -> Root / ShellAsset.Served(asset) =>
        ShellAssetFile.response(asset, request, webDir).getOrElseF(NotFound())
      },
      HttpSecurityEnv.parse(Map.empty)
    )

  private def get(uri: Uri, headers: (String, String)*): Request[IO] =
    Request[IO](Method.GET, uri).withHeaders(headers.map(Header.ToRaw.keyValuesToRaw(_))*)

  private def values(response: Response[IO], name: String): List[String] =
    response.headers.get(CIString(name)).fold(Nil)(_.toList.map(_.value))

  test("a browser that accepts Brotli gets the copy as the type of the asset"):
    webDirectory(
      "app.js" -> script,
      "app.js.br" -> brotliCopy,
      "app.css" -> "body {}",
      "app.css.br" -> brotliCopy
    ).use { webDir =>
      List(uri"/app.js" -> "application/javascript", uri"/app.css" -> "text/css").traverse_ {
        (uri, contentType) =>
          for
            response <- appServing(webDir).run(get(uri, "Accept-Encoding" -> "gzip, deflate, br"))
            body <- response.as[String]
          yield
            assertEquals(body, brotliCopy)
            assertEquals(values(response, "Content-Encoding"), List("br"))
            assertEquals(values(response, "Content-Type"), List(contentType))
            assertEquals(values(response, "Vary"), List("Accept-Encoding"))
      }
    }

  test("a browser that does not accept Brotli gets the asset, as gzip when it accepts that"):
    webDirectory("app.js" -> script, "app.js.br" -> brotliCopy).use { webDir =>
      List("gzip" -> List("gzip"), "br;q=0, gzip" -> List("gzip"), "identity" -> Nil).traverse_ {
        (accepted, encoding) =>
          appServing(webDir)
            .run(get(uri"/app.js", "Accept-Encoding" -> accepted))
            .map(response => assertEquals(values(response, "Content-Encoding"), encoding, accepted))
      }
    }

  test("an asset without a copy falls back to gzip"):
    webDirectory("app.js" -> script).use { webDir =>
      appServing(webDir)
        .run(get(uri"/app.js", "Accept-Encoding" -> "br, gzip"))
        .map { response =>
          assertEquals(response.status, Status.Ok)
          assertEquals(values(response, "Content-Encoding"), List("gzip"))
        }
    }

  test("a file that is not a shell asset is not served, not even a copy"):
    webDirectory("app.js.br" -> brotliCopy).use { webDir =>
      List(uri"/app.js.br", uri"/app.js").traverse_(uri =>
        appServing(webDir)
          .run(get(uri))
          .map(response => assertEquals(response.status, Status.NotFound))
      )
    }

  test("the tag of the copy revalidates it, and does not match the asset"):
    webDirectory("app.js" -> script, "app.js.br" -> brotliCopy).use { webDir =>
      val app = appServing(webDir)
      for
        first <- app.run(get(uri"/app.js", "Accept-Encoding" -> "br"))
        tag = first.headers.get[ETag].get.tag
        condition = "If-None-Match" -> tag.toString
        again <- app.run(get(uri"/app.js", "Accept-Encoding" -> "br", condition))
        original <- app.run(get(uri"/app.js", condition))
      yield
        assertEquals(again.status, Status.NotModified)
        assertEquals(values(again, "Vary"), List("Accept-Encoding"))
        assertEquals(original.status, Status.Ok)
    }
