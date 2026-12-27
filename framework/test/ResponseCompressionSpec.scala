package marcel.test

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import fs2.Stream
import fs2.io.file.{Files, Path}
import marcel.server.{HttpSecurityEnv, MarcelServer}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.headers.{ETag, `Content-Type`}
import org.http4s.implicits.*
import org.typelevel.ci.CIString

/** Covers compression through `MarcelServer.secureApp`, the layers every response passes. */
class ResponseCompressionSpec extends CatsEffectSuite:

  private val script = "console.log('marcel');".repeat(200)
  private val json = `Content-Type`(MediaType.application.json)

  private val scriptFile =
    Resource.eval(Files[IO].createTempDirectory).flatMap { directory =>
      val file = directory / "app.js"
      Resource.make(
        Stream(script)
          .through(fs2.text.utf8.encode)
          .through(Files[IO].writeAll(file))
          .compile
          .drain
          .as(file)
      )(_ => Files[IO].deleteRecursively(directory))
    }

  private def appServing(
      script: Path,
      environment: Map[String, String] = Map.empty
  ): HttpApp[IO] =
    val routes = HttpRoutes.of[IO] {
      case request @ GET -> Root / "app.js" =>
        StaticFile.fromPath(script, Some(request)).getOrElseF(NotFound())
      case GET -> Root / "small" => Ok("{}").map(_.withContentType(json))
      case GET -> Root / "photo" =>
        Ok(Array.fill[Byte](4096)(1)).map(_.withContentType(`Content-Type`(MediaType.image.png)))
      case GET -> Root / "encoded" =>
        Ok("x".repeat(4096)).map(_.putHeaders("Content-Encoding" -> "br"))
      case GET -> Root / "streamed" =>
        Ok(Stream.emit("x".repeat(4096)).covary[IO]).map(_.withContentType(json))
      case GET -> Root / "failed" =>
        InternalServerError("x".repeat(4096)).map(_.withContentType(json))
    }
    MarcelServer.secureApp(routes, HttpSecurityEnv.parse(environment))

  private def get(uri: Uri, headers: (String, String)*): Request[IO] =
    Request[IO](Method.GET, uri).withHeaders(headers.map(Header.ToRaw.keyValuesToRaw(_))*)

  private def values(response: Response[IO], name: String): List[String] =
    response.headers.get(CIString(name)).fold(Nil)(_.toList.map(_.value))

  test("a client that accepts gzip gets the same file in fewer bytes"):
    scriptFile.use { file =>
      for
        response <- appServing(file).run(get(uri"/app.js", "Accept-Encoding" -> "br, gzip"))
        sent <- response.body.compile.to(Array)
        read <- Stream
          .emits(sent)
          .covary[IO]
          .through(fs2.compression.Compression[IO].gunzip())
          .flatMap(_.content)
          .through(fs2.text.utf8.decode)
          .compile
          .string
      yield
        assertEquals(values(response, "Content-Encoding"), List("gzip"))
        assertEquals(values(response, "Content-Length"), Nil)
        assertEquals(values(response, "Vary"), List("Accept-Encoding"))
        assertEquals(read, script)
        assert(sent.length < script.length / 10, s"sent ${sent.length} bytes")
    }

  test("a client that does not accept gzip gets the file as it is, marked as varying"):
    scriptFile.use { file =>
      for
        unasked <- appServing(file).run(get(uri"/app.js"))
        refused <- appServing(file).run(get(uri"/app.js", "Accept-Encoding" -> "gzip;q=0"))
        bodies <- (unasked.as[String], refused.as[String]).tupled
      yield
        assertEquals(bodies, (script, script))
        List(unasked, refused).foreach { response =>
          assertEquals(values(response, "Content-Encoding"), Nil)
          assertEquals(values(response, "Vary"), List("Accept-Encoding"))
        }
    }

  test("the tag of a compressed file revalidates it, in its weak and strong forms"):
    scriptFile.use { file =>
      val app = appServing(file)
      for
        compressed <- app.run(get(uri"/app.js", "Accept-Encoding" -> "gzip"))
        plain <- app.run(get(uri"/app.js"))
        tag = compressed.headers.get[ETag].get.tag
        weak <- app.run(
          get(uri"/app.js", "Accept-Encoding" -> "gzip", "If-None-Match" -> s"W/\"${tag.tag}\"")
        )
        strong <- app.run(get(uri"/app.js", "If-None-Match" -> s"\"${tag.tag}\""))
        any <- app.run(get(uri"/app.js", "If-None-Match" -> "\"other\""))
      yield
        assertEquals(tag.weakness, EntityTag.Weak)
        assertEquals(plain.headers.get[ETag].map(_.tag), Some(tag))
        assertEquals(weak.status, Status.NotModified)
        assertEquals(values(weak, "Vary"), List("Accept-Encoding"))
        assertEquals(strong.status, Status.NotModified)
        assertEquals(any.status, Status.Ok)
    }

  List(
    "a small body" -> uri"/small",
    "an image" -> uri"/photo",
    "a body of unknown length" -> uri"/streamed",
    "an error" -> uri"/failed"
  ).foreach { (kind, path) =>
    test(s"$kind passes unchanged"):
      scriptFile.use { file =>
        appServing(file).run(get(path, "Accept-Encoding" -> "gzip")).map { response =>
          assertEquals(values(response, "Content-Encoding"), Nil)
          assertEquals(values(response, "Vary"), Nil)
        }
      }
  }

  test("a body that already has an encoding is not compressed again"):
    scriptFile.use { file =>
      for
        response <- appServing(file).run(get(uri"/encoded", "Accept-Encoding" -> "gzip, br"))
        body <- response.as[String]
      yield
        assertEquals(values(response, "Content-Encoding"), List("br"))
        assertEquals(body, "x".repeat(4096))
    }

  test("the Vary of allow-all CORS is kept"):
    scriptFile.use { file =>
      appServing(file, Map("MARCEL_CORS_ALLOW_ALL" -> "true"))
        .run(get(uri"/app.js", "Accept-Encoding" -> "gzip", "Origin" -> "http://other.example"))
        .map(response => assert(values(response, "Vary").contains("Accept-Encoding")))
    }
