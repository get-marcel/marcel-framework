package marcel.test

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import com.comcast.ip4s.{host, port}
import fs2.Stream
import fs2.io.file.{Files, Path}
import marcel.server.{HttpSecurityEnv, MarcelServer, NettyServer, ResponseCompression, RevisedBody}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.headers.{ETag, `Content-Length`, `Content-Type`}
import org.http4s.implicits.*
import org.typelevel.ci.CIString

import java.io.ByteArrayInputStream
import java.net.URI
import java.net.http.HttpResponse.BodyHandlers
import java.net.http.{HttpClient, HttpRequest}
import java.nio.charset.StandardCharsets
import java.util.zip.GZIPInputStream
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class ResponseCompressionSpec extends CatsEffectSuite:

  private val script = "console.log('marcel');".repeat(200)
  private val text = "x".repeat(4096)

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

  private def appServing(script: Path): HttpApp[IO] =
    appWith(HttpRoutes.of[IO] { case request @ GET -> Root / "app.js" =>
      StaticFile.fromPath(script, Some(request)).getOrElseF(NotFound())
    })

  private def appAnswering(response: Response[IO]): HttpApp[IO] =
    appWith(HttpRoutes.of[IO] { case GET -> Root => IO.pure(response) })

  private def appWith(routes: HttpRoutes[IO]): HttpApp[IO] =
    MarcelServer.secureApp(routes, HttpSecurityEnv.parse(Map.empty))

  private def taggedResponse(mediaType: MediaType): Response[IO] =
    Response[IO]()
      .withEntity(text)
      .withContentType(`Content-Type`(mediaType))
      .putHeaders(ETag("v1"))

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
        mismatch <- app.run(get(uri"/app.js", "If-None-Match" -> "\"other\""))
      yield
        assertEquals(tag.weakness, EntityTag.Weak)
        assertEquals(plain.headers.get[ETag].map(_.tag), Some(tag))
        assertEquals(weak.status, Status.NotModified)
        assertEquals(values(weak, "Vary"), List("Accept-Encoding"))
        assertEquals(strong.status, Status.NotModified)
        assertEquals(mismatch.status, Status.Ok)
    }

  List(
    MediaType.text.css,
    MediaType.text.html,
    MediaType.text.javascript,
    MediaType.application.javascript,
    MediaType.application.json,
    MediaType.application.`manifest+json`,
    MediaType.application.xml,
    MediaType.image.`svg+xml`
  ).foreach { mediaType =>
    test(s"${mediaType.mainType}/${mediaType.subType} is compressed"):
      appAnswering(taggedResponse(mediaType))
        .run(get(uri"/", "Accept-Encoding" -> "gzip"))
        .map(response => assertEquals(values(response, "Content-Encoding"), List("gzip")))
  }

  test("a body compressed ahead of the request reads the same, with its length and headers"):
    val revised = RevisedBody.of("olá ".repeat(1000))
    val response = ResponseCompression.sending(
      revised,
      Response[IO]()
        .withEntity(revised.body)
        .withContentType(`Content-Type`(MediaType.text.html, Charset.`UTF-8`))
        .putHeaders(ETag("v1"), "Cache-Control" -> "no-cache")
    )
    val app = appAnswering(response)
    for
      zipped <- app.run(get(uri"/", "Accept-Encoding" -> "gzip"))
      sent <- zipped.body.compile.to(Array)
      plain <- app.run(get(uri"/", "Accept-Encoding" -> "gzip;q=0"))
      plainBody <- plain.as[String]
    yield
      val read = GZIPInputStream(ByteArrayInputStream(sent)).readAllBytes()
      assertEquals(String(read, StandardCharsets.UTF_8), revised.body)
      assertEquals(plainBody, revised.body)
      assertEquals(values(zipped, "Content-Encoding"), List("gzip"))
      assertEquals(values(zipped, "Content-Length"), List(sent.length.toString))
      assertEquals(values(plain, "Content-Encoding"), Nil)
      List("Content-Type", "Cache-Control", "ETag", "Vary").foreach(name =>
        assertEquals(values(zipped, name), values(plain, name), name)
      )

  test("a client that accepts only the legacy x-gzip gets gzip, also of a prepared body"):
    val revised = RevisedBody.of("a".repeat(2000))
    val plain = taggedResponse(MediaType.text.html).withEntity(revised.body)
    List(plain, ResponseCompression.sending(revised, plain)).traverse_ { response =>
      for
        received <- appAnswering(response).run(get(uri"/", "Accept-Encoding" -> "x-gzip"))
        sent <- received.body.compile.to(Array)
      yield
        val read = GZIPInputStream(ByteArrayInputStream(sent)).readAllBytes()
        assertEquals(values(received, "Content-Encoding"), List("gzip"))
        assertEquals(String(read, StandardCharsets.UTF_8), revised.body)
    }

  private val json = taggedResponse(MediaType.application.json)

  List(
    "a small body" -> json.withEntity("{}"),
    "a PNG image" -> taggedResponse(MediaType.image.png),
    "a WebP image" -> taggedResponse(MediaType.image.webp),
    "a WOFF2 font" -> taggedResponse(MediaType.font.woff2),
    "an octet stream" -> taggedResponse(MediaType.application.`octet-stream`),
    "a body without a type" -> json.removeHeader[`Content-Type`],
    "a body of unknown length" -> json.removeHeader[`Content-Length`],
    "an error" -> json.withStatus(Status.InternalServerError),
    "a body that already has an encoding" -> json.putHeaders("Content-Encoding" -> "br")
  ).foreach { (kind, original) =>
    test(s"$kind passes unchanged"):
      for
        received <- appAnswering(original).run(get(uri"/", "Accept-Encoding" -> "gzip, br"))
        receivedBody <- received.as[String]
        originalBody <- original.as[String]
      yield
        assertEquals(receivedBody, originalBody)
        List("Content-Encoding", "Content-Length", "Content-Type", "ETag", "Vary").foreach { name =>
          assertEquals(values(received, name), values(original, name), name)
        }
  }

  test("a compressed response over a reused connection ends without waiting for the client"):
    val server = NettyServer
      .serve(host"127.0.0.1", port"0", NettyServer.Limits(shutdownTimeout = Duration.Zero))(_ =>
        appAnswering(taggedResponse(MediaType.text.html))
      )
    val client = Resource.fromAutoCloseable(
      IO.blocking(HttpClient.newBuilder().version(HttpClient.Version.HTTP_1_1).build())
    )
    (server, client).tupled
      .use { (server, client) =>
        IO.blocking {
          val request = HttpRequest
            .newBuilder(URI.create(s"http://127.0.0.1:${server.address.getPort}/"))
            .header("Accept-Encoding", "gzip")
            .build()
          // A new connection acknowledges at once, so only later requests can wait.
          Vector.fill(100) {
            val start = System.nanoTime()
            val response = client.send(request, BodyHandlers.ofByteArray())
            val duration = (System.nanoTime() - start).nanos
            (duration, response.statusCode, response.headers.allValues("Content-Encoding").asScala)
          }
        }
      }
      .map { exchanges =>
        exchanges.foreach { (_, status, encodings) =>
          assertEquals((status, encodings.toList), (200, List("gzip")))
        }
        val median = exchanges.map(_._1).drop(50).sorted.apply(25)
        assert(median < 20.millis, s"median ${median.toMillis} ms")
      }
