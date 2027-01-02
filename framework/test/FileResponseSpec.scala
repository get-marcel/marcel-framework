package marcel.test

import cats.effect.IO
import cats.syntax.all.*
import fs2.io.file.{Files, Path}
import marcel.server.{FileResponse, WholeBody}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.headers.{ETag, `Last-Modified`}
import org.http4s.implicits.*

class FileResponseSpec extends CatsEffectSuite:

  private def request(headers: Header.ToRaw*): Request[IO] =
    Request[IO](Method.GET, uri"/file").putHeaders(headers*)

  private type Answer = (Status, Headers, String)

  private def answerOf(response: Option[Response[IO]]): IO[Option[Answer]] =
    response.traverse(found => found.as[String].map((found.status, found.headers, _)))

  private def assertSameAsHttp4s(path: Path, request: Request[IO]): IO[Option[Answer]] =
    for
      expected <- StaticFile.fromPath(path, Some(request)).value.flatMap(answerOf)
      answer <- FileResponse.of(path, request).value.flatMap(answerOf)
      _ = assertEquals(answer, expected)
    yield answer

  private val directory =
    ResourceFunFixture(Files[IO].tempDirectory)

  private def write(path: Path, content: String): IO[Unit] =
    fs2.Stream(content).through(Files[IO].writeUtf8(path)).compile.drain

  directory.test("a file answers what http4s does, whatever its name and size") { directory =>
    List(
      "app.css" -> "body {}",
      "photo.PNG" -> "x" * 12_000,
      "no-extension" -> "text",
      "odd.nobody-knows" -> "text",
      "empty.txt" -> "",
      "at-the-limit.js" -> "x" * 65_536,
      "over-the-limit.js" -> "x" * 65_537
    ).traverse_ { (name, content) =>
      for
        _ <- write(directory / name, content)
        answer <- assertSameAsHttp4s(directory / name, request())
      yield assertEquals(
        answer.map((status, _, body) => (status, body)),
        Some((Status.Ok, content))
      )
    }
  }

  directory.test("a missing file and a directory answer nothing") { directory =>
    List(directory / "missing.css", directory, directory / "missing" / "a.css")
      .traverse_(assertSameAsHttp4s(_, request()).assertEquals(None))
  }

  directory.test("conditional requests answer what http4s does") { directory =>
    val path = directory / "app.css"
    for
      _ <- write(path, "body {}")
      found <- FileResponse.of(path, request()).value.map(_.get)
      tag = found.headers.get[ETag].get.tag
      modified = found.headers.get[`Last-Modified`].get.date
      before = HttpDate.unsafeFromEpochSecond(modified.epochSecond - 10)
      sameTag = headers.`If-None-Match`(tag)
      otherTag = headers.`If-None-Match`(EntityTag("other"))
      notSince = headers.`If-Modified-Since`(modified)
      since = headers.`If-Modified-Since`(before)
      anyTag = headers.`If-None-Match`(None)
      statuses <- List(
        request(sameTag),
        request(otherTag),
        request(notSince),
        request(since),
        request(sameTag, notSince),
        request(sameTag, since),
        request(otherTag, notSince),
        request(anyTag)
      ).traverse(assertSameAsHttp4s(path, _).map(_.map(_._1.code)))
    yield assertEquals(
      statuses.flatten,
      List(304, 200, 304, 200, 304, 200, 200, 200)
    )
  }

  directory.test("a small file is held whole, and a large one is not") { directory =>
    val (small, large) = (directory / "small.js", directory / "large.js")
    for
      _ <- write(small, "x" * 65_536) *> write(large, "x" * 65_537)
      held <- List(small, large).traverse(path =>
        FileResponse.of(path, request()).value.map(_.flatMap(WholeBody.of).map(_.size))
      )
    yield assertEquals(held, List(Some(65_536), None))
  }
