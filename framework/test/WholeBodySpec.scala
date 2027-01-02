package marcel.test

import cats.effect.IO
import cats.syntax.all.*
import fs2.{Chunk, Stream}
import io.circe.{Decoder, Json}
import marcel.contracts.RequestEntityDecoder.given
import marcel.server.WholeBody
import marcel.server.WholeBody.withWholeBody
import munit.CatsEffectSuite
import org.http4s.circe.CirceEntityCodec.circeEntityEncoder
import org.http4s.{EntityDecoder, Media, Request, Response, Status}

class WholeBodySpec extends CatsEffectSuite:

  private def textOf(media: Media[IO]): IO[String] =
    media.as[String](using summon, EntityDecoder.text[IO])

  private val hello = Chunk.array("hello".getBytes)

  test("a whole body is found, and its stream gives the same bytes"):
    val request = Request[IO]().withWholeBody(hello)
    assertEquals(WholeBody.of(request), Some(hello))
    textOf(request).assertEquals("hello")

  test("a body that another layer replaced is no longer whole"):
    val request = Request[IO]().withWholeBody(hello)
    assertEquals(WholeBody.of(request.withBodyStream(Stream.chunk(hello))), None)
    assertEquals(WholeBody.of(Request[IO]()), None)

  test("a JSON answer is the one http4s makes"):
    val json = Json.obj("name" -> Json.fromString("São Paulo"), "nothing" -> Json.Null)
    val answer = WholeBody.json(Status.Ok, json)
    val expected = Response[IO](Status.Ok).withEntity(json)
    assertEquals(answer.headers.headers.toSet, expected.headers.headers.toSet)
    (textOf(answer), textOf(expected)).flatMapN((body, other) => IO(assertEquals(body, other)))

  private final case class Person(name: String) derives Decoder

  List(
    "a valid body" -> """{"name":"Ana"}""",
    "a body that is not JSON" -> """{"name":""",
    "no body" -> "",
    "a body with a repeated key" -> """{"name":"Ana","name":"Bia"}""",
    "a body of another shape" -> """{"age":3}""",
    "a body nested too deep" -> ("[" * 2000 + "]" * 2000)
  ).foreach { (description, text) =>
    test(s"$description decodes the same, whole or streamed"):
      val bytes = Chunk.array(text.getBytes)
      for
        streamed <- Request[IO]().withBodyStream(Stream.chunk(bytes)).as[Person].attempt
        whole <- Request[IO]().withWholeBody(bytes).as[Person].attempt
      yield
        assertEquals(whole.leftMap(_.toString), streamed.leftMap(_.toString))
        assertEquals(whole.isRight, description == "a valid body")
  }
