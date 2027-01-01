package marcel.test

import cats.effect.IO
import io.circe.{Decoder, Json}
import marcel.codec.RequestJson
import marcel.contracts.JsonRequestBody
import marcel.contracts.RequestEntityDecoder.given
import marcel.webhooks.WebhookRequest
import munit.CatsEffectSuite
import org.http4s.{
  EntityEncoder,
  InvalidMessageBodyFailure,
  MalformedMessageBodyFailure,
  Method,
  Request
}

class RequestJsonSpec extends CatsEffectSuite:

  private final case class Named(name: String) derives Decoder

  private def arrays(levels: Int): String = "[" * levels + "]" * levels
  private def objects(levels: Int): String = """{"a":""" * (levels - 1) + "{}" + "}" * (levels - 1)

  private val deepest = List(arrays(RequestJson.MaxLevels), objects(RequestJson.MaxLevels))
  private val tooDeep = List(arrays(RequestJson.MaxLevels + 1), objects(RequestJson.MaxLevels + 1))

  private def request(text: String): Request[IO] =
    Request[IO](Method.POST).withEntity(text)(using EntityEncoder.stringEncoder[IO])

  test("JSON is read up to the level limit and refused beyond it"):
    deepest.foreach(text => assertEquals(RequestJson.parse(text), io.circe.parser.parse(text)))
    tooDeep.foreach { text =>
      assert(RequestJson.parse(text).isLeft)
      assert(RequestJson.decode[Json](text).isLeft)
      assertEquals(
        JsonRequestBody.decode[Json](text),
        Left("Malformed message body: Invalid JSON")
      )
      assert(WebhookRequest.of(text.getBytes("UTF-8"), Nil, Map.empty).bodyJson.isLeft)
    }

  test("parsed JSON is within the limit up to its last level and not beyond it"):
    def isWithinLimit(text: String): Boolean =
      io.circe.parser.parse(text).exists(RequestJson.isWithinLimit)
    assertEquals(deepest.map(isWithinLimit), List(true, true))
    assertEquals(tooDeep.map(isWithinLimit), List(false, false))

  test("nesting deeper than any stack is counted"):
    val value = nestedArrays(1_000_000)
    assert(RequestJson.isNestedWithin(value, 1_000_000))
    assert(!RequestJson.isNestedWithin(value, 999_999))

  test("a request body is read up to the level limit and refused beyond it"):
    for
      read <- IO.traverse(deepest)(text => request(text).attemptAs[Json].value)
      refused <- IO.traverse(tooDeep)(text => request(text).attemptAs[Json].value)
    yield
      assertEquals(read.map(_.toOption), deepest.map(io.circe.parser.parse(_).toOption))
      refused.foreach {
        case Left(failure: MalformedMessageBodyFailure) =>
          assertEquals(failure.message, "Malformed message body: Invalid JSON")
        case other => fail(s"expected a malformed body, got $other")
      }

  test("a body its decoder cannot read is invalid, not malformed"):
    request("""{"name":1}""").attemptAs[Named].value.map {
      case Left(failure: InvalidMessageBodyFailure) =>
        assertEquals(
          failure.message,
          "Invalid message body: Could not decode JSON: {\n  \"name\" : 1\n}"
        )
      case other => fail(s"expected an invalid body, got $other")
    }
