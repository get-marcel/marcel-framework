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
      assert(JsonRequestBody.decode[Json](text).isLeft)
      assert(WebhookRequest.of(text.getBytes("UTF-8"), Nil, Map.empty).bodyJson.isLeft)
    }

  test("a request body is read up to the level limit and refused beyond it"):
    for
      read <- IO.traverse(deepest)(text => request(text).attemptAs[Json].value)
      refused <- IO.traverse(tooDeep)(text => request(text).attemptAs[Json].value)
    yield
      assertEquals(read.map(_.toOption), deepest.map(io.circe.parser.parse(_).toOption))
      refused.foreach {
        case Left(MalformedMessageBodyFailure(_, _)) => ()
        case other => fail(s"expected a malformed body, got $other")
      }

  test("a body its decoder cannot read is invalid, not malformed"):
    request("""{"name":1}""").attemptAs[Named].value.map {
      case Left(InvalidMessageBodyFailure(_, Some(_))) => ()
      case other => fail(s"expected an invalid body, got $other")
    }
