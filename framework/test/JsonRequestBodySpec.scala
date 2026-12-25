package marcel.test

import io.circe.Decoder
import marcel.contracts.JsonRequestBody
import munit.FunSuite

class JsonRequestBodySpec extends FunSuite:

  private final case class Named(name: String) derives Decoder

  test("a body its decoder reads decodes to the value") {
    assertEquals(JsonRequestBody.decode[Named]("""{"name":"Ana"}"""), Right(Named("Ana")))
  }

  test("each unreadable body fails with the message of http4s's circe decoder") {
    val expectedMessageByBody = List(
      "" -> "Malformed message body: Invalid JSON: empty body",
      "  " -> "Malformed message body: Invalid JSON",
      "{" -> "Malformed message body: Invalid JSON",
      "{}" -> "Invalid message body: Could not decode JSON: {\n  \n}",
      """{"name":1}""" -> "Invalid message body: Could not decode JSON: {\n  \"name\" : 1\n}"
    )
    expectedMessageByBody.foreach { (rawBody, expectedMessage) =>
      assertEquals(JsonRequestBody.decode[Named](rawBody), Left(expectedMessage), rawBody)
    }
  }
