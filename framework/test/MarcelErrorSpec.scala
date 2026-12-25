package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.core.*
import munit.FunSuite
import marcel.i18n.TestMessages

class MarcelErrorSpec extends FunSuite:

  // Encoder: base {code, message} shape

  test("MarcelError.Generic encodes to {code, message}") {
    val err = MarcelError.Generic("SOME_CODE", "something went wrong")
    val json = err.asJson
    assertEquals(json.hcursor.get[String]("code"), Right("SOME_CODE"))
    assertEquals(json.hcursor.get[String]("message"), Right("something went wrong"))
    assertEquals(json.asObject.map(_.size), Some(2))
  }

  // Decoder: {code, message} -> Generic

  test("Decoder produces Generic from {code, message} JSON") {
    val json = Json.obj("code" -> "FOO".asJson, "message" -> "bar".asJson)
    val decoded = json.as[MarcelError]
    assert(decoded.isRight, decoded)
    val err = decoded.toOption.get
    assertEquals(err.code, "FOO")
    assertEquals(err.message, "bar")
    assert(err.isInstanceOf[MarcelError.Generic], "expected Generic")
  }

  test("Decoder round-trips through Encoder") {
    val original = MarcelError.Generic("ROUND_TRIP", "hello")
    val decoded = original.asJson.as[MarcelError].toOption.get
    assertEquals(decoded.code, original.code)
    assertEquals(decoded.message, original.message)
  }

  test("Decoder fails on missing code field") {
    val json = Json.obj("message" -> "no code".asJson)
    assert(json.as[MarcelError].isLeft)
  }

  test("Decoder fails on missing message field") {
    val json = Json.obj("code" -> "NO_MSG".asJson)
    assert(json.as[MarcelError].isLeft)
  }

  // Contravariant encoder: subtypes encode without upcasting

  test("WriterError.TypeMismatch encodes via subtype encoder") {
    val err = WriterError.TypeMismatch("age", WriterError.TypeMismatchReason.Number)
    val json = err.asJson
    assertEquals(json.hcursor.get[String]("code"), Right("TYPE_MISMATCH"))
    assertEquals(json.hcursor.get[String]("message"), Right("age must be a number"))
  }

  test("WriterError.UnknownEntity encodes via subtype encoder") {
    val err = WriterError.UnknownEntity(EntityName("ghost"))
    val json = err.asJson
    assertEquals(json.hcursor.get[String]("code"), Right("UNKNOWN_ENTITY"))
    assert(json.hcursor.get[String]("message").toOption.get.contains("ghost"))
  }

  test("WriterError.MissingRef encodes via subtype encoder") {
    val err = WriterError.MissingRef(EntityName("user"), Ref("abc"))
    val json = err.asJson
    assertEquals(json.hcursor.get[String]("code"), Right("MISSING_REF"))
    assert(json.hcursor.get[String]("message").toOption.get.contains("user abc"))
  }

  test("WriterError.UnknownField encodes via subtype encoder") {
    val err = WriterError.UnknownField(EntityName("order"), "bogus")
    val json = err.asJson
    assertEquals(json.hcursor.get[String]("code"), Right("UNKNOWN_FIELD"))
    assert(json.hcursor.get[String]("message").toOption.get.contains("bogus"))
  }

  test("WriterError.RequiredFieldMissing encodes via subtype encoder") {
    val err = WriterError.RequiredFieldMissing(EntityName("order"), "name")
    val json = err.asJson
    assertEquals(json.hcursor.get[String]("code"), Right("REQUIRED_FIELD_MISSING"))
    assert(json.hcursor.get[String]("message").toOption.get.contains("name"))
  }

  test("WriterError.InvalidEnumValue encodes via subtype encoder") {
    val err = WriterError.InvalidEnumValue("status", List("a", "b"))
    val json = err.asJson
    assertEquals(json.hcursor.get[String]("code"), Right("INVALID_ENUM_VALUE"))
    assert(json.hcursor.get[String]("message").toOption.get.contains("a, b"))
  }

  test("WriterError.RefNotFound encodes via subtype encoder") {
    val err = WriterError.RefNotFound("author", "u1", EntityName("user"))
    val json = err.asJson
    assertEquals(json.hcursor.get[String]("code"), Right("REF_NOT_FOUND"))
    assert(json.hcursor.get[String]("message").toOption.get.contains("author"))
  }

  // Standalone framework errors

  test("UnknownCommandError encodes with code and command in message") {
    val err = UnknownCommandError(CommandName("doStuff"))
    val json = err.asJson
    assertEquals(json.hcursor.get[String]("code"), Right("UNKNOWN_COMMAND"))
    assert(json.hcursor.get[String]("message").toOption.get.contains("doStuff"))
    assertEquals(err.command, CommandName("doStuff"))
  }

  test("InvalidUrlError encodes with code and url in message") {
    val err = InvalidUrlError("not://valid", "parse failure")
    val json = err.asJson
    assertEquals(json.hcursor.get[String]("code"), Right("INVALID_URL"))
    assert(json.hcursor.get[String]("message").toOption.get.contains("not://valid"))
  }

  test("CommandRejectedError encodes with code from first error") {
    val err = CommandRejectedError(
      List(
        OperationError.Form(
          "DUPLICATE_NAME",
          TestMessages.text("name already taken")
        )
      )
    )
    val json = err.asJson
    assertEquals(json.hcursor.get[String]("code"), Right("DUPLICATE_NAME"))
    assertEquals(err.errors.size, 1)
  }

  test("CommandRejectedError with empty errors list uses REJECTED fallback") {
    val err = CommandRejectedError(Nil)
    assertEquals(err.code, "REJECTED")
    assertEquals(err.message, "command rejected")
  }

  // Subtype encoder round-trips through the decoder

  test("subtype encode -> decode round-trip preserves code and message") {
    val errors: List[MarcelError] = List(
      WriterError.TypeMismatch("x", WriterError.TypeMismatchReason.Number),
      WriterError.UnknownEntity(EntityName("ghost")),
      UnknownCommandError(CommandName("nope")),
      InvalidUrlError("://", "no scheme")
    )
    errors.foreach { original =>
      val decoded = original.asJson.as[MarcelError].toOption.get
      assertEquals(
        decoded.code,
        original.code,
        s"code mismatch for ${original.getClass.getSimpleName}"
      )
      assertEquals(
        decoded.message,
        original.message,
        s"message mismatch for ${original.getClass.getSimpleName}"
      )
    }
  }

  // App Supervision error tests (AppNotFoundError, etc.) live in
  // app-supervision's own test suite — those types are not on the framework test classpath.

  // MarcelError is a proper Throwable

  test("MarcelError subtypes are throwable with getMessage = message") {
    val err: Throwable = WriterError.UnknownEntity(EntityName("x"))
    assertEquals(err.getMessage, "Unknown entity x")
  }

  test("MarcelError can be caught as RuntimeException") {
    val err: RuntimeException = UnknownCommandError(CommandName("y"))
    assertEquals(err.getMessage, "unknown command: y")
  }
