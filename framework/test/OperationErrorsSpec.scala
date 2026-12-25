package marcel.test

import io.circe.{CursorOp, DecodingFailure, Json}
import marcel.core.{DefectCode, OperationError}
import marcel.forms.ValidationCode
import marcel.values.PhoneNumber
import marcel.i18n.{FrameworkCopy, Message}
import marcel.server.OperationErrors
import munit.FunSuite

class OperationErrorsSpec extends FunSuite:

  private def failure(message: String, history: List[CursorOp]): DecodingFailure =
    DecodingFailure(message, history)

  private def invalidArgsDefect(diagnostic: String): OperationError =
    OperationError.Defect(DefectCode.InvalidArgs, Some(diagnostic))

  private def fieldError(field: String, code: String, diagnostic: String): OperationError =
    OperationError.Field(field, code, Message(FrameworkCopy.typeMismatch), Some(diagnostic))

  test("a failure with no cursor history is a defect of whoever built the arguments"):
    assertEquals(
      OperationErrors.fromDecodingFailure(failure("Int", Nil)),
      invalidArgsDefect("invalid args: Int")
    )

  test("a failure under a field is attributed to that field, with the generic sentence"):
    assertEquals(
      OperationErrors.fromDecodingFailure(failure("Int", List(CursorOp.DownField("age")))),
      fieldError("age", "INVALID_ARGS", "invalid args: Int")
    )

  test("the first DownField in the history wins when the cursor descended several levels"):
    val history = List(CursorOp.DownArray, CursorOp.DownField("street"), CursorOp.DownField("home"))
    assertEquals(
      OperationErrors.fromDecodingFailure(failure("String", history)),
      fieldError("street", "INVALID_ARGS", "invalid args: String")
    )

  test("a history with no DownField at all is a defect"):
    assertEquals(
      OperationErrors.fromDecodingFailure(failure("String", List(CursorOp.DownArray))),
      invalidArgsDefect("invalid args: String")
    )

  test("a machine code with no field is the app's form refusal under that code"):
    assertEquals(
      OperationErrors.fromDecodingFailure(failure("OWNER_NOT_FOUND", Nil)),
      OperationError.Form("OWNER_NOT_FOUND", Message(FrameworkCopy.typeMismatch))
    )

  test("a machine code under a field keeps the field and the code, never as the sentence"):
    assertEquals(
      OperationErrors.fromDecodingFailure(
        failure("OWNER_NOT_FOUND", List(CursorOp.DownField("ownerId")))
      ),
      OperationError.Field("ownerId", "OWNER_NOT_FOUND", Message(FrameworkCopy.typeMismatch))
    )

  test("a known validation code under a field keeps its own sentence"):
    assertEquals(
      OperationErrors.fromDecodingFailure(
        failure(PhoneNumber.Code, List(CursorOp.DownField("phone")))
      ),
      OperationError.Field(
        "phone",
        PhoneNumber.Code,
        ValidationCode.InvalidPhone.message
      )
    )

  test("a decoder raising INVALID_ARGS with no field is still a defect"):
    assertEquals(
      OperationErrors.fromDecodingFailure(failure("INVALID_ARGS", Nil)),
      invalidArgsDefect("invalid args: INVALID_ARGS")
    )

  private def codeOf(message: String): String =
    OperationError.code(
      OperationErrors.fromDecodingFailure(failure(message, List(CursorOp.DownField("f"))))
    )

  test("a single uppercase letter, digits and underscores make a machine code"):
    assertEquals(codeOf("A"), "A")
    assertEquals(codeOf("E2_BIG_INPUT"), "E2_BIG_INPUT")

  test("a leading underscore or digit, a hyphen, mixed case or emptiness is no machine code"):
    List("_INTERNAL", "1_BAD", "OWNER-NOT-FOUND", "Missing required field", "").foreach(message =>
      assertEquals(codeOf(message), "INVALID_ARGS", message)
    )

  // Against a real circe decoder, so the mapping is not tested only on synthetic
  // DecodingFailures the library would never produce.

  test("a real type mismatch from a derived decoder lands on the offending field"):
    import io.circe.Codec
    final case class Args(name: String, age: Int) derives Codec.AsObject
    val decoded = summon[io.circe.Decoder[Args]]
      .decodeJson(Json.obj("name" -> Json.fromString("ada"), "age" -> Json.fromString("old")))
    decoded match
      case Right(args) => fail(s"expected a decode failure, got $args")
      case Left(error) =>
        OperationErrors.fromDecodingFailure(error) match
          case OperationError.Field(field, code, _, _) =>
            assertEquals(field, "age")
            assertEquals(code, "INVALID_ARGS")
          case other => fail(s"expected a field error, got $other")

  test("a missing required field from a derived decoder is attributed to that field"):
    import io.circe.Codec
    final case class Args(name: String, age: Int) derives Codec.AsObject
    val decoded =
      summon[io.circe.Decoder[Args]].decodeJson(Json.obj("name" -> Json.fromString("ada")))
    decoded match
      case Right(args) => fail(s"expected a decode failure, got $args")
      case Left(error) =>
        OperationErrors.fromDecodingFailure(error) match
          case OperationError.Field(field, code, _, _) =>
            assertEquals(field, "age")
            assertEquals(code, "INVALID_ARGS")
          case other => fail(s"expected a field error, got $other")
