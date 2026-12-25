package marcel.test

import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.core.*
import marcel.codec.Codecs.given
import marcel.i18n.{Arg, FrameworkCopy, Message, TestMessages}
import munit.FunSuite

import java.nio.file.{Files, Path}
import java.time.Instant

class OperationErrorCodecSpec extends FunSuite:

  private def roundTrip(error: OperationError): OperationError =
    error.asJson.as[OperationError].fold(failure => fail(failure.getMessage), identity)

  test("a Field error round-trips with its message and arguments"):
    val error = OperationError.Field(
      "startAt",
      "SLOT_TAKEN",
      TestMessages.text(
        "The {time} slot is already taken.",
        "time" -> Arg.Instant(Instant.ofEpochMilli(0))
      )
    )
    assertEquals(roundTrip(error), error)

  test("every variant round-trips"):
    val errors = List(
      OperationError
        .Field("name", "EMPTY_NAME", TestMessages.text("Name cannot be empty.")),
      OperationError.Form(
        "INVALID_FORM",
        TestMessages.text("The form has {count} errors", "count" -> 2)
      ),
      OperationError.Reference(
        EntityName("service"),
        Ref("s1"),
        "NOT_FOUND",
        TestMessages.text("Service not found.")
      ),
      OperationError
        .Permission("REQUIRES_LOGIN", TestMessages.text("Sign in first.")),
      OperationError.Conflict(
        Some("status"),
        "ILLEGAL_TRANSITION",
        TestMessages.text("Cannot confirm this.")
      )
    )
    errors.foreach(error => assertEquals(roundTrip(error), error))

  test("a defect crosses the wire with its fixed sentence and without its diagnostic"):
    val defect = OperationError.defect(DefectCode.AppEventUnhandled, "no EventHandler for 'Paid'")
    assertEquals(
      defect.asJson,
      Json.obj(
        "kind" -> "defect".asJson,
        "code" -> "APP_EVENT_UNHANDLED".asJson,
        "message" -> Message(FrameworkCopy.serverError).asJson
      )
    )
    assertEquals(roundTrip(defect), OperationError.Defect(DefectCode.AppEventUnhandled, None))

  test("a wire defect with an unknown code reads as a form error with the fixed sentence"):
    assertEquals(
      Json
        .obj("kind" -> "defect".asJson, "code" -> "NOT_A_DEFECT".asJson)
        .as[OperationError],
      Right(OperationError.Form("NOT_A_DEFECT", Message(FrameworkCopy.serverError)))
    )

  test("a command.rejected event keeps a defect's diagnostic in the log"):
    val event = rejectedEvent(
      List(OperationError.defect(DefectCode.AppEventUnhandled, "no EventHandler for 'Paid'"))
    )
    assertEquals(
      event.asJson.hcursor.downField("errors").downArray.focus,
      Some(
        Json.obj(
          "kind" -> "defect".asJson,
          "code" -> "APP_EVENT_UNHANDLED".asJson,
          "diagnostic" -> "no EventHandler for 'Paid'".asJson
        )
      )
    )
    assertEquals(event.asJson.as[Event], Right(event))

  test("a defect without a diagnostic is never written to the log"):
    intercept[IllegalStateException](
      rejectedEvent(List(OperationError.Defect(DefectCode.MissingSecret, None))).asJson
    )

  test("a defect shows the fixed sentence and keeps its diagnostic for developers"):
    val defect = OperationError.defect(DefectCode.MissingSecret, "STRIPE_KEY is not bound")
    assertEquals(OperationError.message(defect), Message(FrameworkCopy.serverError))
    assertEquals(OperationError.code(defect), "MISSING_SECRET")
    assertEquals(OperationError.diagnosticLine(defect), "MISSING_SECRET: STRIPE_KEY is not bound")
    assertEquals(
      OperationError.diagnosticLine(OperationError.Defect(DefectCode.MissingSecret, None)),
      "MISSING_SECRET"
    )

  test("a stored defect with an unknown code reads as a form error keeping its diagnostic"):
    val stored = rejectedEvent(Nil).asJson.deepMerge(
      Json.obj(
        "errors" -> Json.arr(
          Json.obj(
            "kind" -> "defect".asJson,
            "code" -> "NOT_A_DEFECT".asJson,
            "diagnostic" -> "d".asJson
          )
        )
      )
    )
    assertEquals(
      stored.as[Event].map(errorsOf),
      Right(
        List(OperationError.Form("NOT_A_DEFECT", Message(FrameworkCopy.serverError), Some("d")))
      )
    )

  test("a stored defect without a diagnostic fails to decode"):
    val stored = rejectedEvent(Nil).asJson.deepMerge(
      Json.obj(
        "errors" -> Json.arr(Json.obj("kind" -> "defect".asJson, "code" -> "MISSING_SECRET".asJson))
      )
    )
    assert(stored.as[Event].isLeft)

  private def rejectedEvent(errors: List[OperationError]): Event =
    Event.CommandRejected(
      EventEnvelope(
        EventId("01a21f30-0000-7000-8000-000000000009"),
        t = Instant.ofEpochMilli(1793727928679L),
        txn = TxnId("01a21f30-0000-7000-8000-000000000009"),
        causation = None
      ),
      CommandName("create_note"),
      Map.empty,
      None,
      errors,
      ClientReqId("client-Z")
    )

  test("lineWithoutDetail is the diagnostic line without detail"):
    val error = OperationError.Form("X", TestMessages.text("Hi"), detail = Some("stack"))
    assertEquals(OperationError.diagnosticLine(error), "X: Hi (stack)")
    assertEquals(OperationError.lineWithoutDetail(error), "X: Hi")
    assertEquals(
      OperationError.lineWithoutDetail(OperationError.defect(DefectCode.MissingSecret, "unbound")),
      "MISSING_SECRET: unbound"
    )

  test("a stored refusal of unknown kind replays with the server-error sentence and its kind"):
    assertEquals(
      storedWithErrors(Json.obj("kind" -> "mystery".asJson)).as[Event].map(errorsOf),
      Right(
        List(
          OperationError.Form(
            FrameworkErrors.Unknown,
            Message(FrameworkCopy.serverError),
            Some("unknown error kind: mystery")
          )
        )
      )
    )

  test("a stored refusal of unknown kind with a message replays as that message"):
    val stored = storedWithErrors(
      Json.obj("kind" -> "mystery".asJson, "code" -> "C".asJson, "message" -> "legacy".asJson)
    )
    assertEquals(
      stored.as[Event].map(errorsOf),
      Right(List(OperationError.Form("C", TestMessages.text("legacy"))))
    )

  private def storedWithErrors(errors: Json*): Json =
    rejectedEvent(Nil).asJson.deepMerge(Json.obj("errors" -> Json.arr(errors*)))

  private val writtenBy107: List[List[OperationError]] = List(
    List(
      OperationError.Form(
        "HANDLER_THREW",
        TestMessages.text("Handler 'create_note' failed: IllegalStateException: boom")
      ),
      OperationError.Field("title", "TITLE_EMPTY", TestMessages.text("Title is required"))
    ),
    List(
      OperationError.Form(
        "INVALID_ARGS",
        TestMessages.text("invalid args: Missing required field")
      ),
      OperationError.Field("age", "INVALID_ARGS", TestMessages.text("invalid args: Int"))
    ),
    List(
      OperationError.Form(
        "MISSING_SECRET",
        TestMessages.text("STRIPE_KEY is not bound to this app")
      ),
      OperationError.Permission(
        "ASYNC_WRITE_SCOPE_DENIED",
        TestMessages.text("system async authority does not permit effect 'SendEmail'")
      ),
      OperationError.Permission(
        "ASYNC_WRITE_SCOPE_DENIED",
        Message(FrameworkCopy.asyncWriteScopeDenied, "entity" -> "note")
      )
    )
  )

  test("the 107.1.0 fixture holds exactly what the 107.1.0 refusal encoder wrote"):
    val stored = frozenLines("command-rejected-107.1.0.ndjson").map(line =>
      io.circe.parser
        .parse(line)
        .flatMap(_.hcursor.get[Json]("errors"))
        .fold(e => fail(e.getMessage), identity)
    )
    assertEquals(stored, writtenBy107.map(_.asJson))

  test("command.rejected events persisted by 107.1.0 read back as they were written"):
    assertEquals(frozenEvents("command-rejected-107.1.0.ndjson").map(errorsOf), writtenBy107)

  test("a command.rejected event with bare-string messages reads them as source text"):
    assertEquals(
      frozenEvents("command-rejected-bare-message.ndjson").map(errorsOf),
      List(writtenBy107.head)
    )

  test("command.rejected events with every 108.0.0 defect code decode and re-encode byte for byte"):
    val lines = frozenLines("command-rejected-108.0.0.ndjson")
    val events =
      lines.map(line => decode[Event](line).fold(error => fail(error.getMessage), identity))
    assertEquals(
      events.map(errorsOf).head,
      List(
        OperationError.defect(
          DefectCode.CaptureSourceFieldMissing,
          "capture source documentDraft.description is missing"
        )
      )
    )
    assertEquals(
      events.map(errorsOf)(1).collect { case OperationError.Defect(code, _) => code.wire },
      List(
        "INVALID_ARGS",
        "HANDLER_THREW",
        "QUERY_THREW",
        "INTERNAL_EVENT_DRAFT",
        "CLIENT_REQ_ID_CONFLICT",
        "MISSING_SECRET",
        "FILE_UPLOAD_NOT_PERFORMED",
        "FILE_STORAGE_MISSING",
        "SCOPES_WRITE_FORBIDDEN",
        "APP_EVENT_UNHANDLED",
        "EFFECT_HANDLER_UNREGISTERED",
        "JOB_HANDLER_UNREGISTERED",
        "EFFECT_TYPE_RESERVED",
        "JOB_TYPE_RESERVED",
        "SENSITIVE_ARGS_CODEC_MISMATCH",
        "SCHEDULED_WRITE_TARGET_MISSING",
        "ASYNC_WRITE_SCOPE_DENIED",
        "EFFECT_DELIVERY_MODE_MISMATCH",
        "EFFECT_DATA_MODE_MISMATCH",
        "JOB_DATA_MODE_MISMATCH",
        "CAPTURE_SOURCE_FIELD_MISSING"
      )
    )
    assertEquals(events.map(_.asJson.noSpaces), lines)

  private def frozenLines(name: String): List[String] =
    Files.readString(Path.of(s"framework/test/resources/$name")).linesIterator.toList

  private def frozenEvents(name: String): List[Event] =
    frozenLines(name).map(line =>
      decode[Event](line).fold(error => fail(error.getMessage), identity)
    )

  private def errorsOf(event: Event): List[OperationError] = event match
    case rejected: Event.CommandRejected => rejected.errors
    case other => fail(s"expected command.rejected, got $other")

  test("the message is encoded as the Message object, not as a rendered string"):
    val error: OperationError =
      OperationError.Form("X", TestMessages.text("Hi {name}", "name" -> "Ana"))
    val json = error.asJson
    assertEquals(
      json.hcursor.downField("message").get[String]("source"),
      Right("Hi {name}")
    )
    assertEquals(
      json.hcursor.downField("message").downField("args").downField("name").get[String]("value"),
      Right("Ana")
    )

  test("detail never reaches the wire"):
    val error: OperationError =
      OperationError.Form(
        "X",
        TestMessages.text("public"),
        detail = Some("s3://bucket/key")
      )
    assert(!error.asJson.noSpaces.contains("bucket"), error.asJson.noSpaces)
    assertEquals(OperationError.detail(roundTrip(error)), None)

  test("a message with a context round-trips, so its catalog key survives"):
    val error: OperationError =
      OperationError.Form("X", TestMessages.inContext("verb", TestMessages.text("Open")))
    assertEquals(roundTrip(error), error)
    assertEquals(OperationError.message(roundTrip(error)).key, "verb|Open")

  test("code, message and detail read the same fields out of every variant"):
    val message = TestMessages.text("Hi {name}", "name" -> "Ana")
    val detail = Some("server-only")
    val errors: List[OperationError] = List(
      OperationError.Field("name", "X", message, detail),
      OperationError.Form("X", message, detail),
      OperationError.Reference(EntityName("service"), Ref("s1"), "X", message, detail),
      OperationError.Permission("X", message, detail),
      OperationError.Conflict(Some("status"), "X", message, detail)
    )
    errors.foreach { error =>
      assertEquals(OperationError.code(error), "X")
      assertEquals(OperationError.message(error), message)
      assertEquals(OperationError.detail(error), detail)
      assertEquals(OperationError.sourceText(error), "Hi Ana")
    }

  test("sourceText renders the English source with its arguments substituted"):
    assertEquals(
      OperationError.sourceText(
        OperationError.Form("X", TestMessages.text("Hi {name}", "name" -> "Ana"))
      ),
      "Hi Ana"
    )

  test("the offline rejection is a form-level error carrying the framework's own sentence"):
    OperationError.offline match
      case OperationError.Form(code, message, detail) =>
        assertEquals(code, "OFFLINE")
        assertEquals(message, Message(FrameworkCopy.offlineActionNotSent))
        assertEquals(detail, None)
      case other => fail(s"expected a Form error, got: $other")
    FrameworkCatalog.assertRenders(
      OperationError.message(OperationError.offline),
      "This action wasn't sent because the app was offline. Try again when you have a connection.",
      "Esta ação não foi enviada porque o app estava sem conexão. Tente novamente quando houver conexão."
    )

  test("the server-unavailable rejection is a form-level error with its own sentence"):
    OperationError.serverUnavailable match
      case OperationError.Form(code, message, detail) =>
        assertEquals(code, "SERVER_UNAVAILABLE")
        assertEquals(message, Message(FrameworkCopy.serverUnavailableActionNotSent))
        assertEquals(detail, None)
      case other => fail(s"expected a Form error, got: $other")
    FrameworkCatalog.assertRenders(
      OperationError.message(OperationError.serverUnavailable),
      "The server isn't responding — this action wasn't sent. Try again in a moment.",
      "O servidor não está respondendo — esta ação não foi enviada. Tente de novo em instantes."
    )
