package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.core.*
import marcel.forms.*
import marcel.server.*
import marcel.values.*
import marcel.i18n.{FrameworkCopy, Message}
import marcel.transport.OperationRejectedResponse
import munit.FunSuite

class OperationRejectedBodySpec extends FunSuite:

  private def bodyOf(errors: List[OperationError]): Json =
    OperationRejectedBody.of(errors, FrameworkCatalog.ptBr).asJson

  test("a defect answers its code and the fixed sentence, never its diagnostic"):
    val defect = OperationError.defect(
      DefectCode.HandlerThrew,
      "Handler 'x' failed: NoSuchElementException: s3://marcel-events/secret-key-material"
    )
    assertEquals(
      bodyOf(List(defect)),
      Json.obj(
        "errors" -> Json.arr(
          Json.obj(
            "kind" -> "defect".asJson,
            "code" -> "HANDLER_THREW".asJson,
            "message" -> ClientFacingErrors.PublicMessage.asJson,
            "text" -> "Algo deu errado no servidor.".asJson
          )
        )
      )
    )

  test("a defect decoded from a response has its code and no diagnostic"):
    val defect = OperationError.defect(DefectCode.MissingSecret, "STRIPE_KEY is not bound")
    assertEquals(
      bodyOf(List(defect)).as[OperationRejectedResponse].map(_.errors),
      Right(List(OperationError.Defect(DefectCode.MissingSecret, None)))
    )
    assertEquals(
      bodyOf(List(defect)).as[OperationRejectedBody].map(_.errors.map(_.error)),
      Right(List(OperationError.Defect(DefectCode.MissingSecret, None)))
    )

  test("a defect code this build does not know reads as a form error with the fixed sentence"):
    val body = Json.obj(
      "errors" -> Json.arr(
        Json.obj("kind" -> "defect".asJson, "code" -> "NEWER_DEFECT".asJson)
      )
    )
    assertEquals(
      body.as[OperationRejectedResponse].map(_.errors),
      Right(List(OperationError.Form("NEWER_DEFECT", Message(FrameworkCopy.serverError))))
    )

  test("a refusal tells an outdated page only when it is one"):
    val refusal = List(OperationError.Form("CLOSED", Message(FrameworkCopy.actionRejected)))
    val body = OperationRejectedBody.of(refusal, FrameworkCatalog.ptBr)
    assertEquals(body.asJson.hcursor.keys.map(_.toList), Some(List("errors")))
    assertEquals(
      body.asJson.as[OperationRejectedResponse],
      Right(OperationRejectedResponse(refusal, isOutdatedPage = false))
    )
    assertEquals(
      OutdatedPageRejectedBody(body.errors).asJson.as[OperationRejectedResponse],
      Right(OperationRejectedResponse(refusal, isOutdatedPage = true))
    )

  test("an app's deliberate rejection keeps its own sentence"):
    val appError = OperationError.Field(
      "phone",
      PhoneNumber.Code,
      ValidationCode.InvalidPhone.message
    )
    assertEquals(
      bodyOf(List(appError)).hcursor.downField("errors").downArray.get[Message]("message"),
      Right(ValidationCode.InvalidPhone.message)
    )
