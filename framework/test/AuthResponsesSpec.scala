package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.auth.{
  AuthForbiddenCode,
  AuthForbiddenResponse,
  AuthOkResponse,
  AuthUnauthorizedCode,
  AuthUnauthorizedResponse,
  OAuthLookupFailedResponse
}
import munit.FunSuite

class AuthResponsesSpec extends FunSuite:

  private def errorField(response: Json): Either[io.circe.DecodingFailure, String] =
    response.hcursor.get[String]("error")

  test("every unauthorized code keeps its published wire name"):
    assertEquals(
      AuthUnauthorizedCode.values.toList.map(code =>
        errorField(AuthUnauthorizedResponse(code).asJson)
      ),
      List("INVALID_CREDENTIALS", "INVALID_ASSERTION", "STALE_TOKEN").map(Right(_))
    )

  test("every forbidden code keeps its published wire name"):
    assertEquals(
      AuthForbiddenCode.values.toList.map(code => errorField(AuthForbiddenResponse(code).asJson)),
      List(
        "METHOD_NOT_ENABLED",
        "REGISTRATION_CLOSED",
        "BROKER_NOT_CONFIGURED",
        "PROVIDER_NOT_ENABLED",
        "ACCOUNT_DISABLED"
      ).map(Right(_))
    )

  test("an unauthorized response is a single-field object"):
    assertEquals(
      AuthUnauthorizedResponse(AuthUnauthorizedCode.StaleToken).asJson,
      Json.obj("error" -> Json.fromString("STALE_TOKEN"))
    )

  test("a failed OAuth lookup is a single-field object"):
    assertEquals(
      OAuthLookupFailedResponse.Value.asJson,
      Json.obj("error" -> Json.fromString("OAUTH_LOOKUP_FAILED"))
    )

  test("the ok response is a single-field object"):
    assertEquals(AuthOkResponse.Value.asJson, Json.obj("ok" -> Json.fromBoolean(true)))

  test("every unauthorized and forbidden code decodes from its wire name"):
    assertEquals(
      AuthUnauthorizedCode.values.toList.map(code =>
        AuthUnauthorizedResponse(code).asJson.as[AuthUnauthorizedResponse].map(_.error)
      ),
      AuthUnauthorizedCode.values.toList.map(Right(_))
    )
    assertEquals(
      AuthForbiddenCode.values.toList.map(code =>
        AuthForbiddenResponse(code).asJson.as[AuthForbiddenResponse].map(_.error)
      ),
      AuthForbiddenCode.values.toList.map(Right(_))
    )
