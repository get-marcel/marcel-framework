package marcel.test

import io.circe.parser.decode
import io.circe.syntax.*
import marcel.auth.AdministratorLinkResponse
import munit.FunSuite

class AdministratorLinkResponseSpec extends FunSuite:

  private val link = "https://app.example.com/auth/reset-password#token=t"

  test("each outcome has one shape, with both fields"):
    List(
      AdministratorLinkResponse.NotNeeded -> """{"administrator":"not_needed","link":null}""",
      AdministratorLinkResponse.Added -> """{"administrator":"added","link":null}""",
      AdministratorLinkResponse.AwaitingPassword(link) ->
        s"""{"administrator":"awaiting_password","link":"$link"}"""
    ).foreach { (response, json) =>
      assertEquals(response.asJson.noSpaces, json)
      assertEquals(decode[AdministratorLinkResponse](json), Right(response))
    }

  test("an answer whose outcome and link disagree is not read"):
    List(
      "{}",
      s"""{"link":"$link"}""",
      s"""{"administrator":"not_needed","link":"$link"}""",
      s"""{"administrator":"added","link":"$link"}""",
      """{"administrator":"awaiting_password","link":null}"""
    ).foreach(json => assert(decode[AdministratorLinkResponse](json).isLeft, json))
