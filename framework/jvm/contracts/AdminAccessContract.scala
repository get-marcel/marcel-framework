package marcel.contracts

import marcel.codec.*
import marcel.core.*
import marcel.policy.*

import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import marcel.contracts.WireNames
import marcel.contracts.MarcelCodecSchemas.given
import org.http4s.{Response, Status as HttpStatus}
import org.http4s.circe.CirceEntityCodec.circeEntityEncoder
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.Schema.annotations.description
import sttp.tapir.json.circe.*

enum RequiresLoginCode:
  case RequiresLogin

object RequiresLoginCode extends WireNames[RequiresLoginCode]:
  protected def wireValues: List[RequiresLoginCode] = values.toList
  def wireName(code: RequiresLoginCode): String = code match
    case RequiresLogin => FrameworkErrors.RequiresLogin

@description("The request carries no valid session cookie or bearer token.")
final case class RequiresLoginResponse(error: RequiresLoginCode) derives MarcelCodec, Schema

object RequiresLoginResponse:
  val Status: StatusCode = StatusCode.Unauthorized
  val Value: RequiresLoginResponse = RequiresLoginResponse(RequiresLoginCode.RequiresLogin)

enum MissingScopeCode:
  case MissingScope

object MissingScopeCode extends WireNames[MissingScopeCode]:
  protected def wireValues: List[MissingScopeCode] = values.toList
  def wireName(code: MissingScopeCode): String = code match
    case MissingScope => "MISSING_SCOPE"

@description("The signed-in user does not hold the scope the route requires.")
final case class MissingScopeResponse(error: MissingScopeCode, scope: PermissionScope)
    derives MarcelCodec,
      Schema

object MissingScopeResponse:
  val Status: StatusCode = StatusCode.Forbidden

  def apply(scope: PermissionScope): MissingScopeResponse =
    MissingScopeResponse(MissingScopeCode.MissingScope, scope)

/** The error responses of every route that requires `marcel:admin`. */
object AdminAccessContract:

  type AdminAccessError = RequiresLoginResponse | MissingScopeResponse

  val requiresLoginVariant: EndpointOutput.OneOfVariant[RequiresLoginResponse] =
    oneOfVariant(
      RequiresLoginResponse.Status,
      jsonBody[RequiresLoginResponse].description("The caller is not signed in.")
    )

  val missingScopeVariant: EndpointOutput.OneOfVariant[MissingScopeResponse] =
    oneOfVariant(
      MissingScopeResponse.Status,
      jsonBody[MissingScopeResponse].description("The caller lacks marcel:admin.")
    )

  val errorOutput: EndpointOutput[AdminAccessError] =
    oneOf[AdminAccessError](requiresLoginVariant, missingScopeVariant)

  def errorResponse(accessError: AdminAccessError): Response[IO] =
    accessError match
      case requiresLogin: RequiresLoginResponse =>
        jsonResponse(RequiresLoginResponse.Status, requiresLogin.asJson)
      case missingScope: MissingScopeResponse =>
        jsonResponse(MissingScopeResponse.Status, missingScope.asJson)

  private def jsonResponse(statusCode: StatusCode, body: Json): Response[IO] =
    Response[IO](HttpStatus.fromInt(statusCode.code).fold(throw _, identity)).withEntity(body)
