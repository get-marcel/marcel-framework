package marcel.contracts

import marcel.codec.*

import marcel.appaccess.AppAccessOverview
import marcel.contracts.AppServedContract.RequestActor
import marcel.contracts.WireNames
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.Schema.annotations.description
import sttp.tapir.json.circe.*
import sttp.tapir.server.http4s.*

enum SupervisorOnlyCode:
  case SupervisorOnly

object SupervisorOnlyCode extends WireNames[SupervisorOnlyCode]:
  protected def wireValues: List[SupervisorOnlyCode] = values.toList
  def wireName(code: SupervisorOnlyCode): String = code match
    case SupervisorOnly => "SUPERVISOR_ONLY"

@description("Only App Supervision's token may call the route; no signed-in user may.")
final case class SupervisorOnlyResponse(error: SupervisorOnlyCode) derives MarcelCodec, Schema

object SupervisorOnlyResponse:
  val Status: StatusCode = StatusCode.Forbidden
  val Value: SupervisorOnlyResponse = SupervisorOnlyResponse(SupervisorOnlyCode.SupervisorOnly)

object AccessOverviewContract:

  type SupervisorAccessError = RequiresLoginResponse | SupervisorOnlyResponse

  private val supervisorAccessErrorOutput: EndpointOutput[SupervisorAccessError] =
    oneOf[SupervisorAccessError](
      oneOfVariant(
        RequiresLoginResponse.Status,
        jsonBody[RequiresLoginResponse].description("The caller sent no valid token.")
      ),
      oneOfVariant(
        SupervisorOnlyResponse.Status,
        jsonBody[SupervisorOnlyResponse].description("The caller is a signed-in user.")
      )
    )

  val appAccess =
    endpoint.get
      .in(stringToPath("__marcel") / "admin" / "access")
      .contextIn[RequestActor]()
      .errorOut(supervisorAccessErrorOutput)
      .out(jsonBody[AppAccessOverview])
      .name("appAccess")
      .description("The app's people, scope registry and declared access policy, for operators.")

  val endpoints: List[AnyEndpoint] = List(appAccess)
