package marcel.auth

import io.circe.{Codec, Decoder, DecodingFailure, Encoder, Json}
import io.circe.syntax.*
import marcel.codec.MarcelCodec
import marcel.entity.User
import marcel.server.{OperationRejectedBody, RequestOrigin}
import marcel.values.Email
import marcel.contracts.{
  AppServedSchemas,
  InvalidRequestBodyResponse,
  JsonRequestBody,
  MarcelCodecSchemas,
  WireNames
}
import marcel.contracts.ProductSchemas.{field, nullableField, product}
import sttp.model.StatusCode
import sttp.model.headers.CookieValueWithMeta
import sttp.tapir.*
import sttp.tapir.Schema.SName
import sttp.tapir.Schema.annotations.description
import sttp.tapir.SchemaType.{SCoproduct, SchemaWithValue}
import sttp.tapir.json.circe.*

import AppServedSchemas.given
import MarcelCodecSchemas.given

// Only a new account takes the password; without one it starts as a shell.
final case class BootstrapRequest(token: String, email: Email, password: Option[String])
    derives MarcelCodec

object BootstrapRequest:
  given Schema[BootstrapRequest] =
    Schema.derived[BootstrapRequest].modify(_.password)(_.nullable)

// Untagged: legacy mode signs the admin in, claim mode does not.
enum BootstrapResponse:
  case SignedIn(user: User, token: String)
  case Claimed(user: User)

object BootstrapResponse:

  private final case class ClaimedResponse(ok: Boolean, user: User) derives MarcelCodec

  private def claimedResponse(claimed: Claimed): ClaimedResponse =
    ClaimedResponse(ok = true, claimed.user)

  private val encoder: Encoder[BootstrapResponse] = Encoder.instance {
    case SignedIn(user, token) => AuthResponse(user, token).asJson
    case claimed: Claimed => claimedResponse(claimed).asJson
  }

  private val decoder: Decoder[BootstrapResponse] = Decoder.instance { cursor =>
    if cursor.downField("token").succeeded then
      cursor.as[AuthResponse].map(signedIn => SignedIn(signedIn.user, signedIn.token))
    else
      cursor.as[ClaimedResponse].flatMap { claimed =>
        Either.cond(
          claimed.ok,
          Claimed(claimed.user),
          DecodingFailure(
            DecodingFailure.Reason.WrongTypeExpectation("true", Json.False),
            cursor.downField("ok").history
          )
        )
      }
  }

  given Codec[BootstrapResponse] = Codec.from(decoder, encoder)

  private val signedInSchema: Schema[SignedIn] =
    product[SignedIn](
      "marcel.auth.BootstrapResponseSignedIn",
      field("user", summon[Schema[User]], _.user),
      field("token", Schema.schemaForString, _.token)
    )

  private val claimedSchema: Schema[Claimed] =
    product[Claimed](
      "marcel.auth.BootstrapResponseClaimed",
      field(
        "ok",
        Schema.schemaForBoolean.validate(Validator.enumeration(List(true))),
        claimedResponse(_).ok
      ),
      field("user", summon[Schema[User]], claimedResponse(_).user)
    )

  given Schema[BootstrapResponse] =
    Schema(
      SCoproduct[BootstrapResponse](List(signedInSchema, claimedSchema), None) {
        case signedIn: SignedIn => Some(SchemaWithValue(signedInSchema, signedIn))
        case claimed: Claimed => Some(SchemaWithValue(claimedSchema, claimed))
      },
      name = Some(SName("marcel.auth.BootstrapResponse"))
    )

// A signed-in admin's session cookie carries the token the body returns.
enum BootstrapGrant:
  case SignedIn(user: User, session: CookieValueWithMeta)
  case Claimed(user: User)

object BootstrapGrant:

  def toWire(grant: BootstrapGrant): (BootstrapResponse, Option[CookieValueWithMeta]) =
    grant match
      case SignedIn(user, session) =>
        (BootstrapResponse.SignedIn(user, session.value), Some(session))
      case Claimed(user) => (BootstrapResponse.Claimed(user), None)

  def fromWire(
      response: BootstrapResponse,
      session: Option[CookieValueWithMeta]
  ): DecodeResult[BootstrapGrant] =
    (response, session) match
      case (BootstrapResponse.SignedIn(user, token), Some(cookie)) if cookie.value == token =>
        DecodeResult.Value(SignedIn(user, cookie))
      case (BootstrapResponse.Claimed(user), None) => DecodeResult.Value(Claimed(user))
      case _ =>
        val responseShape = response match
          case _: BootstrapResponse.SignedIn => "a signed-in body"
          case _: BootstrapResponse.Claimed => "a claimed body"
        val sessionShape =
          if session.isDefined then "a session cookie" else "no session cookie"
        DecodeResult.Mismatch(
          "a session cookie with the body's token exactly when the admin is signed in",
          s"$responseShape with $sessionShape"
        )

final case class BootstrapStatusResponse(
    @description("Whether the app still needs its first admin to be created or claimed.")
    needsFirstAdmin: Boolean,
    @description(
      "Whether the app declares its first-admin scopes: the first admin is granted those " +
        "scopes by email, and the app needs one until a user holds all of them."
    )
    claimMode: Boolean,
    @description("The enabled social login methods, sorted by name.")
    socialMethods: List[LoginMethod],
    @description("Whether email and password sign-in is enabled.")
    emailEnabled: Boolean
) derives MarcelCodec,
      Schema

final case class AdministratorLinkRequest(token: String, email: Email) derives MarcelCodec, Schema

enum AdministratorLinkResponse:
  /** The app has no sign-in, or its administrator can already enter or left the app. */
  case NotNeeded

  /** This call made the person an administrator, and they can already enter. */
  case Added
  case AwaitingPassword(link: String)

object AdministratorLinkResponse:

  private enum Administrator:
    case NotNeeded, Added, AwaitingPassword

  private object Administrator extends WireNames[Administrator]:
    protected def wireValues: List[Administrator] = values.toList
    def wireName(administrator: Administrator): String = administrator match
      case NotNeeded => "not_needed"
      case Added => "added"
      case AwaitingPassword => "awaiting_password"

  private final case class Fields(administrator: Administrator, link: Option[String])
      derives MarcelCodec

  private def toFields(response: AdministratorLinkResponse): Fields = response match
    case NotNeeded => Fields(Administrator.NotNeeded, None)
    case Added => Fields(Administrator.Added, None)
    case AwaitingPassword(link) => Fields(Administrator.AwaitingPassword, Some(link))

  given Codec[AdministratorLinkResponse] = Codec.from(
    Decoder[Fields].emap {
      case Fields(Administrator.NotNeeded, None) => Right(NotNeeded)
      case Fields(Administrator.Added, None) => Right(Added)
      case Fields(Administrator.AwaitingPassword, Some(link)) => Right(AwaitingPassword(link))
      case Fields(administrator, link) =>
        val linkText = if link.isDefined then "a link" else "no link"
        Left(s"${Administrator.wireName(administrator)} with $linkText")
    },
    Encoder[Fields].contramap(toFields)
  )

  given Schema[AdministratorLinkResponse] =
    product[AdministratorLinkResponse](
      "marcel.auth.AdministratorLinkResponse",
      field(
        "administrator",
        summon[Schema[Administrator]].description(
          "not_needed when the app has no sign-in, or its administrator can already enter or " +
            "left the app; added when this call made the person an administrator who can already " +
            "enter; awaiting_password when they enter after choosing a password at the link."
        ),
        toFields(_).administrator
      ),
      nullableField(
        "link",
        Schema.schemaForString.description(
          "Where the administrator chooses their password: it works once, for an hour. " +
            "Null unless administrator is awaiting_password."
        ),
        toFields(_).link
      )
    )

enum BootstrapForbiddenCode:
  case BootstrapNotNeeded, BootstrapNotConfigured, InvalidBootstrapToken, MethodNotEnabled

object BootstrapForbiddenCode extends WireNames[BootstrapForbiddenCode]:
  protected def wireValues: List[BootstrapForbiddenCode] = values.toList
  def wireName(code: BootstrapForbiddenCode): String = code match
    case BootstrapNotNeeded => "BOOTSTRAP_NOT_NEEDED"
    case BootstrapNotConfigured => "BOOTSTRAP_NOT_CONFIGURED"
    case InvalidBootstrapToken => "INVALID_BOOTSTRAP_TOKEN"
    case MethodNotEnabled => "METHOD_NOT_ENABLED"

@description(
  "The app does not allow this bootstrap: BOOTSTRAP_NOT_NEEDED when it needs no first " +
    "admin, BOOTSTRAP_NOT_CONFIGURED when it has no bootstrap token, " +
    "INVALID_BOOTSTRAP_TOKEN when the token does not match, METHOD_NOT_ENABLED for a " +
    "password or a password link without email sign-in."
)
final case class BootstrapForbiddenResponse(error: BootstrapForbiddenCode)
    derives MarcelCodec,
      Schema

enum BootstrapCredentialsRejectedCode:
  case PasswordRequired, PasswordTooShort, NoLoginMethod

object BootstrapCredentialsRejectedCode extends WireNames[BootstrapCredentialsRejectedCode]:
  protected def wireValues: List[BootstrapCredentialsRejectedCode] = values.toList
  def wireName(code: BootstrapCredentialsRejectedCode): String = code match
    case PasswordRequired => "PASSWORD_REQUIRED"
    case PasswordTooShort => "PASSWORD_TOO_SHORT"
    case NoLoginMethod => "NO_LOGIN_METHOD"

@description("The app rejected the credentials; the message is its sentence for the user.")
final case class BootstrapCredentialsRejectedResponse(
    error: BootstrapCredentialsRejectedCode,
    message: String
) derives MarcelCodec,
      Schema

object BootstrapContract:

  type BootstrapErrorResponse = InvalidRequestBodyResponse | BootstrapForbiddenResponse |
    BootstrapCredentialsRejectedResponse | OperationRejectedBody | InternalErrorResponse

  private given Schema[OperationRejectedBody] =
    AppServedSchemas.operationRejectedBodySchema
      .description("The bootstrap command was rejected; each error carries its code.")

  private given Schema[InternalErrorResponse] =
    Schema
      .derived[InternalErrorResponse]
      .description("The app failed unexpectedly; its log has the cause.")

  val ForbiddenStatus: StatusCode = StatusCode.Forbidden

  val RejectedStatus: StatusCode = StatusCode.UnprocessableEntity

  private val RejectedDescription =
    "The app rejected the credentials (error) or the bootstrap command (errors)."

  private val bootstrapErrorOutput: EndpointOutput[BootstrapErrorResponse] =
    oneOf[BootstrapErrorResponse](
      InvalidRequestBodyResponse.variant,
      oneOfVariant(
        ForbiddenStatus,
        jsonBody[BootstrapForbiddenResponse].description(
          "The app does not allow this bootstrap; the error code says why."
        )
      ),
      oneOfVariant(
        RejectedStatus,
        jsonBody[BootstrapCredentialsRejectedResponse].description(RejectedDescription)
      ),
      oneOfVariant(
        RejectedStatus,
        jsonBody[OperationRejectedBody].description(RejectedDescription)
      ),
      oneOfVariant(
        StatusCode.InternalServerError,
        jsonBody[InternalErrorResponse].description("The app failed unexpectedly.")
      )
    )

  private val bootstrapPath = "__marcel" / "auth" / "bootstrap"

  val bootstrap
      : Endpoint[Unit, (BootstrapRequest, Boolean), BootstrapErrorResponse, BootstrapGrant, Any] =
    endpoint.post
      .in(bootstrapPath)
      .in(JsonRequestBody[BootstrapRequest])
      .in(extractFromRequest(request => RequestOrigin.isSecure(request)))
      .out(jsonBody[BootstrapResponse])
      .out(
        setCookieOpt(AuthMiddleware.SessionCookieName)
          .description("The admin's session, set only when the response signs the admin in.")
      )
      .mapOutDecode(BootstrapGrant.fromWire.tupled)(BootstrapGrant.toWire)
      .errorOut(bootstrapErrorOutput)
      .name("bootstrapFirstAdmin")
      .description("Create or claim the app's first admin with its bootstrap token.")

  val administratorLink: PublicEndpoint[
    AdministratorLinkRequest,
    BootstrapErrorResponse,
    AdministratorLinkResponse,
    Any
  ] =
    endpoint.post
      .in("__marcel" / "auth" / "administrator-link")
      .in(JsonRequestBody[AdministratorLinkRequest])
      .out(jsonBody[AdministratorLinkResponse])
      .errorOut(bootstrapErrorOutput)
      .name("createAdministratorLink")
      .description(
        "Create the app's first admin without a password, unless one exists, and give the link " +
          "where they choose it. Repeating it gives a new link until they can enter."
      )

  val bootstrapStatus: PublicEndpoint[Unit, Unit, BootstrapStatusResponse, Any] =
    endpoint.get
      .in("__marcel" / "auth" / "bootstrap-status")
      .out(jsonBody[BootstrapStatusResponse])
      .name("bootstrapStatus")
      .description("Whether the app still needs its first admin, and how one can sign in.")

  val endpoints: List[AnyEndpoint] = List(bootstrap, administratorLink, bootstrapStatus)
