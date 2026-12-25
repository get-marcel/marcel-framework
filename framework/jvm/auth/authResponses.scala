package marcel.auth

import marcel.codec.MarcelCodec
import marcel.core.FrameworkErrors
import marcel.entity.User
import marcel.contracts.WireNames

final case class AuthResponse(user: User, token: String) derives MarcelCodec

enum InternalErrorCode:
  case InternalError, RegisterLookupFailed

object InternalErrorCode extends WireNames[InternalErrorCode]:
  protected def wireValues: List[InternalErrorCode] = values.toList
  def wireName(code: InternalErrorCode): String = code match
    case InternalError => FrameworkErrors.InternalError
    case RegisterLookupFailed => "REGISTER_LOOKUP_FAILED"

// An unexpected failure gets a fixed message; the app log has the cause.
final case class InternalErrorResponse(error: InternalErrorCode, message: String)
    derives MarcelCodec

enum AuthUnauthorizedCode:
  case InvalidCredentials, InvalidAssertion, StaleToken

object AuthUnauthorizedCode extends WireNames[AuthUnauthorizedCode]:
  protected def wireValues: List[AuthUnauthorizedCode] = values.toList
  def wireName(code: AuthUnauthorizedCode): String = code match
    case InvalidCredentials => "INVALID_CREDENTIALS"
    case InvalidAssertion => "INVALID_ASSERTION"
    case StaleToken => "STALE_TOKEN"

final case class AuthUnauthorizedResponse(error: AuthUnauthorizedCode) derives MarcelCodec

enum AuthForbiddenCode:
  case MethodNotEnabled, RegistrationClosed, BrokerNotConfigured, ProviderNotEnabled,
    AccountDisabled

object AuthForbiddenCode extends WireNames[AuthForbiddenCode]:
  protected def wireValues: List[AuthForbiddenCode] = values.toList
  def wireName(code: AuthForbiddenCode): String = code match
    case MethodNotEnabled => "METHOD_NOT_ENABLED"
    case RegistrationClosed => "REGISTRATION_CLOSED"
    case BrokerNotConfigured => "BROKER_NOT_CONFIGURED"
    case ProviderNotEnabled => "PROVIDER_NOT_ENABLED"
    case AccountDisabled => "ACCOUNT_DISABLED"

final case class AuthForbiddenResponse(error: AuthForbiddenCode) derives MarcelCodec

enum OAuthLookupFailedCode:
  case OAuthLookupFailed

object OAuthLookupFailedCode extends WireNames[OAuthLookupFailedCode]:
  protected def wireValues: List[OAuthLookupFailedCode] = values.toList
  def wireName(code: OAuthLookupFailedCode): String = code match
    case OAuthLookupFailed => "OAUTH_LOOKUP_FAILED"

final case class OAuthLookupFailedResponse(error: OAuthLookupFailedCode) derives MarcelCodec

object OAuthLookupFailedResponse:
  val Value: OAuthLookupFailedResponse =
    OAuthLookupFailedResponse(OAuthLookupFailedCode.OAuthLookupFailed)

final case class AuthOkResponse private (ok: Boolean) derives MarcelCodec

object AuthOkResponse:
  val Value: AuthOkResponse = AuthOkResponse(true)
