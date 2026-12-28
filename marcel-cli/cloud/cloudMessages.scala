package marcel.cli.cloud

import io.circe.{Decoder, Encoder}
import io.circe.derivation.{Configuration, ConfiguredCodec, ConfiguredDecoder}

/** The answer that starts a device login (RFC 8628, section 3.2). */
final case class DeviceLogin(
    deviceCode: String,
    userCode: String,
    verificationUri: String,
    verificationUriComplete: String,
    expiresIn: Long,
    interval: Long
)

object DeviceLogin:
  private given Configuration = Configuration.default.withSnakeCaseMemberNames
  given Decoder[DeviceLogin] = ConfiguredDecoder.derived

private[cloud] final case class GrantedToken(accessToken: String)

private[cloud] object GrantedToken:
  private given Configuration = Configuration.default.withSnakeCaseMemberNames
  given Decoder[GrantedToken] = ConfiguredDecoder.derived

private[cloud] final case class ErrorAnswer(error: String, detail: Option[String]) derives Decoder

enum AppPermission(val wireName: String):
  case Read extends AppPermission("app:read")
  case Edit extends AppPermission("app:edit")
  case Publish extends AppPermission("app:publish")

object AppPermission:
  given Encoder[AppPermission] = Encoder[String].contramap(_.wireName)
  given Decoder[AppPermission] =
    Decoder[String].emap(name => values.find(_.wireName == name).toRight(s"unknown: $name"))

/** What a token may do, as Marcel Cloud reports it. */
enum TokenGrant:
  case Login
  case Account
  case App(appId: String, permissions: List[AppPermission])

/** What a new token is asked to reach. */
enum TokenScope:
  case Account
  case App(app: String, permissions: List[AppPermission])

private given taggedByKind: Configuration =
  Configuration.default.withDiscriminator("kind").withTransformConstructorNames(_.toLowerCase)

object TokenGrant:
  given Decoder[TokenGrant] = ConfiguredDecoder.derived

object TokenScope:
  given Encoder[TokenScope] = ConfiguredCodec.derived[TokenScope]

final case class CloudAccount(email: String) derives Decoder
final case class CloudAccess(account: CloudAccount, grant: TokenGrant) derives Decoder
final case class CloudApp(id: String, slug: String) derives Decoder
final case class TokenSummary(id: String, name: String, grant: TokenGrant, expiresAt: Long)
    derives Decoder
final case class CreatedToken(token: TokenSummary, secret: String) derives Decoder
final case class NewToken(name: String, expiresInDays: Int, scope: TokenScope) derives Encoder

private[cloud] final case class AppList(apps: List[CloudApp]) derives Decoder
private[cloud] final case class TokenList(tokens: List[TokenSummary]) derives Decoder
