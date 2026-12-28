package marcel.cli.cloud

import cats.data.NonEmptyList
import io.circe.{Decoder, Encoder}
import io.circe.derivation.{Configuration, ConfiguredCodec, ConfiguredDecoder}

import java.time.Instant
import scala.concurrent.duration.*

/** Redeems an approved sign-in, so it prints as itself only through `value`. */
final case class DeviceCode(value: String):
  override def toString: String = "DeviceCode(hidden)"

object DeviceCode:
  given Decoder[DeviceCode] = Decoder[String].map(DeviceCode(_))

/** The answer that starts a device login (RFC 8628, section 3.2). */
final case class DeviceLogin(
    deviceCode: DeviceCode,
    userCode: String,
    verificationUri: String,
    verificationUriComplete: String,
    expiresIn: FiniteDuration,
    interval: FiniteDuration
)

object DeviceLogin:
  private given Configuration = Configuration.default.withSnakeCaseMemberNames
  private given Decoder[FiniteDuration] =
    Decoder[Int].ensure(_ > 0, "not a positive number of seconds").map(_.seconds)
  given Decoder[DeviceLogin] = ConfiguredDecoder.derived

private[cloud] final case class GrantedToken(accessToken: CloudToken)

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
  case App(appId: CloudAppId, permissions: NonEmptyList[AppPermission])

  def canPublish(app: CloudAppId): Boolean = this match
    case Login | Account => true
    case App(appId, permissions) =>
      appId == app && permissions.exists(_ == AppPermission.Publish)

/** What a new token is asked to reach. */
enum TokenScope:
  case Account
  case App(app: CloudAppSlug, permissions: NonEmptyList[AppPermission])

private given taggedByKind: Configuration =
  Configuration.default.withDiscriminator("kind").withTransformConstructorNames(_.toLowerCase)

object TokenGrant:
  given Decoder[TokenGrant] = ConfiguredDecoder.derived

object TokenScope:
  given Encoder[TokenScope] = ConfiguredCodec.derived[TokenScope]

final case class TokenSummary(
    id: CloudTokenId,
    name: String,
    grant: TokenGrant,
    expiresAt: Instant
)

object TokenSummary:
  private given Decoder[Instant] = Decoder[Long].map(Instant.ofEpochMilli)
  given Decoder[TokenSummary] = Decoder.derived

final case class CloudAccount(email: String) derives Decoder
final case class CloudAccess(account: CloudAccount, grant: TokenGrant) derives Decoder
final case class CloudApp(id: CloudAppId, slug: CloudAppSlug) derives Decoder
final case class CreatedToken(token: TokenSummary, secret: CloudToken) derives Decoder
final case class NewToken(name: String, expiresInDays: Int, scope: TokenScope) derives Encoder

private[cloud] final case class AppList(apps: List[CloudApp]) derives Decoder
private[cloud] final case class TokenList(tokens: List[TokenSummary]) derives Decoder
