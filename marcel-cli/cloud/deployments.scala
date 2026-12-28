package marcel.cli.cloud

import io.circe.{Decoder, Encoder}
import io.circe.derivation.{Configuration, ConfiguredDecoder}

import java.security.SecureRandom
import java.util.Base64

/** The password offered for an app's first administrator; it prints only through `value`. */
final case class AdministratorPassword(value: String):
  override def toString: String = "AdministratorPassword(hidden)"

object AdministratorPassword:
  private val RandomBytes = 18

  def random(): AdministratorPassword =
    val bytes = new Array[Byte](RandomBytes)
    SecureRandom().nextBytes(bytes)
    AdministratorPassword(Base64.getUrlEncoder.withoutPadding.encodeToString(bytes))

  given Encoder[AdministratorPassword] = Encoder[String].contramap(_.value)

final case class NewDeployment(
    bundle: BundleDescription,
    administratorPassword: AdministratorPassword
) derives Encoder

/** `usesAdministratorOffer` says that the password may become the way into the app. */
final case class RequestedDeployment(deployment: Deployment, usesAdministratorOffer: Boolean)
    derives Decoder

final case class Deployment(id: DeploymentId, url: String, state: DeploymentState) derives Decoder

final case class DeploymentProblem(code: String, detail: String) derives Decoder

enum DeploymentState:
  case AwaitingBundle, Running, Live
  case Failed(failure: DeploymentProblem)

object DeploymentState:
  private given Configuration =
    Configuration.default.withDiscriminator("kind").withSnakeCaseConstructorNames
  given Decoder[DeploymentState] = ConfiguredDecoder.derived

private[cloud] final case class DeploymentAnswer(deployment: Deployment) derives Decoder
private[cloud] final case class CreatedApp(app: CloudApp) derives Decoder
private[cloud] final case class NewApp(slug: CloudAppSlug) derives Encoder
