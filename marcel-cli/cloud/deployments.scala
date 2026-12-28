package marcel.cli.cloud

import io.circe.{Decoder, Encoder}
import io.circe.derivation.{Configuration, ConfiguredDecoder, ConfiguredEnumDecoder}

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

/** `detail` may have many lines, such as the end of a build log. */
final case class DeploymentProblem(code: DeploymentFailureCode, detail: String) derives Decoder

enum DeploymentFailureCode:
  case Superseded, Interrupted, BundleDamaged, BundleRefused, SetupFailed, PublishFailed,
    AppSilent, AdministratorFailed, Internal

  /** A code from a Marcel Cloud newer than this CLI. */
  case Unknown(code: String)

object DeploymentFailureCode:
  given Decoder[DeploymentFailureCode] = Decoder[String].map {
    case "SUPERSEDED" => Superseded
    case "INTERRUPTED" => Interrupted
    case "BUNDLE_DAMAGED" => BundleDamaged
    case "BUNDLE_REFUSED" => BundleRefused
    case "SETUP_FAILED" => SetupFailed
    case "PUBLISH_FAILED" => PublishFailed
    case "APP_SILENT" => AppSilent
    case "ADMINISTRATOR_FAILED" => AdministratorFailed
    case "INTERNAL" => Internal
    case code => Unknown(code)
  }

/** The administrator that a deploy created: `CreatedWithoutPassword` when the app has no email
  * sign-in, so that the offered password opens nothing.
  */
enum AdministratorOutcome:
  case Created, CreatedWithoutPassword

object AdministratorOutcome:
  private given Configuration = Configuration.default.withSnakeCaseConstructorNames
  given Decoder[AdministratorOutcome] = ConfiguredEnumDecoder.derived

enum DeploymentState:
  case AwaitingBundle, Running

  /** `administrator` is absent when this deploy created none. */
  case Live(administrator: Option[AdministratorOutcome])
  case Failed(failure: DeploymentProblem)

object DeploymentState:
  private given Configuration =
    Configuration.default.withDiscriminator("kind").withSnakeCaseConstructorNames
  given Decoder[DeploymentState] = ConfiguredDecoder.derived

private[cloud] final case class DeploymentAnswer(deployment: Deployment) derives Decoder
private[cloud] final case class CreatedApp(app: CloudApp) derives Decoder
private[cloud] final case class NewApp(slug: CloudAppSlug) derives Encoder
