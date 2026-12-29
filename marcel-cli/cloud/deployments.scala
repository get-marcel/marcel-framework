package marcel.cli.cloud

import io.circe.{Decoder, Encoder}
import io.circe.derivation.{Configuration, ConfiguredDecoder, ConfiguredEnumDecoder}

final case class NewDeployment(bundle: BundleDescription) derives Encoder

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

/** `CreatedWithoutPassword` when the app has no email sign-in, so that nobody chooses one. */
enum AdministratorOutcome:
  case AwaitingPassword, CreatedWithoutPassword

object AdministratorOutcome:
  private given Configuration = Configuration.default.withSnakeCaseConstructorNames
  given Decoder[AdministratorOutcome] = ConfiguredEnumDecoder.derived

/** Opens the administrator's account to whoever has it, so it prints only through `value`. */
final case class AdministratorLink(value: String):
  override def toString: String = "AdministratorLink(hidden)"

object AdministratorLink:
  given Decoder[AdministratorLink] = Decoder[String].map(AdministratorLink(_))

enum DeploymentState:
  case AwaitingBundle, Running

  /** `administrator` is absent when the app needs none, or has one who can enter. Marcel Cloud
    * keeps `administratorLink` only in memory, so it can be absent for one who awaits a password.
    */
  case Live(
      administrator: Option[AdministratorOutcome],
      administratorLink: Option[AdministratorLink]
  )
  case Failed(failure: DeploymentProblem)

object DeploymentState:
  private given Configuration =
    Configuration.default.withDiscriminator("kind").withSnakeCaseConstructorNames
  given Decoder[DeploymentState] = ConfiguredDecoder.derived

private[cloud] final case class DeploymentAnswer(deployment: Deployment) derives Decoder
private[cloud] final case class CreatedApp(app: CloudApp) derives Decoder
private[cloud] final case class NewApp(slug: CloudAppSlug) derives Encoder
