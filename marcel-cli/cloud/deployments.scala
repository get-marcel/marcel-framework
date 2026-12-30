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

/** Opens the administrator's account to whoever has it, so it prints only through `value`. */
final case class AdministratorLink(value: String):
  override def toString: String = "AdministratorLink(hidden)"

object AdministratorLink:
  given Decoder[AdministratorLink] = Decoder[String].map(AdministratorLink(_))

/** What a deploy did about the app's first administrator. */
enum AdministratorOutcome:
  /** The person is the administrator, and enters with the app's own sign-in method. */
  case Created

  /** Without `link`, only another deploy gives one. */
  case AwaitingPassword(link: Option[AdministratorLink])
  case Refused

enum DeploymentState:
  case AwaitingBundle, Running

  /** `administrator` is absent when the app needs none, or has one who can enter. */
  case Live(administrator: Option[AdministratorOutcome])
  case Failed(failure: DeploymentProblem)

object DeploymentState:
  private enum Administrator:
    case Created, CreatedWithoutPassword, AwaitingPassword, Refused

  private object Administrator:
    private given Configuration = Configuration.default.withSnakeCaseConstructorNames
    given Decoder[Administrator] = ConfiguredEnumDecoder.derived

  private given Decoder[Live] =
    Decoder
      .forProduct2("administrator", "administratorLink")(
        (administrator: Option[Administrator], link: Option[AdministratorLink]) =>
          administrator -> link
      )
      .emap {
        case (Some(Administrator.AwaitingPassword), link) =>
          Right(Live(Some(AdministratorOutcome.AwaitingPassword(link))))
        case (_, Some(_)) => Left("a link for an administrator who awaits no password")
        case (Some(Administrator.Created | Administrator.CreatedWithoutPassword), None) =>
          Right(Live(Some(AdministratorOutcome.Created)))
        case (Some(Administrator.Refused), None) => Right(Live(Some(AdministratorOutcome.Refused)))
        case (None, None) => Right(Live(None))
      }

  private given Configuration =
    Configuration.default.withDiscriminator("kind").withSnakeCaseConstructorNames
  given Decoder[DeploymentState] = ConfiguredDecoder.derived

private[cloud] final case class DeploymentAnswer(deployment: Deployment) derives Decoder
private[cloud] final case class CreatedApp(app: CloudApp) derives Decoder
private[cloud] final case class NewApp(slug: CloudAppSlug) derives Encoder
