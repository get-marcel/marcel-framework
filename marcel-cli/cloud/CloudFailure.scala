package marcel.cli.cloud

import java.nio.file.Path

/** A failure exits with 8 when only a new sign-in or token helps, 4 when an option or a setting is
  * wrong, and 1 otherwise.
  */
enum CloudFailure(val exitCode: Int, message: String):
  case NoAddress extends CloudFailure(4, "Set MARCEL_CLOUD_URL to the address of Marcel Cloud.")
  case BadAddress(text: String)
      extends CloudFailure(
        4,
        s"MARCEL_CLOUD_URL must be an https address without a path, not '$text'."
      )
  case BadEnvironmentToken
      extends CloudFailure(
        4,
        "MARCEL_TOKEN does not hold a token: it has spaces, line breaks or other characters " +
          "that no token has. Set it again, or unset it."
      )
  case InvalidRequest(detail: String)
      extends CloudFailure(
        4,
        CloudFailure.withDetail("Marcel Cloud refused the request.", detail)
      )
  case NotSignedIn extends CloudFailure(8, "You are not signed in. Run: marcel login")
  case InvalidToken(source: TokenSource) extends CloudFailure(8, CloudFailure.replacing(source))
  case LoginRequired
      extends CloudFailure(
        8,
        "Only a browser sign-in can manage tokens. Unset MARCEL_TOKEN and run: marcel login"
      )
  case UnreadableCredential(file: Path)
      extends CloudFailure(8, s"$file does not hold a valid sign-in. Run: marcel login")
  case InaccessibleCredential(file: Path, detail: String)
      extends CloudFailure(
        1,
        s"Cannot use $file ($detail). Check its folder, or set MARCEL_HOME to another one."
      )
  case Unreachable(address: CloudAddress, detail: String)
      extends CloudFailure(1, s"${address.value} did not answer: $detail")
  case Unavailable(status: Int)
      extends CloudFailure(
        1,
        s"Marcel Cloud cannot answer now (HTTP $status). Try again in a few minutes."
      )
  case UnexpectedAnswer(status: Int)
      extends CloudFailure(1, s"Marcel Cloud gave an unexpected answer (HTTP $status).")
  case LoginDenied extends CloudFailure(1, "The sign-in was refused in the browser.")
  case LoginExpired extends CloudFailure(8, "The code expired. Run marcel login again.")
  case LoginUnconfirmed(address: CloudAddress)
      extends CloudFailure(
        8,
        "The sign-in did not reach this machine. If you approved it in the browser, it may " +
          s"still be valid. ${Revocation.byHand(address)}"
      )
  case UnsavedSignIn(cause: CloudFailure, address: CloudAddress)
      extends CloudFailure(
        cause.exitCode,
        s"$cause\n${address.value} did not confirm that it revoked the new sign-in. " +
          Revocation.byHand(address)
      )
  case AppNotFound(app: CloudAppSlug)
      extends CloudFailure(1, s"Your account has no app named ${app.value}.")
  case NotAllowed
      extends CloudFailure(8, "This token may not do that. Use another one, or run: marcel login")
  case HostingOff extends CloudFailure(1, "This Marcel Cloud does not host apps.")
  case AppNameNeeded
      extends CloudFailure(4, "The first deploy to Marcel Cloud needs --name, the app's address.")
  case AppNameTaken(app: CloudAppSlug)
      extends CloudFailure(1, s"The name ${app.value} is taken. Choose another --name.")
  case AppAlreadyYours(app: CloudAppSlug, file: Path)
      extends CloudFailure(
        1,
        s"You already have an app named ${app.value}. If it is the one in this folder, put " +
          s"""{"app": "${app.value}"} in $file. If not, choose another --name."""
      )
  case OtherApp(current: CloudAppSlug, file: Path)
      extends CloudFailure(4, s"$file says this app is ${current.value}. Leave out --name.")
  case BadAppFile(file: Path)
      extends CloudFailure(4, s"""$file must hold {"app": "NAME"} and nothing else.""")
  case InaccessibleAppFile(file: Path, detail: String)
      extends CloudFailure(1, s"Cannot use $file: $detail")
  case UnreadableBundle(file: Path, detail: String)
      extends CloudFailure(1, s"Cannot read the built app in $file: $detail")
  case DeploymentRunning(app: CloudAppSlug)
      extends CloudFailure(
        1,
        s"Another deploy of ${app.value} is running. Try again when it ends."
      )
  case DeploymentUnconfirmed(app: CloudAppSlug)
      extends CloudFailure(
        1,
        s"Marcel Cloud did not say how the deploy of ${app.value} ended. Open the app to see, " +
          "or deploy again."
      )
  case DeploymentFailed(app: CloudAppSlug, problem: DeploymentProblem)
      extends CloudFailure(1, CloudFailure.explaining(app, problem))
  case TokenNotFound(id: CloudTokenId)
      extends CloudFailure(1, s"Your account has no token ${id.value}. See: marcel token list")

  override def toString: String = message

object CloudFailure:
  private val TryAgainOrAsk =
    "Deploy again. If it fails the same way, ask whoever runs this Marcel Cloud."

  private def explaining(app: CloudAppSlug, problem: DeploymentProblem): String =
    val summary = problem.code match
      case DeploymentFailureCode.Superseded => s"A newer deploy of ${app.value} replaced this one."
      case DeploymentFailureCode.Interrupted =>
        "Marcel Cloud restarted during the deploy. Deploy again."
      case DeploymentFailureCode.BundleDamaged => "The app did not arrive whole. Deploy again."
      case DeploymentFailureCode.BundleRefused => "Marcel Cloud refused the built app."
      case DeploymentFailureCode.SetupFailed =>
        s"Marcel Cloud could not prepare a place for ${app.value}. $TryAgainOrAsk"
      case DeploymentFailureCode.PublishFailed => s"${app.value} could not be built or started."
      case DeploymentFailureCode.AppSilent => s"${app.value} was published, but does not answer."
      case DeploymentFailureCode.AdministratorFailed =>
        s"${app.value} is running, but its first administrator may not exist. Deploy again."
      case DeploymentFailureCode.Internal =>
        s"Marcel Cloud broke while it deployed ${app.value}. $TryAgainOrAsk"
      case DeploymentFailureCode.Unknown(code) => s"The deploy of ${app.value} failed ($code)."
    withDetail(summary, problem.detail)

  // The indent keeps text from Marcel Cloud apart from the CLI's own.
  private def withDetail(summary: String, detail: String): String =
    (summary +: detail.linesIterator.map(line => s"    $line").toList).mkString("\n")

  private def replacing(source: TokenSource): String = source match
    case TokenSource.Environment =>
      "MARCEL_TOKEN is invalid, expired or revoked. Set a new token, or unset it and run: " +
        "marcel login"
    case TokenSource.SignIn => "Your sign-in is invalid, expired or revoked. Run: marcel login"
