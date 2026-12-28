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
      extends CloudFailure(4, s"Marcel Cloud refused the request: $detail")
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
  case TokenNotFound(id: CloudTokenId)
      extends CloudFailure(1, s"Your account has no token ${id.value}. See: marcel token list")

  override def toString: String = message

object CloudFailure:
  private def replacing(source: TokenSource): String = source match
    case TokenSource.Environment =>
      "MARCEL_TOKEN is invalid, expired or revoked. Set a new token, or unset it and run: " +
        "marcel login"
    case TokenSource.SignIn => "Your sign-in is invalid, expired or revoked. Run: marcel login"
