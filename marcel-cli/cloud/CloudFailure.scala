package marcel.cli.cloud

import java.nio.file.Path

/** Why a Marcel Cloud command did not finish. */
enum CloudFailure:
  case NoAddress
  case BadAddress(text: String)
  case NotSignedIn
  case UnreadableCredential(file: Path)
  case Unreachable(address: CloudAddress, detail: String)
  case UnexpectedAnswer(status: Int)
  case InvalidToken
  case LoginRequired
  case LoginDenied
  case LoginExpired
  case AppNotFound(app: String)
  case TokenNotFound(id: String)
  case InvalidRequest(detail: String)

  def exitCode: Int = this match
    case NoAddress | BadAddress(_) | InvalidRequest(_) => 4
    case NotSignedIn | InvalidToken | LoginRequired => 8
    case UnreadableCredential(_) | Unreachable(_, _) | UnexpectedAnswer(_) | LoginDenied |
        LoginExpired | AppNotFound(_) | TokenNotFound(_) =>
      1

  override def toString: String = this match
    case NoAddress => "Set MARCEL_CLOUD_URL to the address of Marcel Cloud."
    case BadAddress(text) =>
      s"MARCEL_CLOUD_URL must be an https address without a path, not '$text'."
    case NotSignedIn => "You are not signed in. Run: marcel login"
    case UnreadableCredential(file) =>
      s"$file does not hold a valid sign-in. Delete it and run: marcel login"
    case Unreachable(address, detail) => s"${address.value} did not answer: $detail"
    case UnexpectedAnswer(status) => s"Marcel Cloud gave an unexpected answer (HTTP $status)."
    case InvalidToken => "The token is invalid, expired or revoked. Run: marcel login"
    case LoginRequired =>
      "Only a browser sign-in can manage tokens. Unset MARCEL_TOKEN and run: marcel login"
    case LoginDenied => "The sign-in was refused in the browser."
    case LoginExpired => "The code expired. Run marcel login again."
    case AppNotFound(app) => s"Your account has no app named $app."
    case TokenNotFound(id) => s"Your account has no token $id. See: marcel token list"
    case InvalidRequest(detail) => s"Marcel Cloud refused the request: $detail"
