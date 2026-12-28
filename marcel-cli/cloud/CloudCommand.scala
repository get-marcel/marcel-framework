package marcel.cli.cloud

import cats.syntax.all.*

import scala.annotation.tailrec
import scala.concurrent.duration.*

enum CloudCommand:
  case Login, Logout, WhoAmI, TokenList
  case TokenCreate(newToken: NewToken)
  case TokenRevoke(id: String)

/** Runs `marcel login`, `logout`, `whoami` and `token`. */
final class CloudCommandRunner(
    settings: CloudSettings,
    deviceName: String,
    clientFor: CloudAddress => CloudClient,
    terminal: CloudTerminal
):
  import CloudCommandRunner.*

  private val credentials = CloudCredentialStore(settings.credentialFile)

  def run(command: CloudCommand): Either[CloudFailure, CloudResult] = command match
    case CloudCommand.Login => login()
    case CloudCommand.Logout => logout()
    case CloudCommand.WhoAmI =>
      for
        session <- session()
        access <- session.client.access(session.token)
        apps <- session.client.apps(session.token)
      yield CloudResult.Identity(access, apps)
    case CloudCommand.TokenList =>
      for
        session <- session()
        tokens <- session.client.tokens(session.token)
        apps <- session.client.apps(session.token)
      yield CloudResult.Tokens(tokens, apps)
    case CloudCommand.TokenCreate(newToken) =>
      session()
        .flatMap(session => session.client.createToken(newToken, session.token))
        .map(CloudResult.TokenCreated(_))
    case CloudCommand.TokenRevoke(id) =>
      session()
        .flatMap(session => session.client.revoke(id, session.token))
        .as(CloudResult.TokenRevoked(id))

  private def login(): Either[CloudFailure, CloudResult] =
    for
      address <- settings.address.toRight(CloudFailure.NoAddress)
      client = clientFor(address)
      login <- client.startLogin(deviceName)
      _ = terminal.showLogin(login, address)
      token <- awaitToken(client, login)
      access <- client.access(token)
      _ = credentials.write(CloudCredential(address, token))
    yield CloudResult.SignedIn(access.account.email)

  private def awaitToken(
      client: CloudClient,
      login: DeviceLogin
  ): Either[CloudFailure, CloudToken] =
    @tailrec
    def poll(
        interval: FiniteDuration,
        remaining: FiniteDuration
    ): Either[CloudFailure, CloudToken] =
      if remaining < interval then Left(CloudFailure.LoginExpired)
      else
        terminal.pause(interval)
        client.pollLogin(login) match
          case Right(LoginPoll.Granted(token)) => Right(token)
          case Right(LoginPoll.Pending) => poll(interval, remaining - interval)
          case Right(LoginPoll.SlowDown) => poll(interval + SlowDownStep, remaining - interval)
          // A dropped connection must not lose a sign-in the person is approving.
          case Left(CloudFailure.Unreachable(_, _)) =>
            poll(interval + SlowDownStep, remaining - interval)
          case Left(failure) => Left(failure)
    poll(login.interval.seconds, login.expiresIn.seconds)

  private def logout(): Either[CloudFailure, CloudResult] =
    credentials.read().flatMap {
      case None => Left(CloudFailure.NotSignedIn)
      case Some(credential) =>
        val isTokenRevoked = clientFor(credential.address).revokeOwn(credential.token) match
          case Right(()) | Left(CloudFailure.InvalidToken) => true
          case Left(_) => false
        credentials.delete()
        Right(CloudResult.SignedOut(isTokenRevoked))
    }

  /** `MARCEL_TOKEN` wins over the saved sign-in, which only its own address receives. */
  private def session(): Either[CloudFailure, Session] =
    settings.token match
      case Some(token) =>
        settings.address
          .toRight(CloudFailure.NoAddress)
          .map(address => Session(clientFor(address), token))
      case None =>
        for
          saved <- credentials.read()
          credential <- saved
            .filter(credential => settings.address.forall(_ == credential.address))
            .toRight(CloudFailure.NotSignedIn)
        yield Session(clientFor(credential.address), credential.token)

object CloudCommandRunner:
  private val SlowDownStep = 5.seconds

  private final case class Session(client: CloudClient, token: CloudToken)
