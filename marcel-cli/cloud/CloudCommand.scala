package marcel.cli.cloud

import cats.syntax.all.*

import scala.annotation.tailrec
import scala.concurrent.duration.*

enum CloudCommand:
  case Login, Logout, WhoAmI, TokenList
  case TokenCreate(newToken: NewToken)
  case TokenRevoke(id: CloudTokenId)

final class CloudCommandRunner(
    settings: CloudSettings,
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
        access <- session.client.access(session.bearer)
        apps <- session.client.apps(session.bearer)
      yield CloudResult.Identity(access, apps)
    case CloudCommand.TokenList =>
      for
        session <- session()
        tokens <- session.client.tokens(session.bearer)
        apps <- session.client.apps(session.bearer)
      yield CloudResult.Tokens(tokens, apps)
    case CloudCommand.TokenCreate(newToken) =>
      session()
        .flatMap(session => session.client.createToken(newToken, session.bearer))
        .map(CloudResult.TokenCreated(_))
    case CloudCommand.TokenRevoke(id) =>
      session()
        .flatMap(session => session.client.revoke(id, session.bearer))
        .as(CloudResult.TokenRevoked(id))

  private def login(): Either[CloudFailure, CloudResult] =
    for
      address <- settings.address.toRight(CloudFailure.NoAddress)
      _ <- credentials.checkWritable()
      client = clientFor(address)
      login <- client.startLogin(terminal.deviceName)
      _ = terminal.showLogin(login, address)
      token <- awaitToken(client, login)
      credential = CloudCredential(address, token)
      // Login also repairs a saved sign-in that cannot be read.
      replaced = credentials.read().toOption.flatten
      _ <- save(credential)
      // Only now, so that a login that fails leaves the old sign-in working.
      replacedRevocation = replaced.map(revoke)
      access = client.access(credential.bearer).toOption
    yield CloudResult.SignedIn(
      access.map(_.account.email),
      address,
      replacedRevocation,
      isEnvironmentTokenSet = settings.token.isDefined
    )

  // Nobody could use or end a sign-in that is not saved, so it is revoked.
  private def save(credential: CloudCredential): Either[CloudFailure, Unit] =
    credentials.write(credential).leftMap { failure =>
      revoke(credential) match
        case Revocation.Confirmed => failure
        case Revocation.Unconfirmed(address) => CloudFailure.UnsavedSignIn(failure, address)
    }

  private def awaitToken(
      client: CloudClient,
      login: DeviceLogin
  ): Either[CloudFailure, CloudToken] =
    @tailrec
    def poll(
        interval: FiniteDuration,
        remaining: FiniteDuration,
        atDeadline: CloudFailure
    ): Either[CloudFailure, CloudToken] =
      if remaining < interval then Left(atDeadline)
      else
        terminal.pause(interval)
        client.pollLogin(login) match
          case Right(LoginPoll.Granted(token)) => Right(token)
          case Right(LoginPoll.Pending) =>
            poll(interval, remaining - interval, CloudFailure.LoginExpired)
          case Right(LoginPoll.SlowDown) =>
            poll(interval + SlowDownStep, remaining - interval, CloudFailure.LoginExpired)
          // A short outage must not lose a sign-in the person is approving.
          case Left(CloudFailure.Unreachable(_, _) | CloudFailure.Unavailable(_)) =>
            val unconfirmed = CloudFailure.LoginUnconfirmed(client.address)
            poll(interval + SlowDownStep, remaining - interval, unconfirmed)
          case Left(failure) => Left(failure)
    poll(login.interval, login.expiresIn, CloudFailure.LoginExpired)

  private def logout(): Either[CloudFailure, CloudResult] =
    for
      saved <- credentials.read()
      credential <- saved.toRight(CloudFailure.NotSignedIn)
      revocation = revoke(credential)
      _ <- credentials.delete()
    yield CloudResult.SignedOut(revocation)

  private def revoke(credential: CloudCredential): Revocation =
    clientFor(credential.address).revokeOwn(credential.bearer) match
      case Right(()) | Left(CloudFailure.InvalidToken(_)) => Revocation.Confirmed
      case Left(_) => Revocation.Unconfirmed(credential.address)

  // The saved sign-in goes only to the address that issued it.
  private def session(): Either[CloudFailure, Session] =
    settings.token match
      case Some(token) =>
        settings.address
          .toRight(CloudFailure.NoAddress)
          .map(address => Session(clientFor(address), BearerToken(token, TokenSource.Environment)))
      case None =>
        for
          saved <- credentials.read()
          credential <- saved
            .filter(credential => settings.address.forall(_ == credential.address))
            .toRight(CloudFailure.NotSignedIn)
        yield Session(clientFor(credential.address), credential.bearer)

object CloudCommandRunner:
  private val SlowDownStep = 5.seconds

  private final case class Session(client: CloudClient, bearer: BearerToken)
