package marcel.cli.cloud

import cats.syntax.all.*

import java.nio.file.Path
import scala.annotation.tailrec
import scala.concurrent.duration.*

enum CloudCommand:
  case Login, Logout, WhoAmI, TokenList
  case TokenCreate(newToken: NewToken)
  case TokenRevoke(id: CloudTokenId)

  /** Checks the sign-in, its grant and the app's name, and reserves a new name. */
  case AppPrepare(workspace: Path, name: Option[CloudAppSlug])
  case AppPublish(workspace: Path, bundle: Path)

final class CloudCommandRunner(
    settings: CloudSettings,
    clientFor: CloudAddress => CloudClient,
    terminal: CloudTerminal
):
  import CloudCommandRunner.*

  private val credentials = CloudCredentialStore(settings.credentialFile)
  private val chosenOrDefaultAddress = settings.address.getOrElse(CloudAddress.Default)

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
    case CloudCommand.AppPrepare(workspace, name) => prepare(CloudAppStore(workspace), name)
    case CloudCommand.AppPublish(workspace, bundle) => publish(CloudAppStore(workspace), bundle)

  private def prepare(
      store: CloudAppStore,
      name: Option[CloudAppSlug]
  ): Either[CloudFailure, CloudResult] =
    for
      session <- session()
      saved <- store.read()
      app <- (saved, name) match
        case (Some(current), Some(other)) if current != other =>
          Left(CloudFailure.OtherApp(current, store.file))
        case (Some(current), _) =>
          for
            access <- session.client.access(session.bearer)
            apps <- session.client.apps(session.bearer)
            app <- apps.find(_.slug == current).toRight(CloudFailure.AppNotFound(current))
            _ <- Either.cond(access.grant.canPublish(app.id), (), CloudFailure.NotAllowed)
          yield current
        case (None, Some(newName)) => reserve(session, store, newName)
        case (None, None) => Left(CloudFailure.AppNameNeeded)
    yield CloudResult.AppPrepared(app)

  private def reserve(
      session: Session,
      store: CloudAppStore,
      name: CloudAppSlug
  ): Either[CloudFailure, CloudAppSlug] =
    store.checkWritable().flatMap(_ => session.client.createApp(name, session.bearer)) match
      case Right(app) => store.write(app.slug).as(app.slug)
      case Left(taken: CloudFailure.AppNameTaken) =>
        session.client.apps(session.bearer).flatMap { apps =>
          val isTheirs = apps.exists(_.slug == name)
          Left(if isTheirs then CloudFailure.AppAlreadyYours(name, store.file) else taken)
        }
      case Left(failure) => Left(failure)

  private def publish(
      store: CloudAppStore,
      bundleFile: Path
  ): Either[CloudFailure, CloudResult] =
    for
      session <- session()
      app <- store.read().flatMap(_.toRight(CloudFailure.AppNameNeeded))
      bundle <- AppBundle.read(bundleFile)
      access <- session.client.access(session.bearer)
      password = AdministratorPassword.random()
      newDeployment = NewDeployment(bundle.description, password)
      requested <- session.client.requestDeployment(app, newDeployment, session.bearer)
      _ = if requested.usesAdministratorOffer then
        terminal.showAdministrator(access.account.email, password)
      _ = terminal.showStep(s"sending ${app.value} to Marcel Cloud")
      upload = session.client.sendBundle(app, requested.deployment.id, bundle, session.bearer)
      _ = terminal.showStep(
        if upload.isRight then s"publishing ${app.value}, which takes a few minutes"
        else "Marcel Cloud did not confirm the upload; asking how the deploy is"
      )
      published <- awaitDeployment(session, app, requested, upload)
    yield published

  private def awaitDeployment(
      session: Session,
      app: CloudAppSlug,
      requested: RequestedDeployment,
      upload: Either[CloudFailure, Unit]
  ): Either[CloudFailure, CloudResult] =
    val deadline = terminal.now + DeploymentLimit
    @tailrec
    def poll(): Either[CloudFailure, CloudResult] =
      if terminal.now >= deadline then Left(CloudFailure.DeploymentUnconfirmed(app))
      else
        terminal.pause(DeploymentPoll)
        session.client.deployment(app, requested.deployment.id, session.bearer) match
          case Right(Deployment(_, url, DeploymentState.Live(administrator))) =>
            Right(CloudResult.AppPublished(url, administrator, requested.usesAdministratorOffer))
          case Right(Deployment(_, _, DeploymentState.Failed(problem))) =>
            Left(CloudFailure.DeploymentFailed(app, problem))
          // An upload can fail here and still have reached Marcel Cloud.
          case Right(Deployment(_, _, DeploymentState.AwaitingBundle)) =>
            upload match
              case Left(failure) => Left(failure)
              case Right(()) => poll()
          // The deploy goes on without this terminal, so an outage does not end it.
          case Right(Deployment(_, _, DeploymentState.Running)) |
              Left(CloudFailure.Unreachable(_, _) | CloudFailure.Unavailable(_)) =>
            poll()
          case Left(failure) => Left(failure)
    poll()

  private def login(): Either[CloudFailure, CloudResult] =
    for
      _ <- credentials.checkWritable()
      client = clientFor(chosenOrDefaultAddress)
      login <- client.startLogin(terminal.deviceName)
      _ = terminal.showLogin(login, chosenOrDefaultAddress)
      token <- awaitToken(client, login)
      credential = CloudCredential(chosenOrDefaultAddress, token)
      // Login also repairs a saved sign-in that cannot be read.
      replaced = credentials.read().toOption.flatten
      _ <- save(credential)
      // Only now, so that a login that fails leaves the old sign-in working.
      replacedRevocation = replaced.map(revoke)
      access = client.access(credential.bearer).toOption
    yield CloudResult.SignedIn(
      access.map(_.account.email),
      chosenOrDefaultAddress,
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
        val bearer = BearerToken(token, TokenSource.Environment)
        Right(Session(clientFor(chosenOrDefaultAddress), bearer))
      case None =>
        for
          saved <- credentials.read()
          credential <- saved
            .filter(credential => settings.address.forall(_ == credential.address))
            .toRight(CloudFailure.NotSignedIn)
        yield Session(clientFor(credential.address), credential.bearer)

object CloudCommandRunner:
  private val SlowDownStep = 5.seconds
  private val DeploymentPoll = 3.seconds
  private val DeploymentLimit = 30.minutes

  private final case class Session(client: CloudClient, bearer: BearerToken)
