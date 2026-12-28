package marcel.cli.cloud

import cats.data.NonEmptyList

import java.nio.file.Path

object CloudArguments:
  val usage = """  marcel login
  marcel logout
  marcel whoami
  marcel token create      (--app NAME | --account) [--name TEXT] [--expires DAYSd]
  marcel token list
  marcel token revoke ID"""

  private val DefaultExpiryDays = 90
  private val DeployPermissions = NonEmptyList.of(AppPermission.Read, AppPermission.Publish)
  private val scopeNeeded =
    "marcel token create takes --app NAME or --account, and only one of them."

  private final case class TokenOptions(
      scope: Option[TokenScope] = None,
      name: Option[String] = None,
      expiresInDays: Int = DefaultExpiryDays
  )

  /** None when the arguments are not for Marcel Cloud. `cloud` serves only `marcel deploy`. */
  def parse(args: List[String]): Option[Either[String, CloudCommand]] = args match
    case "login" :: rest => Some(withoutOptions(rest, CloudCommand.Login))
    case "logout" :: rest => Some(withoutOptions(rest, CloudCommand.Logout))
    case "whoami" :: rest => Some(withoutOptions(rest, CloudCommand.WhoAmI))
    case "token" :: "list" :: rest => Some(withoutOptions(rest, CloudCommand.TokenList))
    case "token" :: "revoke" :: id :: rest if !id.startsWith("--") =>
      Some(withoutOptions(rest, CloudCommand.TokenRevoke(CloudTokenId(id))))
    case "token" :: "revoke" :: _ =>
      Some(Left("marcel token revoke needs the ID that marcel token list shows."))
    case "token" :: "create" :: rest => Some(readToken(rest, TokenOptions()).flatMap(newToken))
    case "cloud" :: "prepare" :: rest => Some(readApp(rest).map(prepare))
    case "cloud" :: "publish" :: rest => Some(readApp(rest).flatMap(publish))
    case _ => None

  private final case class AppOptions(
      workspace: Path = Path.of(""),
      name: Option[CloudAppSlug] = None,
      bundle: Option[Path] = None
  )

  private def prepare(options: AppOptions): CloudCommand =
    CloudCommand.AppPrepare(options.workspace.toAbsolutePath, options.name)

  private def publish(options: AppOptions): Either[String, CloudCommand] =
    options.bundle
      .toRight("marcel cloud publish needs --bundle.")
      .map(CloudCommand.AppPublish(options.workspace.toAbsolutePath, _))

  private def readApp(
      remaining: List[String],
      parsed: AppOptions = AppOptions()
  ): Either[String, AppOptions] =
    remaining match
      case Nil => Right(parsed)
      case "--workspace" :: path :: tail => readApp(tail, parsed.copy(workspace = Path.of(path)))
      case "--name" :: name :: tail =>
        readApp(tail, parsed.copy(name = Some(CloudAppSlug(name))))
      case "--bundle" :: path :: tail =>
        readApp(tail, parsed.copy(bundle = Some(Path.of(path))))
      case flag :: _ => Left(s"Unknown option, or one without a value: $flag")

  private def withoutOptions(rest: List[String], command: CloudCommand) =
    rest.headOption.fold(Right(command))(option => Left(s"Unknown option: $option"))

  private def newToken(options: TokenOptions): Either[String, CloudCommand] =
    options.scope.toRight(scopeNeeded).map { scope =>
      val defaultName = scope match
        case TokenScope.Account => "every app"
        case TokenScope.App(app, _) => app.value
      CloudCommand.TokenCreate(
        NewToken(options.name.getOrElse(defaultName), options.expiresInDays, scope)
      )
    }

  private def readToken(
      remaining: List[String],
      parsed: TokenOptions
  ): Either[String, TokenOptions] =
    remaining match
      case Nil => Right(parsed)
      case ("--app" | "--account") :: _ if parsed.scope.isDefined => Left(scopeNeeded)
      case "--account" :: tail => readToken(tail, parsed.copy(scope = Some(TokenScope.Account)))
      case "--app" :: app :: tail if !app.startsWith("--") =>
        val scope = TokenScope.App(CloudAppSlug(app), DeployPermissions)
        readToken(tail, parsed.copy(scope = Some(scope)))
      case "--name" :: name :: tail if !name.startsWith("--") =>
        readToken(tail, parsed.copy(name = Some(name)))
      case "--expires" :: value :: tail if !value.startsWith("--") =>
        Option
          .when(value.endsWith("d"))(value.dropRight(1))
          .flatMap(_.toIntOption)
          .filter(days => days >= 1 && days <= 365)
          .toRight(s"--expires needs a number of days from 1d to 365d, not '$value'.")
          .flatMap(days => readToken(tail, parsed.copy(expiresInDays = days)))
      case (flag @ ("--app" | "--name" | "--expires")) :: _ => Left(s"$flag needs a value.")
      case flag :: _ => Left(s"Unknown option: $flag")
