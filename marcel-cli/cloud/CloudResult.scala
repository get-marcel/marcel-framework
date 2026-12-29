package marcel.cli.cloud

import java.time.format.DateTimeFormatter
import java.time.{Instant, ZoneOffset}

enum CloudResult:
  /** `email` is absent when the sign-in is saved but the account could not be read. `replaced` is
    * absent when there was no earlier sign-in.
    */
  case SignedIn(
      email: Option[String],
      address: CloudAddress,
      replaced: Option[Revocation],
      isEnvironmentTokenSet: Boolean
  )
  case SignedOut(revocation: Revocation)
  case Identity(access: CloudAccess, apps: List[CloudApp])
  case TokenCreated(created: CreatedToken)
  case Tokens(tokens: List[TokenSummary], apps: List[CloudApp])
  case TokenRevoked(id: CloudTokenId)
  case AppPrepared(app: CloudAppSlug)

  case AppPublished(
      url: String,
      account: CloudAccount,
      administrator: Option[AdministratorOutcome]
  )

  /** The text for standard output. A new token is alone there, so that a script can read it. */
  def output: String = this match
    case SignedIn(Some(email), address, _, _) =>
      s"Signed in to ${address.value} as $email."
    case SignedIn(None, address, _, _) =>
      s"Signed in to ${address.value}, but it did not say to which account. Run: marcel whoami"
    case SignedOut(_) => "Signed out."
    case Identity(access, apps) =>
      s"${access.account.email}, with ${CloudResult.reach(access.grant, apps)}"
    case TokenCreated(created) => created.secret.value
    case Tokens(Nil, _) => "No tokens."
    case Tokens(tokens, apps) => tokens.map(CloudResult.line(_, apps)).mkString("\n")
    case TokenRevoked(id) => s"Token ${id.value} no longer works."
    case AppPrepared(app) => s"Marcel Cloud is ready for ${app.value}."
    case AppPublished(url, _, _) => s"Running at $url"

  /** Advice for the person, for standard error. */
  def notices: List[String] = this match
    case SignedIn(_, address, replaced, isEnvironmentTokenSet) =>
      replaced.toList.collect { case Revocation.Unconfirmed(old) =>
        s"${old.value} did not confirm that it revoked your previous sign-in. " +
          (if old == address then Revocation.byHandHere else Revocation.byHand(old))
      } ++ Option.when(isEnvironmentTokenSet)(
        "MARCEL_TOKEN is set and wins over this sign-in. Unset it to use the sign-in."
      )
    case SignedOut(Revocation.Unconfirmed(address)) =>
      List(
        s"${address.value} did not confirm that it revoked the sign-in. " +
          Revocation.byHand(address)
      )
    case TokenCreated(created) =>
      List(
        s"""This token is shown only now. It expires on ${CloudResult.day(created.token.expiresAt)}.
           |Keep it as a secret and set it as MARCEL_TOKEN where you run marcel.""".stripMargin
      )
    case SignedOut(Revocation.Confirmed) | Identity(_, _) | Tokens(_, _) | TokenRevoked(_) |
        AppPrepared(_) =>
      Nil
    case AppPublished(_, account, Some(AdministratorOutcome.AwaitingPassword(Some(link)))) =>
      List(
        s"""Create your administrator account, ${account.email}, by choosing its password:
           |
           |    ${link.value}
           |
           |The link works once, for an hour. If it expires, deploy again to get another.""".stripMargin
      )
    case AppPublished(_, account, Some(AdministratorOutcome.AwaitingPassword(None))) =>
      List(
        s"The app's administrator, ${account.email}, has no password yet. Deploy again to get a " +
          "link to choose one."
      )
    case AppPublished(_, account, Some(AdministratorOutcome.Created)) =>
      List(
        s"Your account is the app's first administrator. Sign in to the app as ${account.email}."
      )
    case AppPublished(_, account, Some(AdministratorOutcome.Refused)) =>
      List(
        s"The app is running, but it refused to make your account, ${account.email}, its " +
          "administrator. That can happen when the email is already registered in the app, or " +
          "when the app offers no sign-in method that this account can use."
      )
    case AppPublished(_, _, None) => Nil

object CloudResult:
  private val Minute = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm 'UTC'")

  private def line(token: TokenSummary, apps: List[CloudApp]): String =
    s"${token.id.value}  ${token.name}  ${reach(token.grant, apps)}, " +
      s"until ${Minute.format(token.expiresAt.atZone(ZoneOffset.UTC))}"

  private def reach(grant: TokenGrant, apps: List[CloudApp]): String = grant match
    case TokenGrant.Login => "a browser sign-in"
    case TokenGrant.Account => "a token for every app"
    case TokenGrant.App(appId, permissions) =>
      val name = apps.find(_.id == appId).fold(appId.value)(_.slug.value)
      s"a token for $name (${permissions.toList.map(_.wireName).mkString(", ")})"

  private def day(instant: Instant): String =
    instant.atZone(ZoneOffset.UTC).toLocalDate.toString
