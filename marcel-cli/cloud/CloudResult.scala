package marcel.cli.cloud

import java.time.{Instant, ZoneOffset}

enum CloudResult:
  /** `email` is absent when the sign-in is saved but the account could not be read. `unrevokedAt`
    * is where the sign-in that this one replaced may still work.
    */
  case SignedIn(
      email: Option[String],
      unrevokedAt: Option[CloudAddress],
      isEnvironmentTokenSet: Boolean
  )
  case SignedOut(isTokenRevoked: Boolean)
  case Identity(access: CloudAccess, apps: List[CloudApp])
  case TokenCreated(created: CreatedToken)
  case Tokens(tokens: List[TokenSummary], apps: List[CloudApp])
  case TokenRevoked(id: CloudTokenId)

  /** The text for standard output. A new token is alone there, so that a script can read it. */
  def output: String = this match
    case SignedIn(Some(email), _, _) => s"Signed in as $email."
    case SignedIn(None, _, _) =>
      "Signed in, but Marcel Cloud did not say to which account. Run: marcel whoami"
    case SignedOut(_) => "Signed out."
    case Identity(access, apps) =>
      s"${access.account.email}, with ${CloudResult.reach(access.grant, apps)}"
    case TokenCreated(created) => created.secret.value
    case Tokens(Nil, _) => "No tokens."
    case Tokens(tokens, apps) => tokens.map(CloudResult.line(_, apps)).mkString("\n")
    case TokenRevoked(id) => s"Token ${id.value} no longer works."

  /** Advice for the person, for standard error. */
  def notices: List[String] = this match
    case SignedIn(_, unrevokedAt, isEnvironmentTokenSet) =>
      unrevokedAt.toList.map(address =>
        s"${address.value} did not confirm that it revoked your previous sign-in. To end it, " +
          CloudResult.RevokeByHand
      ) ++ Option.when(isEnvironmentTokenSet)(
        "MARCEL_TOKEN is set and wins over this sign-in. Unset it to use the sign-in."
      )
    case SignedOut(false) =>
      List(
        "Marcel Cloud did not confirm that it revoked the token. To end it, run marcel login, " +
          s"then ${CloudResult.RevokeByHand}"
      )
    case TokenCreated(created) =>
      List(
        s"""This token is shown only now. It expires on ${CloudResult.day(created.token.expiresAt)}.
           |Keep it as a secret and set it as MARCEL_TOKEN where you run marcel.""".stripMargin
      )
    case SignedOut(true) | Identity(_, _) | Tokens(_, _) | TokenRevoked(_) => Nil

object CloudResult:
  private val RevokeByHand = "find its ID with marcel token list and run marcel token revoke ID."

  private def line(token: TokenSummary, apps: List[CloudApp]): String =
    s"${token.id.value}  ${token.name}  ${reach(token.grant, apps)}, until ${day(token.expiresAt)}"

  private def reach(grant: TokenGrant, apps: List[CloudApp]): String = grant match
    case TokenGrant.Login => "a browser sign-in"
    case TokenGrant.Account => "a token for every app"
    case TokenGrant.App(appId, permissions) =>
      val name = apps.find(_.id == appId).fold(appId.value)(_.slug.value)
      s"a token for $name (${permissions.toList.map(_.wireName).mkString(", ")})"

  private def day(instant: Instant): String =
    instant.atZone(ZoneOffset.UTC).toLocalDate.toString
