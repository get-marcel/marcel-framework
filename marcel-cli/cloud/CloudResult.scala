package marcel.cli.cloud

import java.time.{Instant, ZoneOffset}

/** What a finished Marcel Cloud command tells the person. */
enum CloudResult:
  case SignedIn(email: String)
  case SignedOut(isTokenRevoked: Boolean)
  case Identity(access: CloudAccess, apps: List[CloudApp])
  case TokenCreated(created: CreatedToken)
  case Tokens(tokens: List[TokenSummary], apps: List[CloudApp])
  case TokenRevoked(id: String)

  override def toString: String = this match
    case SignedIn(email) => s"Signed in as $email."
    case SignedOut(true) => "Signed out."
    case SignedOut(false) =>
      "Signed out of this machine, but Marcel Cloud did not confirm that it revoked the token."
    case Identity(access, apps) =>
      s"${access.account.email}, with ${CloudResult.reach(access.grant, apps)}"
    case TokenCreated(created) =>
      s"""${created.secret}
         |
         |This token is shown only now. It expires on ${CloudResult.day(created.token.expiresAt)}.
         |Keep it as a secret and set it as MARCEL_TOKEN where you run marcel.""".stripMargin
    case Tokens(Nil, _) => "No tokens."
    case Tokens(tokens, apps) =>
      tokens
        .map { token =>
          val reach = CloudResult.reach(token.grant, apps)
          s"${token.id}  ${token.name}  $reach, until ${CloudResult.day(token.expiresAt)}"
        }
        .mkString("\n")
    case TokenRevoked(id) => s"Token $id no longer works."

object CloudResult:
  private def reach(grant: TokenGrant, apps: List[CloudApp]): String = grant match
    case TokenGrant.Login => "a browser sign-in"
    case TokenGrant.Account => "a token for every app"
    case TokenGrant.App(appId, permissions) =>
      val name = apps.find(_.id == appId).fold(appId)(_.slug)
      s"a token for $name (${permissions.map(_.wireName).mkString(", ")})"

  private def day(epochMillis: Long): String =
    Instant.ofEpochMilli(epochMillis).atZone(ZoneOffset.UTC).toLocalDate.toString
