package marcel.auth

import cats.effect.IO
import io.circe.Encoder
import marcel.appaccess.{AppPeople, BuilderBootstrap}
import marcel.auth.BootstrapFirstAdminCommand.ClaimRefusal
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.values.*

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest

/** Why a caller cannot make this person the app's first administrator. */
private[auth] enum FirstAdminRefusal:
  case Forbidden(code: BootstrapForbiddenCode)
  case OwnershipUnproven, NoEnabledSignIn, AdministratorCannotEnter
  case CommandRejected(errors: List[OperationError])

  def isAlreadyBootstrapped: Boolean = this match
    case CommandRejected(errors) =>
      errors.exists(OperationError.code(_) == FrameworkErrors.AlreadyBootstrapped)
    case Forbidden(_) | OwnershipUnproven | NoEnabledSignIn | AdministratorCannotEnter => false

/** Who may become the app's first administrator, and the command that makes them one. */
private[auth] final class FirstAdminBootstrap(
    runtime: Runtime[IO, ?, ?, ?],
    cfg: AuthConfig,
    scopeRegistry: ScopeRegistry[?],
    appRequiresAuth: Boolean,
    firstAdminScopes: Option[PermissionScopes]
):

  val isClaimMode: Boolean = firstAdminScopes.isDefined

  private val grantedScopes: PermissionScopes =
    firstAdminScopes.getOrElse(PermissionScopes(scopeRegistry.all))

  val takesFirstAdmin: Boolean = appRequiresAuth && (isClaimMode || !cfg.allowPublicRegistration)

  def hasFirstAdmin(using TypedDb[Any]): Boolean =
    firstAdminScopes.fold(!Users.isEmpty)(Users.existsHoldingAll)

  def needsFirstAdmin(using TypedDb[Any]): Boolean =
    takesFirstAdmin && !hasFirstAdmin && !BuilderBootstrap.hasCompleted

  /** The bootstrapped builder, or without one an active administrator that a migration made:
    * `preferred` when they are one of several.
    */
  def administratorEmail(preferred: Email)(using TypedDb[Any]): Option[Email] =
    BuilderBootstrap.builderEmail.orElse {
      val emails =
        firstAdminScopes.toList.flatMap(Users.activeHoldingAll(_)).filter(isActive).map(_.email)
      emails.find(_ == preferred).orElse(emails.headOption)
    }

  def isActive(email: Email)(using TypedDb[Any]): Boolean =
    Users.findByEmail(email).exists(isActive)

  /** Whether this administrator, or another one, can sign in and act right now. */
  def canAdministratorEnter(administratorEmail: Email)(using TypedDb[Any]): Boolean =
    (Users.findByEmail(administratorEmail).iterator ++ Users.activeHoldingAll(grantedScopes))
      .exists(user => isActive(user) && hasEnabledSignIn(user.id))

  def tokenRefusal(token: String): Option[FirstAdminRefusal] =
    cfg.bootstrapToken match
      case None =>
        Some(FirstAdminRefusal.Forbidden(BootstrapForbiddenCode.BootstrapNotConfigured))
      case Some(expected) =>
        Option.unless(isSameToken(expected, token))(
          FirstAdminRefusal.Forbidden(BootstrapForbiddenCode.InvalidBootstrapToken)
        )

  /** Why the account that already has this email cannot become an administrator who can enter.
    * `isLinkOffered` says that the person gets a link to choose a password.
    */
  def accountRefusal(email: Email, isLinkOffered: Boolean)(using
      TypedDb[Any]
  ): Option[FirstAdminRefusal] =
    firstAdminScopes.flatMap { scopes =>
      if BootstrapFirstAdminCommand
          .claimRefusal(email, scopes)
          .contains(ClaimRefusal.OwnershipUnproven)
      then Some(FirstAdminRefusal.OwnershipUnproven)
      else
        val isShellUsable =
          isLinkOffered || cfg.resolvedLoginMethods.exists(_ != LoginMethod.EmailPassword)
        def isShell(user: User): Boolean =
          OAuthLinkPolicy.emailMatchOf(UserCredentials.find(user.id)) ==
            OAuthLinkPolicy.EmailMatch.Shell
        Users
          .findByEmail(email)
          .filterNot(user => hasEnabledSignIn(user.id) || (isShellUsable && isShell(user)))
          .map(_ => FirstAdminRefusal.NoEnabledSignIn)
    }

  /** Any failure but a rejected command raises. */
  def grant(email: Email, password: Option[NewPassword]): IO[Either[FirstAdminRefusal, Unit]] =
    val command = BootstrapFirstAdminCommand(
      email = email,
      hashedPassword = password.map(Password.hashed),
      scopes = grantedScopes,
      claimByScopes = isClaimMode
    )
    runtime
      .invokeByName(
        BootstrapFirstAdminCommand.name,
        Encoder[BootstrapFirstAdminCommand].apply(command),
        clientReqId = ClientReqId.fresh()
      )
      .attempt
      .flatMap {
        case Right(_) => IO.pure(Right(()))
        case Left(rejection: CommandRejectedError) =>
          IO.pure(Left(FirstAdminRefusal.CommandRejected(rejection.errors)))
        case Left(failure) => IO.raiseError(failure)
      }

  // Constant time, so that timing cannot reveal the token.
  private def isSameToken(expected: String, token: String): Boolean =
    MessageDigest.isEqual(expected.getBytes(UTF_8), token.getBytes(UTF_8))

  private def isActive(user: User)(using TypedDb[Any]): Boolean =
    user.isActive && AppPeople.forUser(user).standing.canAct

  private def hasEnabledSignIn(userId: RefTo[User])(using TypedDb[Any]): Boolean =
    val methods = cfg.resolvedLoginMethods
    val hasUsablePassword = methods.contains(LoginMethod.EmailPassword) &&
      UserCredentials.passwordHashOf(userId).isDefined
    hasUsablePassword || UserCredentials
      .externalIdentitiesOf(userId)
      .flatMap(identity => LoginMethod.fromWire(identity.provider))
      .exists(method => method != LoginMethod.EmailPassword && methods.contains(method))
