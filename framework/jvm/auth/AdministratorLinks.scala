package marcel.auth

import cats.effect.IO
import marcel.appaccess.BuilderBootstrap
import marcel.auth.BootstrapFirstAdminCommand.ClaimRefusal
import marcel.read.TypedDb
import marcel.runtime.Runtime
import marcel.values.Email

/** The link where the app's first administrator chooses their password. */
private[auth] final class AdministratorLinks(
    runtime: Runtime[IO, ?, ?, ?],
    firstAdmin: FirstAdminBootstrap,
    passwordResets: PasswordResets
):
  private type Answer = Either[FirstAdminRefusal, AdministratorLinkResponse]

  /** Makes this person the administrator when the app has none. Repeating it gives a new link until
    * they can enter.
    */
  def create(token: String, email: Email): IO[Answer] =
    firstAdmin.tokenRefusal(token) match
      case Some(refusal) => IO.pure(Left(refusal))
      case None if !firstAdmin.takesFirstAdmin =>
        IO.pure(Right(AdministratorLinkResponse.NotNeeded))
      case None if !passwordResets.isEmailLoginEnabled =>
        IO.pure(Left(FirstAdminRefusal.Forbidden(BootstrapForbiddenCode.MethodNotEnabled)))
      case None =>
        runtime.currentDb.flatMap { currentDb =>
          given TypedDb[Any] = currentDb
          BuilderBootstrap.builderEmail match
            case Some(builderEmail) => afterBootstrap(builderEmail, email)
            case None if firstAdmin.hasFirstAdmin =>
              IO.pure(Right(AdministratorLinkResponse.NotNeeded))
            case None => bootstrap(email)
        }

  private def bootstrap(email: Email)(using TypedDb[Any]): IO[Answer] =
    firstAdmin.accountRefusal(email, isLinkOffered = true) match
      case Some(refusal) => IO.pure(Left(refusal))
      case None =>
        firstAdmin.grant(email, password = None).flatMap {
          case Right(()) =>
            for
              currentDb <- runtime.currentDb
              link <- passwordResets.firstPasswordLink(email)(using currentDb)
            yield Right(
              link.fold(AdministratorLinkResponse.Added)(
                AdministratorLinkResponse.AwaitingPassword(_)
              )
            )
          case Left(refusal) if refusal.isAlreadyBootstrapped =>
            // Another call won, and its commit may not be published yet.
            runtime.settledDb.flatMap { settledDb =>
              given TypedDb[Any] = settledDb
              BuilderBootstrap.builderEmail
                .fold(IO.pure(Left(refusal)))(afterBootstrap(_, email))
            }
          case Left(refusal) => IO.pure(Left(refusal))
        }

  private def afterBootstrap(builderEmail: Email, email: Email)(using
      TypedDb[Any]
  ): IO[Answer] =
    if firstAdmin.canAdministratorEnter(builderEmail) then
      IO.pure(Right(AdministratorLinkResponse.NotNeeded))
    else
      passwordResets.firstPasswordLink(builderEmail).map {
        case None => Left(FirstAdminRefusal.NoEnabledSignIn)
        case Some(_) if builderEmail != email =>
          Left(FirstAdminRefusal.CommandRejected(List(ClaimRefusal.AlreadyBootstrapped.error)))
        case Some(link) => Right(AdministratorLinkResponse.AwaitingPassword(link))
      }
