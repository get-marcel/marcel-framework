package marcel.auth

import cats.effect.IO
import io.circe.Encoder
import marcel.boot.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.values.*
import marcel.effects.{Clock, ReadEffect}

import java.time.Instant

enum PasswordResetRejection:
  case LinkRejected(linkError: ResetLinkError)
  case PasswordTooShort

final class PasswordResets private (
    runtime: Runtime[IO, ?, ?, ?],
    settings: PasswordResetSettings,
    isEmailLoginEnabled: Boolean,
    clock: Clock,
    val requestLimiter: PasswordLoginFailureBudgetLimiter
):

  val canResetPassword: Boolean = isEmailLoginEnabled && (settings match
    case PasswordResetSettings.Available(_, _) => true
    case PasswordResetSettings.WithoutEmail(_, _) | PasswordResetSettings.Unavailable => false)

  def requestLink(email: Email): IO[Unit] =
    runtime.currentDb.flatMap { currentDb =>
      given TypedDb[Any] = currentDb
      if !canResetPassword || ResettableAccounts.findByEmail(email).isEmpty then IO.unit
      else
        currentInstant.flatMap { now =>
          val command =
            RequestPasswordResetCommand(email, now.plus(PasswordResetSettings.LinkLifetime))
          runtime
            .invokeByName(
              RequestPasswordResetCommand.name,
              Encoder[RequestPasswordResetCommand].apply(command),
              clientReqId = ClientReqId.fresh()
            )
            .void
        }
    }

  /** A link where this account's owner chooses their first password. `None` when there is no such
    * account, or it already has a password or a social sign-in.
    */
  def firstPasswordLink(email: Email): IO[Option[String]] =
    settings match
      case PasswordResetSettings.Available(key, publicUrl) =>
        firstPasswordLink(email, key, publicUrl)
      case PasswordResetSettings.WithoutEmail(key, publicUrl) =>
        firstPasswordLink(email, key, publicUrl)
      case PasswordResetSettings.Unavailable =>
        IO.raiseError(new IllegalStateException("a password link needs a non-empty auth secret"))

  private def firstPasswordLink(
      email: Email,
      key: PasswordResetProofKey,
      publicUrl: AppPublicUrl
  ): IO[Option[String]] =
    for
      currentDb <- runtime.currentDb
      now <- currentInstant
    yield
      given TypedDb[Any] = currentDb
      ResettableAccounts.findByEmail(email).collect {
        case (user, state @ PasswordResetCredentialState.WithoutPassword)
            if UserCredentials.externalIdentitiesOf(user.id).isEmpty =>
          val expiresAt = now.plus(PasswordResetSettings.LinkLifetime)
          PasswordResetLink.of(
            publicUrl,
            PasswordResetToken.sign(user.id, user.email, expiresAt, state, key)
          )
      }

  def reset(
      token: EmailProofToken,
      newPassword: String
  ): IO[Either[PasswordResetRejection, User]] =
    resolveLink(token).flatMap {
      case Left(linkError) => IO.pure(Left(PasswordResetRejection.LinkRejected(linkError)))
      case Right(userId) =>
        NewPassword.parse(newPassword) match
          case Left(NewPasswordError.TooShort) =>
            IO.pure(Left(PasswordResetRejection.PasswordTooShort))
          case Right(validPassword) => spendLink(token, userId, validPassword)
    }

  private def resolveLink(token: EmailProofToken): IO[Either[ResetLinkError, RefTo[User]]] =
    settings.linkKey match
      case Left(linkError) => IO.pure(Left(linkError))
      case Right(key) =>
        for
          currentDb <- runtime.currentDb
          now <- currentInstant
        yield
          given TypedDb[Any] = currentDb
          ResettableAccounts.resolveLink(token, now, key)

  private def spendLink(
      token: EmailProofToken,
      userId: RefTo[User],
      newPassword: NewPassword
  ): IO[Either[PasswordResetRejection, User]] =
    for
      newPasswordHash <- IO.blocking(Password.hashed(newPassword))
      command = ResetPasswordCommand(token, newPasswordHash)
      outcome <- runtime
        .invokeByName(
          ResetPasswordCommand.name,
          Encoder[ResetPasswordCommand].apply(command),
          clientReqId = ClientReqId.fresh()
        )
        .attempt
        .flatMap {
          case Right(_) => userAfterReset(userId).map(Right(_))
          case Left(rejection: CommandRejectedError) =>
            ResetLinkRejection.linkErrorOf(rejection.errors) match
              case Some(linkError) =>
                IO.pure(Left(PasswordResetRejection.LinkRejected(linkError)))
              case None => IO.raiseError(rejection)
          case Left(failure) => IO.raiseError(failure)
        }
    yield outcome

  private def userAfterReset(userId: RefTo[User]): IO[User] =
    runtime.currentDb.flatMap { currentDb =>
      given TypedDb[Any] = currentDb
      Users
        .find(userId)
        .fold(IO.raiseError(new IllegalStateException(s"user ${userId.value} vanished")))(IO.pure)
    }

  private def currentInstant: IO[Instant] =
    given ReadEffect = ReadEffect.grant
    IO.blocking(clock.now_!())

object PasswordResets:

  def create[AuthContext, CommandPorts, EffectPorts](
      runtime: Runtime[IO, ?, ?, ?],
      options: RuntimeOptions[AuthContext, CommandPorts, EffectPorts]
  ): IO[PasswordResets] =
    PasswordLoginFailureBudgetLimiter.create.map(requestLimiter =>
      new PasswordResets(
        runtime,
        options.passwordResetSettings,
        options.authConfig.resolvedLoginMethods.contains(LoginMethod.EmailPassword),
        options.commandPorts.transactionClock,
        requestLimiter
      )
    )
