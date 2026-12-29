package marcel.auth

import io.circe.Json
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.server.*
import marcel.values.*
import marcel.appaccess.AppPeople
import marcel.effects.{
  Clock,
  LinkEmail,
  MarcelFirstPasswordEmailRequested,
  MarcelPasswordResetEmailRequested
}
import marcel.i18n.{FrameworkCopy, Message}

import java.time.{Duration, Instant}

enum PasswordResetSettings:
  case Available(key: PasswordResetProofKey, publicUrl: AppPublicUrl)

  /** Links work, but only an operator can hand one over. */
  case WithoutEmail(key: PasswordResetProofKey, publicUrl: AppPublicUrl)
  case Unavailable

  private[auth] def linkKey: Either[ResetLinkError, PasswordResetProofKey] = this match
    case Available(key, _) => Right(key)
    case WithoutEmail(key, _) => Right(key)
    case Unavailable => Left(ResetLinkError.Invalid)

  private[auth] def emailDraft(
      userId: RefTo[User],
      email: Email,
      expiresAt: Instant,
      credentialState: PasswordResetCredentialState
  ): Option[EventDraft] = this match
    case Available(key, publicUrl) =>
      val token = PasswordResetToken.sign(userId, email, expiresAt, credentialState, key)
      Some(
        EffectRequested.toDraft(
          MarcelPasswordResetEmailRequested(
            email,
            PasswordResetLink.of(publicUrl, token),
            Some(userId)
          )
        )
      )
    case WithoutEmail(_, _) | Unavailable => None

  private[auth] def firstPasswordEmailDraft(
      userId: RefTo[User],
      email: Email,
      expiresAt: Instant
  ): Option[EventDraft] = this match
    case Available(_, _) =>
      Some(
        EffectRequested.toDraft(
          MarcelFirstPasswordEmailRequested(email, userId, expiresAt)
        )
      )
    case WithoutEmail(_, _) | Unavailable => None

object PasswordResetSettings:
  val LinkLifetime: Duration = Duration.ofHours(1)

  def of[AuthContext, CommandPorts, EffectPorts](
      options: RuntimeOptions[AuthContext, CommandPorts, EffectPorts]
  ): PasswordResetSettings =
    PasswordResetProofKey
      .derive(options.authConfig.secret)
      .fold(Unavailable)(key =>
        if options.frameworkEffects.isPlatformEmailAvailable then
          Available(key, options.appPublicUrl)
        else WithoutEmail(key, options.appPublicUrl)
      )

object PasswordResetLink:
  private val PagePath = "auth/reset-password"

  def of(publicUrl: AppPublicUrl, token: EmailProofToken): String =
    LinkEmail.tokenUrl(publicUrl, PagePath, token.value)

object ResettableAccounts:

  def credentialStateOf(userId: RefTo[User])(using
      db: TypedDb[?]
  ): Option[PasswordResetCredentialState] =
    Users
      .find(userId)
      .filter(user => AppPeople.forUser(user).standing.canResetPassword)
      .flatMap(_ =>
        UserCredentials.find(userId).flatMap(_.hashedPassword) match
          case None => Some(PasswordResetCredentialState.WithoutPassword)
          case Some(encodedHash) =>
            PasswordHash
              .parse(encodedHash)
              .toOption
              .map(PasswordResetCredentialState.WithPassword(_))
      )

  def findByEmail(email: Email)(using
      db: TypedDb[?]
  ): Option[(User, PasswordResetCredentialState)] =
    Users
      .findByEmail(email)
      .flatMap(user => credentialStateOf(user.id).map(credentialState => (user, credentialState)))

  def resolveLink(token: EmailProofToken, now: Instant, key: PasswordResetProofKey)(using
      db: TypedDb[?]
  ): Either[ResetLinkError, RefTo[User]] =
    PasswordResetToken.resolve(
      token,
      now,
      userId =>
        for
          user <- Users.find(userId)
          credentialState <- credentialStateOf(userId)
        yield (user.email, credentialState),
      key
    )

object ResetLinkRejection:

  def error(linkError: ResetLinkError): OperationError =
    OperationError.Conflict(
      field = None,
      code = ResetLinkError.wireName(linkError),
      message = messageOf(linkError)
    )

  def linkErrorOf(errors: List[OperationError]): Option[ResetLinkError] =
    errors
      .flatMap(rejection =>
        Json.fromString(OperationError.code(rejection)).as[ResetLinkError].toOption
      )
      .headOption

  private def messageOf(linkError: ResetLinkError): Message = linkError match
    case ResetLinkError.Invalid => Message(FrameworkCopy.resetLinkInvalid)
    case ResetLinkError.Expired => Message(FrameworkCopy.resetLinkExpired)
    case ResetLinkError.Used => Message(FrameworkCopy.resetLinkUsed)

case class RequestPasswordResetCommand(email: Email, expiresAt: Instant) derives MarcelCodec

object RequestPasswordResetCommand extends CommandSpec[Any, Any, RequestPasswordResetCommand, Unit]:
  val UnavailableCode = "PASSWORD_RESET_UNAVAILABLE"
  override val name = CommandName("MarcelRequestPasswordReset")
  def access: AccessRule[Any, Any, RequestPasswordResetCommand, Unit] =
    AccessRule.public[Any, RequestPasswordResetCommand]
  def validate(
      args: RequestPasswordResetCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: RequestPasswordResetCommand, db: TypedDb[Any]): List[EventDraft] = Nil

final class RequestPasswordResetHandler(settings: PasswordResetSettings)
    extends CommandHandler[Any, Any, Any, RequestPasswordResetCommand, Unit](
      RequestPasswordResetCommand
    ),
      SystemHandlerMarker:
  def handle(args: RequestPasswordResetCommand, proof: Unit, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    settings match
      case PasswordResetSettings.WithoutEmail(_, _) | PasswordResetSettings.Unavailable =>
        Left(
          OperationError.Form(
            RequestPasswordResetCommand.UnavailableCode,
            FrameworkCopy.passwordResetNotAvailable
          )
        )
      case PasswordResetSettings.Available(_, _) =>
        Right(
          ResettableAccounts
            .findByEmail(args.email)
            .flatMap((user, credentialState) =>
              settings.emailDraft(user.id, user.email, args.expiresAt, credentialState)
            )
            .toList
        )

case class ResetPasswordCommand(token: EmailProofToken, newPasswordHash: PasswordHash)
    derives MarcelCodec

object ResetPasswordCommand extends CommandSpec[Any, Any, ResetPasswordCommand, Unit]:
  override val name = CommandName("MarcelResetPassword")
  def access: AccessRule[Any, Any, ResetPasswordCommand, Unit] =
    AccessRule.public[Any, ResetPasswordCommand]
  def validate(
      args: ResetPasswordCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: ResetPasswordCommand, db: TypedDb[Any]): List[EventDraft] = Nil

final class ResetPasswordHandler(settings: PasswordResetSettings)
    extends CommandHandler[Any, Any, Any, ResetPasswordCommand, Unit](ResetPasswordCommand),
      SystemHandlerMarker:

  override def validate(
      args: ResetPasswordCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] =
    settings.linkKey
      .flatMap(key => ResettableAccounts.resolveLink(args.token, clock.now_!(), key)(using db))
      .fold(linkError => List(ResetLinkRejection.error(linkError)), _ => Nil)

  def handle(args: ResetPasswordCommand, proof: Unit, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    settings.linkKey
      .flatMap(PasswordResetToken.authenticate(args.token, _))
      .left
      .map(ResetLinkRejection.error)
      .map(claim =>
        List(
          UserCredentials.upsertDraft(claim.userId)(
            _.copy(hashedPassword = Some(args.newPasswordHash.value))
          )
        )
      )
