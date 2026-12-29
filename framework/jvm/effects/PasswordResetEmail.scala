package marcel.effects

import marcel.async.CurrentGuard
import marcel.codec.MarcelCodec
import marcel.core.{EventDraft, RefTo}
import marcel.entity.{User, Users}
import marcel.read.TypedDb
import marcel.values.Email
import marcel.auth.{
  PasswordResetCredentialState,
  PasswordResetLink,
  PasswordResetSettings,
  PasswordResetToken,
  ResettableAccounts
}
import marcel.i18n.{FrameworkCopy, Message, Messages}

import java.time.{Duration, Instant}
import java.time.temporal.ChronoUnit

final case class MarcelPasswordResetEmailRequested(
    to: Email,
    resetLink: String,
    userId: Option[RefTo[User]] = None
) extends EffectRequested[FrameworkEmailError] derives MarcelCodec

object MarcelPasswordResetEmailRequested:
  given EffectRequestedMeta[MarcelPasswordResetEmailRequested] =
    EffectRequested.captured[MarcelPasswordResetEmailRequested](
      EffectDeliveryMode.ProviderIdempotent
    )

final case class MarcelFirstPasswordEmailRequested(
    to: Email,
    userId: RefTo[User],
    expiresAt: Instant
) extends EffectRequested[FrameworkEmailError] derives MarcelCodec

object MarcelFirstPasswordEmailRequested:
  given EffectRequestedMeta[MarcelFirstPasswordEmailRequested] =
    EffectRequested.captured[MarcelFirstPasswordEmailRequested](
      EffectDeliveryMode.ProviderIdempotent
    )

object PasswordResetEmail:

  def render(messages: Messages, resetLink: String, linkLifetime: Duration): LinkEmail =
    LinkEmail.render(
      messages.locale,
      subject = messages(FrameworkCopy.resetYourPassword),
      intro = messages(FrameworkCopy.passwordResetEmailIntro),
      action = messages(FrameworkCopy.chooseNewPassword),
      expiry = messages.render(
        Message(FrameworkCopy.passwordResetEmailExpiry, "hours" -> linkLifetime.toHours.toInt)
      ),
      link = resetLink
    )

final class MarcelPasswordResetEmailHandler
    extends FrameworkEmailEffectHandler[MarcelPasswordResetEmailRequested]:

  override def currentGuard(req: MarcelPasswordResetEmailRequested)(using
      db: TypedDb[Any]
  ): CurrentGuard =
    if req.userId.flatMap(Users.find).exists(_.email == req.to) then CurrentGuard.Proceed
    else CurrentGuard.Skip("the password reset recipient changed or is unbound")

  def message(
      req: MarcelPasswordResetEmailRequested,
      ctx: EffectCtx
  ): Either[FrameworkEmailError, FrameworkEmailMessage] =
    val email = PasswordResetEmail.render(
      ctx.i18n.default,
      req.resetLink,
      PasswordResetSettings.LinkLifetime
    )
    Right(FrameworkEmailMessage(req.to, email.subject, email.html, email.text))

  def onSucceeded(
      req: MarcelPasswordResetEmailRequested,
      ctx: EffectCtx,
      result: EmailMessageId
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onSkipped(req: MarcelPasswordResetEmailRequested, ctx: EffectCtx, reason: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onTerminalFailure(
      req: MarcelPasswordResetEmailRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[FrameworkEmailError]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

final class MarcelFirstPasswordEmailHandler(settings: PasswordResetSettings)
    extends FrameworkEmailEffectHandler[MarcelFirstPasswordEmailRequested]:

  override def currentGuard(req: MarcelFirstPasswordEmailRequested)(using
      db: TypedDb[Any]
  ): CurrentGuard =
    val isCurrentPasswordlessAccount = Users
      .find(req.userId)
      .exists(_.email == req.to) && ResettableAccounts
      .credentialStateOf(req.userId)
      .contains(PasswordResetCredentialState.WithoutPassword)
    if isCurrentPasswordlessAccount then CurrentGuard.Proceed
    else CurrentGuard.Skip("the first-password recipient changed or already has a password")

  def message(
      req: MarcelFirstPasswordEmailRequested,
      ctx: EffectCtx
  ): Either[FrameworkEmailError, FrameworkEmailMessage] =
    settings match
      case PasswordResetSettings.WithoutEmail(_, _) | PasswordResetSettings.Unavailable =>
        Left(FrameworkEmailError.PasswordResetUnavailable)
      case PasswordResetSettings.Available(key, publicUrl) =>
        val proofExpiresAt = req.expiresAt.truncatedTo(ChronoUnit.SECONDS)
        Either.cond(
          ctx.startedAt.isBefore(proofExpiresAt), {
            val token = PasswordResetToken.sign(
              req.userId,
              req.to,
              proofExpiresAt,
              PasswordResetCredentialState.WithoutPassword,
              key
            )
            val email = PasswordResetEmail.render(
              ctx.i18n.default,
              PasswordResetLink.of(publicUrl, token),
              PasswordResetSettings.LinkLifetime
            )
            FrameworkEmailMessage(req.to, email.subject, email.html, email.text)
          },
          FrameworkEmailError.LinkExpired
        )

  def onSucceeded(
      req: MarcelFirstPasswordEmailRequested,
      ctx: EffectCtx,
      result: EmailMessageId
  )(using db: TypedDb[Any]): List[EventDraft] = Nil

  def onSkipped(req: MarcelFirstPasswordEmailRequested, ctx: EffectCtx, reason: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onTerminalFailure(
      req: MarcelFirstPasswordEmailRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[FrameworkEmailError]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
