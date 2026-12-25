package marcel.effects

import marcel.core.{Effect, EventDraft}
import marcel.read.TypedDb
import marcel.server.PlatformEmailEnv
import marcel.values.Email
import scalatags.Text.Frag

final case class PlatformEmailSettings(apiKey: ResendApiKey, senderAddress: Email)

sealed abstract class PlatformEmailSender extends EmailSender

object PlatformEmailSender:

  private[marcel] def of(
      settings: Option[PlatformEmailSettings],
      appName: String,
      resendApiClient: ResendApiClient
  ): PlatformEmailSender =
    settings.fold[PlatformEmailSender](Unconfigured)(configured =>
      new Configured(
        configured.apiKey,
        Mailbox.named(configured.senderAddress, appName),
        resendApiClient
      )
    )

  object Unconfigured extends PlatformEmailSender derives Effect:

    def send_!(
        to: Email,
        subject: String,
        html: Frag,
        text: String,
        from: Option[Email]
    )(using NonIdempotentWriteEffect): Either[PortFailure[EmailError], EmailMessageId] =
      Left(PortFailure.Known(EmailError.NotConfigured(PlatformEmailEnv.EnvApiKey, "it is not set")))

  private[marcel] final class Configured(
      apiKey: ResendApiKey,
      val sender: Mailbox,
      resendApiClient: ResendApiClient
  ) extends PlatformEmailSender derives Effect:

    def send_!(
        to: Email,
        subject: String,
        html: Frag,
        text: String,
        from: Option[Email]
    )(using NonIdempotentWriteEffect): Either[PortFailure[EmailError], EmailMessageId] =
      require(from.isEmpty, "platform email always sends from the platform sender")
      resendApiClient.send_!(ResendMessage(sender, to, subject, html, text), apiKey)

final case class FrameworkEmailMessage(to: Email, subject: String, html: Frag, text: String)

abstract class FrameworkEmailEffectHandler[E <: EffectRequested[FrameworkEmailError]](using
    EffectRequestedMeta[E]
) extends CapturedEffectHandler[Any, FrameworkEffectPorts, E, FrameworkEmailError, EmailMessageId]:

  require(
    meta.deliveryMode == EffectDeliveryMode.ProviderIdempotent,
    s"${meta.effectType} framework email must be ProviderIdempotent"
  )

  /** Stays short beside the one-hour password reset link an email may carry. */
  override def retryPolicy: RetryPolicy =
    RetryPolicy.exponential(maxAttempts = 5, baseDelayMs = 1_000L, maxDelayMs = 8_000L)

  def message(req: E, ctx: EffectCtx): Either[FrameworkEmailError, FrameworkEmailMessage]

  final override def execute(req: E, ctx: EffectCtx, ports: FrameworkEffectPorts)(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[FrameworkEmailError], EmailMessageId] =
    message(req, ctx).left
      .map(PortFailure.Known(_))
      .flatMap(email =>
        ports.emailSender
          .send_!(email.to, email.subject, email.html, email.text)
          .left
          .map(_.mapKnown(FrameworkEmailError.Email(_)))
      )

  final override def onNeedsManualReconciliation(
      req: E,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
