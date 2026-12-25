package marcel.effects

import marcel.async.CurrentGuard
import marcel.core.EventDraft
import marcel.read.TypedDb
import marcel.server.AppPublicUrl
import marcel.appaccess.{AppMembership, AppPeople, MarcelInvitationEmailRequested, MembershipStatus}
import marcel.auth.{EmailOwnershipProofs, InvitationLinks}
import marcel.i18n.{FrameworkCopy, Message, Messages}

object InvitationUrl:
  private val PagePath = "auth/accept-invitation"

  def of(publicUrl: AppPublicUrl, encodedToken: String): String =
    LinkEmail.tokenUrl(publicUrl, PagePath, encodedToken)

object InvitationEmail:

  def render(messages: Messages, invitationLink: String, validDays: Int): LinkEmail =
    LinkEmail.render(
      messages.locale,
      subject = messages(FrameworkCopy.invitationEmailSubject),
      intro = messages(FrameworkCopy.invitationEmailIntro),
      action = messages(FrameworkCopy.acceptInvitation),
      expiry = messages.render(Message(FrameworkCopy.invitationEmailExpiry, "days" -> validDays)),
      link = invitationLink
    )

final class MarcelInvitationEmailHandler(links: InvitationLinks)
    extends FrameworkEmailEffectHandler[MarcelInvitationEmailRequested]:

  override def currentGuard(req: MarcelInvitationEmailRequested)(using
      db: TypedDb[Any]
  ): CurrentGuard =
    db.view[AppMembership].find(req.membership).map(_.status) match
      case Some(MembershipStatus.Invited(_, counter, _)) if counter == req.linkCounter =>
        if AppPeople.forMembership(req.membership).exists(_.email == req.to) then
          CurrentGuard.Proceed
        else CurrentGuard.Skip("the invitation recipient changed")
      case _ => CurrentGuard.Skip("the invitation was accepted, replaced or ended")

  def message(
      req: MarcelInvitationEmailRequested,
      ctx: EffectCtx
  ): Either[FrameworkEmailError, FrameworkEmailMessage] =
    val expiresAt = MembershipStatus.invitationExpiry(req.issuedAt)
    Either.cond(
      ctx.startedAt.isBefore(expiresAt), {
        val token = EmailOwnershipProofs.issue(
          req.membership,
          req.linkCounter,
          req.issuedAt,
          links.key
        )
        val email = InvitationEmail.render(
          ctx.i18n.default,
          InvitationUrl.of(links.publicUrl, token.value),
          MembershipStatus.InvitationLifetimeDays
        )
        FrameworkEmailMessage(req.to, email.subject, email.html, email.text)
      },
      FrameworkEmailError.LinkExpired
    )

  def onSucceeded(
      req: MarcelInvitationEmailRequested,
      ctx: EffectCtx,
      result: EmailMessageId
  )(using db: TypedDb[Any]): List[EventDraft] = Nil

  def onSkipped(req: MarcelInvitationEmailRequested, ctx: EffectCtx, reason: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

  def onTerminalFailure(
      req: MarcelInvitationEmailRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[FrameworkEmailError]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
