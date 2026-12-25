package marcel.auth

import marcel.core.{OperationError, RefTo}
import marcel.read.TypedDb
import marcel.server.AppPublicUrl
import marcel.appaccess.{
  AppMembership,
  AppPeople,
  EmailOwnershipEvidence,
  IssuedEmail,
  LinkCounter,
  MembershipStatus
}
import marcel.i18n.FrameworkCopy

import java.time.Instant

enum InvitationLinkError:
  case Invalid, Superseded, NoLongerInvited, Expired

  def toOperationError: OperationError = this match
    case Invalid | NoLongerInvited =>
      OperationError.Permission("INVITATION_LINK_INVALID", FrameworkCopy.invitationLinkInvalid)
    case Superseded =>
      OperationError.Conflict(None, "INVITATION_LINK_STALE", FrameworkCopy.invitationLinkReplaced)
    case Expired =>
      OperationError.Permission("INVITATION_LINK_EXPIRED", FrameworkCopy.invitationLinkExpired)

/** What delivery needs to turn an invitation into an emailed link. */
final case class InvitationLinks(key: InvitationProofKey, publicUrl: AppPublicUrl)

object InvitationLinks:
  def derive(authSecret: Array[Byte], publicUrl: AppPublicUrl): Option[InvitationLinks] =
    InvitationProofKey
      .derive(authSecret)
      .map(InvitationLinks(_, publicUrl))

object EmailOwnershipProofs:
  final case class VerifiedInvitation private[EmailOwnershipProofs] (
      membership: RefTo[AppMembership]
  ):
    def evidence: EmailOwnershipEvidence = EmailOwnershipEvidence.InvitationLink(membership)

  def issue(
      membership: RefTo[AppMembership],
      linkCounter: LinkCounter,
      issuedAt: Instant,
      key: InvitationProofKey
  ): EmailProofToken =
    EmailProof.sign(
      key,
      membership.value,
      markerOf(linkCounter),
      MembershipStatus.invitationExpiry(issuedAt)
    )

  def verify(
      token: EmailProofToken,
      now: Instant,
      currentMembershipOf: RefTo[AppMembership] => Option[AppMembership],
      key: InvitationProofKey
  ): Either[InvitationLinkError, VerifiedInvitation] =
    for
      claim <- EmailProof.authenticate(token, key).toRight(InvitationLinkError.Invalid)
      membership <- currentMembershipOf(RefTo[AppMembership](claim.subject)).toRight(
        InvitationLinkError.NoLongerInvited
      )
      currentCounter <- membership.status match
        case MembershipStatus.Invited(_, linkCounter, _) => Right(linkCounter)
        case _ => Left(InvitationLinkError.NoLongerInvited)
      _ <- Either.cond(
        claim.wasIssuedFor(markerOf(currentCounter)),
        (),
        InvitationLinkError.Superseded
      )
      _ <- Either.cond(!claim.isExpiredAt(now), (), InvitationLinkError.Expired)
    yield VerifiedInvitation(membership.id)

  /** Rechecks the issued recipient against current identity before admitting its User. */
  private[marcel] def verifyCurrent(
      token: EmailProofToken,
      now: Instant,
      key: InvitationProofKey
  )(using db: TypedDb[?]): Either[InvitationLinkError, VerifiedInvitation] =
    for
      verified <- verify(token, now, db.view[AppMembership].find, key)
      person <- AppPeople.forMembership(verified.membership).toRight(InvitationLinkError.Invalid)
      counter <- person.membership.map(_.status) match
        case Some(MembershipStatus.Invited(_, counter, _)) => Right(counter)
        case _ => Left(InvitationLinkError.NoLongerInvited)
      _ <- Either.cond(
        IssuedEmail.scan.exists(email =>
          email.membership == verified.membership && email.linkCounter == counter &&
            email.to == person.email
        ),
        (),
        InvitationLinkError.Superseded
      )
    yield verified

  private def markerOf(linkCounter: LinkCounter): EmailProofMarker =
    EmailProofMarker.of(linkCounter.value.value.toString)
