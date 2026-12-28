package marcel.appaccess

import marcel.codec.EnumCodec
import marcel.core.RefTo
import marcel.effects.{EffectStatus, TrackedEffectRecord, trackedEffects}
import marcel.read.TypedDb
import marcel.values.Email

import java.time.{Duration, Instant}

/** What people management shows next to an Invited person. */
enum InvitationDelivery derives EnumCodec:
  case Pending, Sent, Failed

object InvitationDelivery:

  def fromStatus(status: EffectStatus): InvitationDelivery = status match
    case EffectStatus.Queued | EffectStatus.Attempting | _: EffectStatus.Retrying |
        _: EffectStatus.AutoReconciling =>
      Pending
    case _: EffectStatus.Sent => Sent
    case _: EffectStatus.Failed | _: EffectStatus.Skipped |
        _: EffectStatus.NeedsManualReconciliation =>
      Failed

/** One tracked invitation email: the link it carries, its recipient and send state. */
private[marcel] final case class IssuedEmail(
    membership: RefTo[AppMembership],
    linkCounter: LinkCounter,
    to: Email,
    requestedAt: Instant,
    delivery: InvitationDelivery
)

private[marcel] object IssuedEmail:
  /** Reads every invitation email ever sent. */
  def scan(using db: TypedDb[?]): List[IssuedEmail] =
    db.trackedEffects[MarcelInvitationEmailRequested].all.map(issued)

  def sentFor(membership: RefTo[AppMembership])(using db: TypedDb[?]): List[IssuedEmail] =
    db.trackedEffects[MarcelInvitationEmailRequested].forEntity(membership).all.map(issued)

  private def issued(request: TrackedEffectRecord[MarcelInvitationEmailRequested]): IssuedEmail =
    IssuedEmail(
      request.value.membership,
      request.value.linkCounter,
      request.value.to,
      request.createdAt,
      InvitationDelivery.fromStatus(request.status)
    )

/** The newest delivery of each issued link. */
private[marcel] final case class IssuedDeliveries(
    byLink: Map[(RefTo[AppMembership], LinkCounter), InvitationDelivery]
):

  /** None unless Invited; a current link without a tracked email counts as failed. */
  def forMembership(membership: AppMembership): Option[InvitationDelivery] =
    membership.status match
      case MembershipStatus.Invited(_, linkCounter, _) =>
        Some(byLink.getOrElse((membership.id, linkCounter), InvitationDelivery.Failed))
      case _ => None

private[marcel] object IssuedDeliveries:

  def fromEmails(emails: List[IssuedEmail]): IssuedDeliveries =
    IssuedDeliveries(
      emails
        .groupBy(email => (email.membership, email.linkCounter))
        .view
        .mapValues(_.maxBy(_.requestedAt).delivery)
        .toMap
    )

  def scanFor(memberships: List[AppMembership])(using TypedDb[?]): IssuedDeliveries =
    val isAnyoneInvited = memberships.exists(_.status match
      case _: MembershipStatus.Invited => true
      case _ => false)
    fromEmails(if isAnyoneInvited then IssuedEmail.scan else Nil)

/** Caps invitation emails per recipient and per app inside a sliding window. */
final case class InvitationBudget(perRecipient: Int, perApp: Int, window: Duration):

  private[marcel] def allows(recipient: Email, now: Instant, issued: List[IssuedEmail]): Boolean =
    val recent = issued.filter(_.requestedAt.isAfter(now.minus(window)))
    recent.count(_.to == recipient) < perRecipient && recent.size < perApp

  def allows(recipient: Email, now: Instant)(using TypedDb[?]): Boolean =
    allows(recipient, now, IssuedEmail.scan)

object InvitationBudget:
  val standard: InvitationBudget = InvitationBudget(3, 30, Duration.ofHours(24))
