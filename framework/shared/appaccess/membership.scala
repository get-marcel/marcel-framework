package marcel.appaccess

import io.circe.{Decoder, Encoder}
import marcel.i18n.{FrameworkCopy, Message}
import marcel.codec.MarcelCodec
import marcel.core.{Entity, RefTo}
import marcel.entity.{MarcelEntity, MarcelEntityCompanion, User, systemEntity, uniqueKeys}
import marcel.forms.{MarcelValidator, ValidationCode, ValidationError}
import marcel.read.TypedDb
import marcel.values.{Email, PositiveInt}

import java.time.{Duration, Instant}
import java.time.temporal.ChronoUnit

/** Link issue number; only the membership's current counter verifies. */
final case class LinkCounter(value: PositiveInt):
  def next: LinkCounter = LinkCounter(PositiveInt.unsafe(value.value + 1))

object LinkCounter:
  val first: LinkCounter = LinkCounter(PositiveInt.unsafe(1))

  given Encoder[LinkCounter] = Encoder[PositiveInt].contramap(_.value)
  given Decoder[LinkCounter] = Decoder[PositiveInt].map(LinkCounter(_))

enum RemovedFrom derives MarcelCodec:
  case Active
  case Invitation(roles: AdmissionRoles, linkCounter: LinkCounter)

/** Admission only; granted roles live in `User.scopes` and count if Active. */
enum MembershipStatus derives MarcelCodec:
  case Invited(roles: AdmissionRoles, linkCounter: LinkCounter, issuedAt: Instant)
  case AwaitingApproval(appliedAt: Instant)
  case Active
  case Removed(from: RemovedFrom)

object MembershipStatus:
  val InvitationLifetimeDays: Int = 7
  val InvitationLifetime: Duration = Duration.ofDays(InvitationLifetimeDays)

  def invitationExpiry(issuedAt: Instant): Instant =
    issuedAt.truncatedTo(ChronoUnit.SECONDS).plus(InvitationLifetime)

/** Email-only before account creation; linked memberships retain only the User ID. */
@systemEntity
@uniqueKeys("email")
@uniqueKeys("userId")
case class AppMembership(
    id: RefTo[AppMembership],
    createdAt: Instant,
    updatedAt: Instant,
    email: Option[Email],
    status: MembershipStatus,
    userId: Option[RefTo[User]]
) extends Entity[AppMembership] derives MarcelCodec, MarcelEntity:
  def user(using db: TypedDb[?]): Option[User] = userId.flatMap(db.view[User].find)

object AppMembership extends MarcelEntityCompanion[AppMembership]:
  def of(userId: RefTo[User])(using db: TypedDb[?]): Option[AppMembership] =
    db.view[AppMembership].referencing(_.userId, userId).headOption

  def invitedEmail(email: Email)(using db: TypedDb[?]): Option[AppMembership] =
    db.view[AppMembership].where(row => row.userId.isEmpty && row.email.contains(email)).headOption

  given MarcelValidator[AppMembership] = MarcelValidator { membership =>
    val isIdentityExclusive = membership.email.isDefined != membership.userId.isDefined
    val needsUser = membership.status match
      case MembershipStatus.Active | MembershipStatus.AwaitingApproval(_) |
          MembershipStatus.Removed(RemovedFrom.Active) =>
        true
      case _ => false
    Option
      .when(!isIdentityExclusive || (needsUser && membership.userId.isEmpty))(
        ValidationError
          .Form(ValidationCode.InvalidForm, Message(FrameworkCopy.membershipIdentityInvalid))
      )
      .toList
  }

case class NewAppMembership(
    email: Option[Email],
    status: MembershipStatus,
    userId: Option[RefTo[User]]
) derives MarcelCodec

enum DecidedBy derives MarcelCodec:
  case Person(email: Email)
  case EntryModeChange(from: EntryMode, to: EntryMode)

final case class Decision(by: DecidedBy, at: Instant) derives MarcelCodec

enum ApplicationOutcome derives MarcelCodec:
  case Approved(decision: Decision)
  case Declined(decision: Decision)
  case Blocked(decision: Decision, lifted: Option[Decision])

/** A decided attempt; an absent User reference is readable only for legacy conversion. */
@systemEntity
case class AccessApplication(
    id: RefTo[AccessApplication],
    createdAt: Instant,
    updatedAt: Instant,
    email: Email,
    appliedAt: Instant,
    outcome: ApplicationOutcome,
    userId: Option[RefTo[User]]
) extends Entity[AccessApplication] derives MarcelCodec, MarcelEntity:
  def user(using db: TypedDb[?]): Option[User] = userId.flatMap(db.view[User].find)

object AccessApplication extends MarcelEntityCompanion[AccessApplication]:
  given MarcelValidator[AccessApplication] = MarcelValidator { application =>
    Option
      .when(application.userId.isEmpty)(
        ValidationError
          .Form(ValidationCode.InvalidForm, Message(FrameworkCopy.membershipIdentityInvalid))
      )
      .toList
  }

  val attemptOrder: Ordering[AccessApplication] =
    Ordering.by(application => (application.appliedAt.toEpochMilli, application.id.value))

case class NewAccessApplication(
    email: Email,
    appliedAt: Instant,
    outcome: ApplicationOutcome,
    userId: Option[RefTo[User]]
) derives MarcelCodec
