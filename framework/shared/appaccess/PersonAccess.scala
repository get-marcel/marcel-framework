package marcel.appaccess

import marcel.codec.{EnumCodec, MarcelCodec}
import marcel.core.RefTo
import marcel.entity.User
import marcel.policy.PermissionScope
import marcel.values.Email

enum AccessStanding derives EnumCodec:
  case Active, Invited, AwaitingApproval, Removed, Declined, Blocked, NeverAdmitted

  def canResetPassword: Boolean = this match
    case Active | Invited | AwaitingApproval => true
    case Declined | NeverAdmitted | Removed | Blocked => false

  def canAct: Boolean = this == Active

object AccessStanding:
  def of(status: MembershipStatus): AccessStanding = status match
    case MembershipStatus.Invited(_, _, _) => Invited
    case MembershipStatus.AwaitingApproval(_) => AwaitingApproval
    case MembershipStatus.Active => Active
    case MembershipStatus.Removed(_) => Removed

final case class BlockedApplication(application: AccessApplication, blockDecision: Decision):
  def lifted(by: Decision): ApplicationChange.BlockLifted =
    ApplicationChange.BlockLifted(
      application,
      ApplicationOutcome.Blocked(blockDecision, lifted = Some(by))
    )

final case class PersonAccess(
    email: Email,
    membership: Option[AppMembership],
    applications: List[AccessApplication],
    userScopes: Set[PermissionScope],
    userId: Option[RefTo[User]] = None
) derives MarcelCodec:

  def membershipStatus: Option[MembershipStatus] = membership.map(_.status)

  def standing: AccessStanding =
    membershipStatus.map(AccessStanding.of).getOrElse(standingWithoutMembership)

  private def standingWithoutMembership: AccessStanding =
    if blocked.isDefined then AccessStanding.Blocked
    else
      applications.maxOption(using AccessApplication.attemptOrder).map(_.outcome) match
        case Some(ApplicationOutcome.Declined(_)) => AccessStanding.Declined
        case _ => AccessStanding.NeverAdmitted

  def canAct: Boolean = standing.canAct

  def blocked: Option[BlockedApplication] =
    if membership.isDefined then None
    else
      applications
        .flatMap(application =>
          application.outcome match
            case ApplicationOutcome.Blocked(blockDecision, None) =>
              Some(BlockedApplication(application, blockDecision))
            case _ => None
        )
        .maxByOption(_.application)(using AccessApplication.attemptOrder)

  def restorableRoles: Set[PermissionScope] =
    membershipStatus match
      case Some(MembershipStatus.Removed(removedFrom)) => rolesBefore(removedFrom)
      case _ => Set.empty

  private[appaccess] def rolesBefore(removedFrom: RemovedFrom): Set[PermissionScope] =
    removedFrom match
      case RemovedFrom.Active => userScopes
      case RemovedFrom.Invitation(invitedRoles, _) => invitedRoles.values
