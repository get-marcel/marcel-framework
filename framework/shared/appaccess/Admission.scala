package marcel.appaccess

import marcel.codec.MarcelCodec
import marcel.core.{EventDraft, OperationError, RefTo}
import marcel.effects.EffectRequested
import marcel.entity.{User, delete, update}
import marcel.policy.{PermissionScope, ScopeRegistry}
import marcel.values.Email
import marcel.i18n.{FrameworkCopy, Message}

import java.time.Instant

sealed trait EmailOwnershipEvidence

object EmailOwnershipEvidence:
  final case class InvitationLink private[marcel] (membership: RefTo[AppMembership])
      extends EmailOwnershipEvidence

  final case class VerifiedProviderIdentity private[marcel] (email: Email)
      extends EmailOwnershipEvidence

enum EntryRequest:
  case SignUp
  case UnprovenSignUp
  case AcceptInvitation(evidence: EmailOwnershipEvidence)

object EntryRequest:
  /** A provider vouching for an invited email accepts its invitation. */
  def acceptingInvitation(person: PersonAccess): Option[EntryRequest] =
    Option.when(person.standing == AccessStanding.Invited)(
      AcceptInvitation(EmailOwnershipEvidence.VerifiedProviderIdentity(person.email))
    )

  /** A provider vouching for the email accepts an invitation, else signs up. */
  def byProvider(person: PersonAccess): EntryRequest =
    acceptingInvitation(person).getOrElse(SignUp)

enum PeopleOperation derives MarcelCodec:
  case Invite(roles: AdmissionRoles)
  case ResendInvitation
  case Approve
  case Decline
  case Block
  case Unblock
  case ChangeRoles(roles: AdmissionRoles)
  case Remove
  case Restore(confirmedRoles: AdmissionRoles)

/** The Active people who can manage people; an app keeps at least one of them. */
final case class ManagerRoster private[appaccess] (policy: AccessPolicy, holders: Set[Email]):

  def wouldBeEmptiedBy(target: Email, rolesAfter: Set[PermissionScope]): Boolean =
    holders == Set(target) && !ManagerRoster.canManage(policy, rolesAfter)

object ManagerRoster:
  def of(people: List[PersonAccess], policy: AccessPolicy): ManagerRoster =
    ManagerRoster(
      policy,
      people
        .filter(person =>
          person.membershipStatus.contains(MembershipStatus.Active) &&
            canManage(policy, person.userScopes)
        )
        .map(_.email)
        .toSet
    )

  /** Whoever can manage people holds one of these. */
  private[appaccess] def managingRoles(policy: AccessPolicy): Set[PermissionScope] =
    policy.authorities.filter(_.grants.management != ManagementReach.Nobody).map(_.role).toSet

  private def canManage(policy: AccessPolicy, roles: Set[PermissionScope]): Boolean =
    policy.authorityOf(roles).people.management != ManagementReach.Nobody

final case class AccessActor private[appaccess] (
    email: Email,
    authority: ActorAuthority,
    approvalRoles: AdmissionRoles,
    managers: ManagerRoster
)

object AccessActor:
  private[appaccess] def of(
      person: PersonAccess,
      policy: AccessPolicy,
      managers: ManagerRoster
  ): AccessActor =
    val authority =
      if person.membershipStatus.contains(MembershipStatus.Active) then
        policy.authorityOf(person.userScopes)
      else ActorAuthority.none
    AccessActor(person.email, authority, policy.entry.admissionRoles, managers)

enum AccessRefusal:
  case Unauthorized(reason: AuthorityRefusal)
  case Conflict(standing: AccessStanding)
  case EntryClosed
  case EmailOwnershipUnproven
  case InvitationLimitReached
  case InvitationsUnavailable
  case WouldLeaveNoManager

  def toOperationError: OperationError = this match
    case Unauthorized(reason) => reason.toOperationError
    case Conflict(standing) => standingConflict(standing)
    case EntryClosed => OperationError.Permission("ENTRY_CLOSED", FrameworkCopy.entryClosed)
    case EmailOwnershipUnproven =>
      OperationError.Permission("INVITATION_LINK_INVALID", FrameworkCopy.invitationLinkInvalid)
    case InvitationLimitReached =>
      OperationError.Conflict(
        None,
        "INVITATION_LIMIT_REACHED",
        FrameworkCopy.invitationLimitReached
      )
    case InvitationsUnavailable =>
      OperationError.Conflict(
        None,
        "INVITATIONS_UNAVAILABLE",
        FrameworkCopy.invitationsUnavailable
      )
    case WouldLeaveNoManager =>
      OperationError.Conflict(None, "WOULD_LEAVE_NO_MANAGER", FrameworkCopy.wouldLeaveNoManager)

  def toApplicantError: OperationError = this match
    case Conflict(standing) => applicantConflict(standing)
    case other => other.toOperationError

  def toAnonymousError: OperationError = this match
    case Conflict(_) => applicantConflict(AccessStanding.NeverAdmitted)
    case other => other.toApplicantError

  private def applicantConflict(standing: AccessStanding): OperationError =
    val (code, message) = standing match
      case AccessStanding.Active => ("ALREADY_A_MEMBER", FrameworkCopy.youAlreadyHaveAccess)
      case AccessStanding.AwaitingApproval =>
        ("REQUEST_AWAITING_APPROVAL", FrameworkCopy.yourRequestIsWaiting)
      case AccessStanding.Invited => ("INVITATION_PENDING", FrameworkCopy.youAreInvited)
      case AccessStanding.Removed | AccessStanding.Declined | AccessStanding.Blocked |
          AccessStanding.NeverAdmitted =>
        ("ACCESS_NOT_AVAILABLE", FrameworkCopy.accessNotAvailable)
    OperationError.Conflict(None, code, Message(message))

  private def standingConflict(standing: AccessStanding): OperationError =
    val (code, message) = standing match
      case AccessStanding.Active => ("PERSON_ACTIVE", FrameworkCopy.personAlreadyActive)
      case AccessStanding.Invited => ("PERSON_INVITED", FrameworkCopy.personAlreadyInvited)
      case AccessStanding.AwaitingApproval =>
        ("PERSON_AWAITING_APPROVAL", FrameworkCopy.personAwaitingApproval)
      case AccessStanding.Removed => ("PERSON_REMOVED", FrameworkCopy.personRemoved)
      case AccessStanding.Declined => ("PERSON_DECLINED", FrameworkCopy.personDeclined)
      case AccessStanding.Blocked => ("PERSON_BLOCKED", FrameworkCopy.personBlocked)
      case AccessStanding.NeverAdmitted =>
        ("PERSON_NEVER_ADMITTED", FrameworkCopy.personWithoutAccess)
    OperationError.Conflict(None, code, Message(message))

enum ApplicationChange:
  case Decided(appliedAt: Instant, outcome: ApplicationOutcome)
  case BlockLifted(blocked: AccessApplication, outcome: ApplicationOutcome)

/** App roles only: framework-reserved scopes never appear in either set. */
final case class RoleChange(granted: AdmissionRoles, revoked: AdmissionRoles)

object RoleChange:
  def between(heldScopes: Set[PermissionScope], target: AdmissionRoles): RoleChange =
    RoleChange(
      granted = AdmissionRoles.appRolesIn(target.values.diff(heldScopes)),
      revoked = AdmissionRoles.appRolesIn(heldScopes.diff(target.values))
    )

  /** Sets the held app roles to `target`, but only inside `budget`. */
  def within(
      budget: AdmissionRoles,
      heldScopes: Set[PermissionScope],
      target: AdmissionRoles
  ): RoleChange =
    val keptOutsideBudget = AdmissionRoles.appRolesIn(heldScopes.diff(budget.values))
    between(heldScopes, target ++ keptOutsideBudget)

final case class AccessChange private[appaccess] (
    person: PersonAccess,
    resultingStatus: Option[MembershipStatus],
    application: Option[ApplicationChange],
    roleChange: Option[RoleChange]
):
  private[appaccess] def withUser(userId: RefTo[User]): AccessChange =
    copy(person = person.copy(userId = Some(userId)))

  private[appaccess] def admissionDrafts: List[EventDraft] =
    membershipDrafts ++ application.toList.map(applicationDraft)

  private def membershipDrafts: List[EventDraft] =
    (person.membership, resultingStatus) match
      case (None, None) => Nil
      case (None, Some(status)) =>
        val created = AppMembership.create(
          NewAppMembership(Option.when(person.userId.isEmpty)(person.email), status, person.userId)
        )
        created.draft :: invitationEmail(created.entity.id)
      case (Some(existing), None) => List(existing.delete)
      case (Some(existing), Some(status))
          if existing.status == status && existing.userId == person.userId =>
        Nil
      case (Some(existing), Some(status)) =>
        existing
          .update(
            _.copy(
              status = status,
              email = Option.when(person.userId.isEmpty)(person.email),
              userId = person.userId
            )
          )
          .draft :: invitationEmail(existing.id)

  /** Every newly issued link is emailed in the batch that issues it. */
  private def invitationEmail(membershipId: RefTo[AppMembership]): List[EventDraft] =
    issuedInvitation.toList.map(issued =>
      EffectRequested.toDraft(
        MarcelInvitationEmailRequested(
          person.email,
          membershipId,
          issued.linkCounter,
          issued.issuedAt
        )
      )
    )

  private[appaccess] def isRestoration: Boolean =
    person.standing == AccessStanding.Removed && resultingStatus.contains(MembershipStatus.Active)

  private[appaccess] def issuedInvitation: Option[MembershipStatus.Invited] =
    resultingStatus.collect {
      case issued: MembershipStatus.Invited if !person.membershipStatus.contains(issued) => issued
    }

  private def applicationDraft(change: ApplicationChange): EventDraft =
    change match
      case ApplicationChange.Decided(appliedAt, outcome) =>
        AccessApplication
          .create(NewAccessApplication(person.email, appliedAt, outcome, person.userId))
          .draft
      case ApplicationChange.BlockLifted(blocked, outcome) =>
        blocked.update(_.copy(outcome = outcome)).draft

  /** Self-admission grants `roles` and revokes nothing. */
  private[appaccess] def admitting(roles: AdmissionRoles): AccessChange =
    admittingWithin(budget = roles, roles)

  private[appaccess] def admittingWithin(
      budget: AdmissionRoles,
      roles: AdmissionRoles
  ): AccessChange =
    copy(
      resultingStatus = Some(MembershipStatus.Active),
      roleChange = Some(RoleChange.within(budget, person.userScopes, roles))
    )

  private[appaccess] def deciding(appliedAt: Instant, outcome: ApplicationOutcome): AccessChange =
    copy(application = Some(ApplicationChange.Decided(appliedAt, outcome)))

object AccessChange:
  private[appaccess] def startingFrom(person: PersonAccess): AccessChange =
    AccessChange(person, person.membershipStatus, None, None)

object Admission:
  def enter(
      person: PersonAccess,
      request: EntryRequest,
      entry: EntryPolicy,
      registry: ScopeRegistry[?],
      at: Instant
  ): Either[AccessRefusal, AccessChange] =
    val transition = AccessChange.startingFrom(person)
    request match
      case EntryRequest.SignUp =>
        entry match
          case EntryPolicy.InviteOnly => Left(AccessRefusal.EntryClosed)
          case _ if !isOpenToAdmission(person) => conflict(person)
          case EntryPolicy.OpenSignUp(initialRoles) => Right(transition.admitting(initialRoles))
          case EntryPolicy.ApprovalRequired(_) =>
            Right(transition.copy(resultingStatus = Some(MembershipStatus.AwaitingApproval(at))))
      case EntryRequest.UnprovenSignUp =>
        entry match
          case EntryPolicy.OpenSignUp(initialRoles) if isOpenToAdmission(person) =>
            Right(transition.admitting(initialRoles))
          case EntryPolicy.OpenSignUp(_) => conflict(person)
          case EntryPolicy.InviteOnly | EntryPolicy.ApprovalRequired(_) =>
            Left(AccessRefusal.EntryClosed)
      case EntryRequest.AcceptInvitation(evidence) =>
        for
          _ <- Either.cond(
            isOwnershipProven(evidence, person),
            (),
            AccessRefusal.EmailOwnershipUnproven
          )
          invitation <- invitationOf(person)
        yield transition.admitting(invitation.roles.retainedIn(registry))

  def manage(
      person: PersonAccess,
      operation: PeopleOperation,
      actor: AccessActor,
      registry: ScopeRegistry[?],
      at: Instant
  ): Either[AccessRefusal, AccessChange] =
    val management = PeopleManagement(person, actor, registry, at)
    operation match
      case PeopleOperation.Invite(roles) => management.invite(roles)
      case PeopleOperation.ResendInvitation => management.resendInvitation
      case PeopleOperation.Approve => management.approve
      case PeopleOperation.Decline => management.decline
      case PeopleOperation.Block => management.block
      case PeopleOperation.Unblock => management.unblock
      case PeopleOperation.ChangeRoles(roles) => management.changeRoles(roles)
      case PeopleOperation.Remove => management.remove
      case PeopleOperation.Restore(confirmedRoles) => management.restore(confirmedRoles)

  /** Admits without the entry policy; only framework-owned paths may call it. */
  def admitByFramework(person: PersonAccess, roles: AdmissionRoles): AccessChange =
    AccessChange.startingFrom(person).admitting(roles)

  def reconcileEntryMode(
      person: PersonAccess,
      from: EntryMode,
      to: EntryPolicy,
      at: Instant
  ): AccessChange =
    val transition = AccessChange.startingFrom(person)
    val decision = Decision(DecidedBy.EntryModeChange(from, to.mode), at)
    (person.membershipStatus, to) match
      case _ if from == to.mode => transition
      case (
            Some(MembershipStatus.AwaitingApproval(appliedAt)),
            EntryPolicy.OpenSignUp(initialRoles)
          ) =>
        transition
          .admitting(initialRoles)
          .deciding(appliedAt, ApplicationOutcome.Approved(decision))
      case (Some(MembershipStatus.AwaitingApproval(appliedAt)), EntryPolicy.InviteOnly) =>
        transition
          .copy(resultingStatus = None)
          .deciding(appliedAt, ApplicationOutcome.Declined(decision))
      case _ => transition

  private def isOpenToAdmission(person: PersonAccess): Boolean =
    person.standing == AccessStanding.NeverAdmitted || person.standing == AccessStanding.Declined

  private def isOwnershipProven(evidence: EmailOwnershipEvidence, person: PersonAccess): Boolean =
    evidence match
      case EmailOwnershipEvidence.InvitationLink(membership) =>
        person.membership.exists(_.id == membership)
      case EmailOwnershipEvidence.VerifiedProviderIdentity(email) => email == person.email

  private def invitationOf(person: PersonAccess): Either[AccessRefusal, MembershipStatus.Invited] =
    person.membershipStatus match
      case Some(invitation: MembershipStatus.Invited) => Right(invitation)
      case _ => conflict(person)

  private def conflict[A](person: PersonAccess): Either[AccessRefusal, A] =
    Left(AccessRefusal.Conflict(person.standing))

  private final class PeopleManagement(
      person: PersonAccess,
      actor: AccessActor,
      registry: ScopeRegistry[?],
      at: Instant
  ):
    private val authority = actor.authority
    private val assignableRoles = authority.people.assignableRoles
    private val decision = Decision(DecidedBy.Person(actor.email), at)
    private val transition = AccessChange.startingFrom(person)

    private val targetRoles: Set[PermissionScope] =
      val roles = person.membershipStatus match
        case Some(MembershipStatus.Invited(invitedRoles, _, _)) => invitedRoles.values
        case Some(MembershipStatus.Removed(removedFrom)) => person.rolesBefore(removedFrom)
        case _ => person.userScopes
      roles.intersect(registry.all)

    def invite(roles: AdmissionRoles): Either[AccessRefusal, AccessChange] =
      for
        _ <- authorized(authority.authorizeInvitation(roles))
        _ <- requireStanding(isOpenToAdmission(person))
      yield transition.copy(resultingStatus =
        Some(MembershipStatus.Invited(roles, LinkCounter.first, at))
      )

    def resendInvitation: Either[AccessRefusal, AccessChange] =
      val acceptanceRoles = person.membershipStatus match
        case Some(MembershipStatus.Invited(invitedRoles, _, _)) => invitedRoles.retainedIn(registry)
        case _ => AdmissionRoles.none
      for
        _ <- authorized(authority.authorizeInvitation(acceptanceRoles))
        invitation <- invitationOf(person)
      yield transition.copy(resultingStatus =
        Some(invitation.copy(linkCounter = invitation.linkCounter.next, issuedAt = at))
      )

    def approve: Either[AccessRefusal, AccessChange] =
      decidePending(
        transition.admittingWithin(assignableRoles, actor.approvalRoles),
        ApplicationOutcome.Approved(decision)
      )

    def decline: Either[AccessRefusal, AccessChange] =
      decidePending(transition.copy(resultingStatus = None), ApplicationOutcome.Declined(decision))

    def block: Either[AccessRefusal, AccessChange] =
      decidePending(
        transition.copy(resultingStatus = None),
        ApplicationOutcome.Blocked(decision, lifted = None)
      )

    def unblock: Either[AccessRefusal, AccessChange] =
      for
        _ <- authorized(authority.authorizeManagement(Set.empty, AdmissionRoles.none))
        blocked <- person.blocked.toRight(AccessRefusal.Conflict(person.standing))
      yield transition.copy(application = Some(blocked.lifted(by = decision)))

    def changeRoles(roles: AdmissionRoles): Either[AccessRefusal, AccessChange] =
      val roleChange = RoleChange.within(assignableRoles, person.userScopes, roles)
      for
        _ <- authorized(authority.authorizeManagement(targetRoles, roleChange.granted))
        _ <- requireStanding(person.membershipStatus.contains(MembershipStatus.Active))
        _ <- keepsAManager(
          person.userScopes.diff(roleChange.revoked.values) ++ roleChange.granted.values
        )
      yield transition.copy(roleChange = Some(roleChange))

    def remove: Either[AccessRefusal, AccessChange] =
      for
        _ <- authorized(authority.authorizeManagement(targetRoles, AdmissionRoles.none))
        removedFrom <- person.membershipStatus match
          case Some(MembershipStatus.Active) => Right(RemovedFrom.Active)
          case Some(MembershipStatus.Invited(roles, linkCounter, _)) =>
            Right(RemovedFrom.Invitation(roles, linkCounter))
          case _ => conflict(person)
        _ <- keepsAManager(Set.empty)
      yield transition.copy(resultingStatus = Some(MembershipStatus.Removed(removedFrom)))

    def restore(confirmedRoles: AdmissionRoles): Either[AccessRefusal, AccessChange] =
      for
        _ <- authorized(authority.authorizeManagement(targetRoles, confirmedRoles))
        restoredChange <- person.membershipStatus match
          case Some(MembershipStatus.Removed(RemovedFrom.Active)) =>
            Right(transition.admittingWithin(assignableRoles, confirmedRoles))
          // An invitee never proved the email, so restore issues a newer link.
          case Some(MembershipStatus.Removed(RemovedFrom.Invitation(_, linkCounter))) =>
            val invitation = MembershipStatus.Invited(confirmedRoles, linkCounter.next, at)
            Right(transition.copy(resultingStatus = Some(invitation)))
          case _ => conflict(person)
      yield restoredChange

    private def decidePending(
        change: AccessChange,
        outcome: ApplicationOutcome
    ): Either[AccessRefusal, AccessChange] =
      for
        _ <- authorized(authority.authorizeApplicationDecision)
        appliedAt <- person.membershipStatus match
          case Some(MembershipStatus.AwaitingApproval(appliedAt)) => Right(appliedAt)
          case _ => conflict(person)
      yield change.deciding(appliedAt, outcome)

    private def authorized(check: Either[AuthorityRefusal, Unit]): Either[AccessRefusal, Unit] =
      check.left.map(AccessRefusal.Unauthorized(_))

    private def keepsAManager(rolesAfter: Set[PermissionScope]): Either[AccessRefusal, Unit] =
      Either.cond(
        !actor.managers.wouldBeEmptiedBy(person.email, rolesAfter),
        (),
        AccessRefusal.WouldLeaveNoManager
      )

    private def requireStanding(isAllowed: Boolean): Either[AccessRefusal, Unit] =
      if isAllowed then Right(()) else conflict(person)
