package marcel.appaccess

import marcel.codec.{EnumCodec, MarcelCodec}
import marcel.policy.{PermissionScope, ScopeLabel}
import marcel.values.Email

import java.time.Instant

enum PersonAction derives EnumCodec:
  case ResendInvitation, Approve, Decline, Block, Unblock, ChangeRoles, Remove, Restore

  def operation: PeopleOperation = this match
    case ResendInvitation => PeopleOperation.ResendInvitation
    case Approve => PeopleOperation.Approve
    case Decline => PeopleOperation.Decline
    case Block => PeopleOperation.Block
    case Unblock => PeopleOperation.Unblock
    case ChangeRoles => PeopleOperation.ChangeRoles(AdmissionRoles.none)
    case Remove => PeopleOperation.Remove
    case Restore => PeopleOperation.Restore(AdmissionRoles.none)

object PersonAction:

  def offered(person: PersonAccess, decision: PeopleDecision): List[PersonAction] =
    PersonAction.values.toList.filter(action => decision.of(person, action.operation).isRight)

enum ApplicationResult derives EnumCodec:
  case Approved, Declined, Blocked, BlockLifted

/** `decidedBy` is empty when an entry-mode change made the decision. */
final case class ApplicationRecord(
    appliedAt: Instant,
    result: ApplicationResult,
    decidedBy: Option[Email],
    decidedAt: Instant
) derives MarcelCodec

object ApplicationRecord:

  /** A lifted block keeps both decisions: the block, then its lifting. */
  def of(application: AccessApplication): List[ApplicationRecord] =
    application.outcome match
      case ApplicationOutcome.Approved(decision) =>
        List(recorded(application, ApplicationResult.Approved, decision))
      case ApplicationOutcome.Declined(decision) =>
        List(recorded(application, ApplicationResult.Declined, decision))
      case ApplicationOutcome.Blocked(decision, None) =>
        List(recorded(application, ApplicationResult.Blocked, decision))
      case ApplicationOutcome.Blocked(decision, Some(lifted)) =>
        List(
          recorded(application, ApplicationResult.Blocked, decision),
          recorded(application, ApplicationResult.BlockLifted, lifted)
        )

  private def recorded(
      application: AccessApplication,
      result: ApplicationResult,
      decision: Decision
  ): ApplicationRecord =
    val decidedBy = decision.by match
      case DecidedBy.Person(email) => Some(email)
      case DecidedBy.EntryModeChange(_, _) => None
    ApplicationRecord(application.appliedAt, result, decidedBy, decision.at)

/** Write requests take `scope`. */
final case class LabeledRole(scope: PermissionScope, label: String) derives MarcelCodec

object LabeledRole:
  private[appaccess] def among(
      scopes: Iterable[PermissionScope],
      appRoles: List[ScopeLabel]
  ): List[LabeledRole] =
    val wanted = scopes.toSet
    appRoles.collect { case ScopeLabel(scope, label) if wanted(scope) => LabeledRole(scope, label) }

/** `roles`: held, invited with, or held before removal. */
final case class PersonEntry(
    email: Email,
    standing: AccessStanding,
    roles: List[LabeledRole],
    delivery: Option[InvitationDelivery],
    applications: List[ApplicationRecord],
    actions: List[PersonAction]
) derives MarcelCodec

object PersonEntry:

  /** `appRoles`: every app role in enum order, labeled; held roles outside it are not shown. */
  def of(
      listedPerson: ListedPerson,
      decision: PeopleDecision,
      appRoles: List[ScopeLabel]
  ): PersonEntry =
    val person = listedPerson.access
    PersonEntry(
      email = person.email,
      standing = person.standing,
      roles = LabeledRole.among(listedPerson.shownRoles, appRoles),
      delivery = listedPerson.delivery,
      applications = person.applications.flatMap(ApplicationRecord.of),
      actions = PersonAction.offered(person, decision)
    )

final case class PeopleDirectory(
    people: List[PersonEntry],
    canInvite: Boolean,
    assignableRoles: List[LabeledRole]
) derives MarcelCodec

object PeopleDirectory:

  /** `appRoles`: every app role in enum order, labeled in the page's locale. */
  def of(
      listedPeople: List[ListedPerson],
      decision: PeopleDecision,
      appRoles: List[ScopeLabel]
  ): PeopleDirectory =
    val authority = decision.actor.authority
    PeopleDirectory(
      people = listedPeople.map(PersonEntry.of(_, decision, appRoles)),
      canInvite = authority.authorizeInvitation(AdmissionRoles.none).isRight,
      assignableRoles = LabeledRole.among(authority.people.assignableRoles.values, appRoles)
    )

final case class InvitePersonRequest(email: Email, roles: AdmissionRoles) derives MarcelCodec

final case class ChangeRolesRequest(roles: AdmissionRoles) derives MarcelCodec

enum ApplicationDecision derives EnumCodec:
  case Approve, Decline, Block

  def operation: PeopleOperation = this match
    case Approve => PeopleOperation.Approve
    case Decline => PeopleOperation.Decline
    case Block => PeopleOperation.Block

final case class ApplicationDecisionRequest(decision: ApplicationDecision) derives MarcelCodec

final case class RestorePersonRequest(confirmedRoles: AdmissionRoles) derives MarcelCodec
