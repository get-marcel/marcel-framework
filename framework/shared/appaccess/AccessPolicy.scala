package marcel.appaccess

import cats.data.NonEmptySet
import io.circe.{Decoder, Encoder}
import marcel.codec.{EnumCodec, MarcelCodec}
import marcel.core.OperationError
import marcel.policy.{MarcelScope, PermissionScope, ScopeRegistry}
import marcel.i18n.{FrameworkCopy, Message}

import scala.annotation.implicitNotFound
import scala.collection.immutable.SortedSet

final case class ReservedAdmissionRoles(scopes: NonEmptySet[PermissionScope])

/** App roles an admission may grant; never a framework-reserved scope. */
final case class AdmissionRoles private (values: Set[PermissionScope]):
  def ++(other: AdmissionRoles): AdmissionRoles = AdmissionRoles(values ++ other.values)

  def outside(budget: AdmissionRoles): Option[NonEmptySet[PermissionScope]] =
    NonEmptySet.fromSet(SortedSet.from(values.diff(budget.values)))

  def retainedIn(registry: ScopeRegistry[?]): AdmissionRoles =
    AdmissionRoles(values.intersect(registry.appScopes))

object AdmissionRoles:
  val none: AdmissionRoles = AdmissionRoles(Set.empty)

  /** Boot holds these to registered app scopes, never framework ones. */
  def apply(roles: MarcelScope*): AdmissionRoles = AdmissionRoles(roles.map(_.permission).toSet)

  def appRolesIn(scopes: Set[PermissionScope]): AdmissionRoles =
    AdmissionRoles(scopes.diff(PermissionScope.frameworkScopes))

  def of(roles: Set[PermissionScope]): Either[ReservedAdmissionRoles, AdmissionRoles] =
    NonEmptySet
      .fromSet(SortedSet.from(roles.intersect(PermissionScope.frameworkScopes)))
      .map(ReservedAdmissionRoles(_))
      .toLeft(AdmissionRoles(roles))

  given Encoder[AdmissionRoles] = Encoder[Set[PermissionScope]].contramap(_.values)
  given Decoder[AdmissionRoles] =
    Decoder[Set[PermissionScope]].emap(roles =>
      of(roles).left.map(reserved =>
        val names = reserved.scopes.toNonEmptyList.toList.map(_.value)
        s"admission cannot grant reserved scopes: ${names.mkString(", ")}"
      )
    )

enum EntryMode derives EnumCodec:
  case InviteOnly, OpenSignUp, ApprovalRequired

enum EntryPolicy derives MarcelCodec:
  case InviteOnly
  case OpenSignUp(initialRoles: AdmissionRoles)
  case ApprovalRequired(approvedRoles: AdmissionRoles)

  def mode: EntryMode = this match
    case InviteOnly => EntryMode.InviteOnly
    case OpenSignUp(_) => EntryMode.OpenSignUp
    case ApprovalRequired(_) => EntryMode.ApprovalRequired

  def admissionRoles: AdmissionRoles = this match
    case InviteOnly => AdmissionRoles.none
    case OpenSignUp(initialRoles) => initialRoles
    case ApprovalRequired(approvedRoles) => approvedRoles

enum ApprovalAuthority derives MarcelCodec:
  case Undeclared
  case DeclaredFor(roles: NonEmptySet[PermissionScope])

  def deciderRoles: NonEmptySet[PermissionScope] = this match
    case Undeclared => NonEmptySet.one(PermissionScope.MarcelAdmin)
    case DeclaredFor(roles) => roles

  private[appaccess] def isHeldBy(actorRoles: Set[PermissionScope]): Boolean =
    deciderRoles.exists(actorRoles.contains)

object ApprovalAuthority:
  def declaredFor(role: MarcelScope, roles: MarcelScope*): ApprovalAuthority =
    DeclaredFor(NonEmptySet.of(role.permission, roles.map(_.permission)*))

enum ManagementReach derives EnumCodec:
  case Nobody, WithinAssignableRoles, Everyone

  def widest(other: ManagementReach): ManagementReach =
    if this == Everyone || other == Everyone then Everyone
    else if this == WithinAssignableRoles || other == WithinAssignableRoles then
      WithinAssignableRoles
    else Nobody

final case class PeopleGrants(
    canInvite: Boolean,
    assignableRoles: AdmissionRoles,
    management: ManagementReach
) derives MarcelCodec:
  private[appaccess] def join(other: PeopleGrants): PeopleGrants =
    PeopleGrants(
      canInvite = canInvite || other.canInvite,
      assignableRoles = assignableRoles ++ other.assignableRoles,
      management = management.widest(other.management)
    )

object PeopleGrants:
  val none: PeopleGrants =
    PeopleGrants(
      canInvite = false,
      assignableRoles = AdmissionRoles.none,
      management = ManagementReach.Nobody
    )

/** People authority that every holder of `role` receives while Active. */
final case class PeopleAuthority(role: PermissionScope, grants: PeopleGrants) derives MarcelCodec

final case class AccessPolicy(
    entry: EntryPolicy,
    approval: ApprovalAuthority,
    authorities: List[PeopleAuthority]
) derives MarcelCodec:

  def authorityOf(actorRoles: Set[PermissionScope]): ActorAuthority =
    ActorAuthority(
      people = authorities
        .collect { case authority if actorRoles.contains(authority.role) => authority.grants }
        .foldLeft(PeopleGrants.none)(_.join(_)),
      canDecideApplications = approval.isHeldBy(actorRoles)
    )

/** An app's access policy and the app roles its builder starts with. */
@implicitNotFound(
  "No app access: run `marcel app scaffold` to generate shared/ContractAccess.scala " +
    "from the contract's accessPolicy."
)
final case class DeclaredAccess(policy: AccessPolicy, builderRoles: Set[PermissionScope]):

  /** Named roles the registry lacks; admission and assignment take app scopes only. */
  def rolesOutside(registry: ScopeRegistry[?]): Set[PermissionScope] =
    val approvers = policy.approval match
      case ApprovalAuthority.Undeclared => Set.empty[PermissionScope]
      case ApprovalAuthority.DeclaredFor(roles) => roles.toSortedSet.toSet
    val holders = approvers ++ builderRoles ++ policy.authorities.map(_.role)
    val granted = policy.entry.admissionRoles.values ++
      policy.authorities.flatMap(_.grants.assignableRoles.values)
    granted.diff(registry.appScopes) ++ holders.diff(registry.all)

  def opensRegistration: Boolean = policy.entry.mode == EntryMode.OpenSignUp

  def firstAdminScopes: Set[PermissionScope] = builderRoles + PermissionScope.MarcelAdmin

object DeclaredAccess:
  val inviteOnly: DeclaredAccess = DeclaredAccess(
    AccessPolicy(EntryPolicy.InviteOnly, ApprovalAuthority.Undeclared, Nil),
    builderRoles = Set.empty
  )

enum AuthorityRefusal:
  case CannotInvite
  case CannotDecideApplications
  case CannotManagePeople
  case CannotViewPeople
  case TargetOutsideAuthority(roles: NonEmptySet[PermissionScope])
  case RolesOutsideAuthority(roles: NonEmptySet[PermissionScope])

  def toOperationError: OperationError = this match
    case CannotInvite =>
      OperationError.Permission("CANNOT_INVITE", FrameworkCopy.cannotInvitePeople)
    case CannotDecideApplications =>
      OperationError.Permission("CANNOT_DECIDE_APPLICATIONS", FrameworkCopy.cannotDecideRequests)
    case CannotManagePeople =>
      OperationError.Permission("CANNOT_MANAGE_PEOPLE", FrameworkCopy.cannotManagePeople)
    case CannotViewPeople =>
      OperationError.Permission("CANNOT_VIEW_PEOPLE", FrameworkCopy.cannotViewPeople)
    case TargetOutsideAuthority(roles) =>
      OperationError.Permission(
        "PERSON_OUTSIDE_AUTHORITY",
        Message(FrameworkCopy.personOutsideAuthority, "roles" -> namesOf(roles))
      )
    case RolesOutsideAuthority(roles) =>
      OperationError.Permission(
        "ROLES_OUTSIDE_AUTHORITY",
        Message(FrameworkCopy.rolesOutsideAuthority, "roles" -> namesOf(roles))
      )

  private def namesOf(roles: NonEmptySet[PermissionScope]): String =
    roles.toSortedSet.toList.map(_.value).sorted.mkString(", ")

final case class ActorAuthority private[appaccess] (
    people: PeopleGrants,
    canDecideApplications: Boolean
):
  def authorizeInvitation(roles: AdmissionRoles): Either[AuthorityRefusal, Unit] =
    if !people.canInvite then Left(AuthorityRefusal.CannotInvite)
    else withinAssignableRoles(roles)

  def authorizeApplicationDecision: Either[AuthorityRefusal, Unit] =
    Either.cond(canDecideApplications, (), AuthorityRefusal.CannotDecideApplications)

  def authorizeListing: Either[AuthorityRefusal, Unit] =
    val holdsPeopleAuthority =
      people.canInvite || people.management != ManagementReach.Nobody || canDecideApplications
    Either.cond(holdsPeopleAuthority, (), AuthorityRefusal.CannotViewPeople)

  def authorizeManagement(
      targetRoles: Set[PermissionScope],
      grantedRoles: AdmissionRoles
  ): Either[AuthorityRefusal, Unit] =
    people.management match
      case ManagementReach.Nobody => Left(AuthorityRefusal.CannotManagePeople)
      case ManagementReach.WithinAssignableRoles =>
        for
          _ <- targetWithinAssignableRoles(targetRoles)
          _ <- withinAssignableRoles(grantedRoles)
        yield ()
      case ManagementReach.Everyone => withinAssignableRoles(grantedRoles)

  private def targetWithinAssignableRoles(
      targetRoles: Set[PermissionScope]
  ): Either[AuthorityRefusal, Unit] =
    NonEmptySet
      .fromSet(SortedSet.from(targetRoles.diff(people.assignableRoles.values)))
      .toLeft(())
      .left
      .map(AuthorityRefusal.TargetOutsideAuthority(_))

  private def withinAssignableRoles(roles: AdmissionRoles): Either[AuthorityRefusal, Unit] =
    roles
      .outside(people.assignableRoles)
      .toLeft(())
      .left
      .map(AuthorityRefusal.RolesOutsideAuthority(_))

object ActorAuthority:
  val none: ActorAuthority =
    ActorAuthority(people = PeopleGrants.none, canDecideApplications = false)
