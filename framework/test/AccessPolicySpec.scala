package marcel.test

import cats.data.NonEmptySet
import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.core.*
import marcel.policy.*
import marcel.appaccess.*
import app.ScopeFixtures.OwnerAndMember
import munit.FunSuite

import scala.collection.immutable.SortedSet

import AppAccessFixtures.admissionRoles

class AccessPolicySpec extends FunSuite:

  enum AppRole extends MarcelScope:
    case Owner, Member, Accountant

  enum Rogue extends MarcelScope:
    case `marcel:admin`

  private val owner = AppRole.Owner.permission
  private val member = AppRole.Member.permission
  private val accountant = AppRole.Accountant.permission
  private val admin = PermissionScope.MarcelAdmin

  private def authority(
      role: PermissionScope,
      canInvite: Boolean = false,
      assignableRoles: AdmissionRoles,
      management: ManagementReach = ManagementReach.Nobody
  ): PeopleAuthority =
    PeopleAuthority(role, PeopleGrants(canInvite, assignableRoles, management))

  private def policyOf(approval: ApprovalAuthority, authorities: PeopleAuthority*): AccessPolicy =
    AccessPolicy(EntryPolicy.InviteOnly, approval, authorities.toList)

  private val approvedByAccountant = ApprovalAuthority.DeclaredFor(NonEmptySet.one(accountant))
  private val ownerAuthority = authority(
    owner,
    canInvite = true,
    assignableRoles = admissionRoles(member),
    management = ManagementReach.WithinAssignableRoles
  )
  private val accountantAuthority = authority(
    accountant,
    assignableRoles = admissionRoles(accountant),
    management = ManagementReach.Everyone
  )
  private val explicitAdminAuthority =
    authority(admin, canInvite = true, assignableRoles = admissionRoles(member))

  private def assertAuthority(
      actual: ActorAuthority,
      people: PeopleGrants,
      canDecideApplications: Boolean
  ): Unit =
    assertEquals(actual.people, people)
    assertEquals(actual.canDecideApplications, canDecideApplications)

  private def outside(roles: PermissionScope*): NonEmptySet[PermissionScope] =
    NonEmptySet.fromSetUnsafe(SortedSet.from(roles))

  test("EntryPolicy names its mode and the roles uninvited admission grants"):
    assertEquals(EntryPolicy.InviteOnly.mode, EntryMode.InviteOnly)
    assertEquals(EntryPolicy.InviteOnly.admissionRoles, AdmissionRoles.none)
    assertEquals(EntryPolicy.OpenSignUp(admissionRoles(member)).mode, EntryMode.OpenSignUp)
    assertEquals(
      EntryPolicy.OpenSignUp(admissionRoles(member)).admissionRoles,
      admissionRoles(member)
    )
    assertEquals(EntryPolicy.ApprovalRequired(AdmissionRoles.none).mode, EntryMode.ApprovalRequired)
    assertEquals(
      EntryPolicy.ApprovalRequired(admissionRoles(owner)).admissionRoles,
      admissionRoles(owner)
    )

  test("AdmissionRoles accepts app roles and no roles"):
    assertEquals(AdmissionRoles.of(Set(owner, member)).map(_.values), Right(Set(owner, member)))
    assertEquals(AdmissionRoles.of(Set.empty), Right(AdmissionRoles.none))

  test("AdmissionRoles joins and reports the roles outside a budget"):
    assertEquals(admissionRoles(owner) ++ admissionRoles(member), admissionRoles(owner, member))
    assertEquals(
      admissionRoles(owner, member).outside(admissionRoles(member)),
      Some(outside(owner))
    )
    assertEquals(admissionRoles(member).outside(admissionRoles(member, owner)), None)

  test("AdmissionRoles of app scope cases holds their permissions"):
    assertEquals(AdmissionRoles(AppRole.Owner, AppRole.Member).values, Set(owner, member))
    assertEquals(AdmissionRoles(), AdmissionRoles.none)

  test("rolesOutside names every declared role the registry lacks"):
    val registry = summon[ScopeRegistry[OwnerAndMember]]
    val access = DeclaredAccess(
      AccessPolicy(
        EntryPolicy.ApprovalRequired(AdmissionRoles(AppRole.Member)),
        ApprovalAuthority.DeclaredFor(NonEmptySet.of(owner, admin)),
        List(ownerAuthority, accountantAuthority)
      ),
      builderRoles = Set(owner)
    )
    assertEquals(access.rolesOutside(registry), Set(accountant))
    assertEquals(access.copy(builderRoles = Set(admin)).rolesOutside(registry), Set(accountant))
    assertEquals(DeclaredAccess.inviteOnly.rolesOutside(ScopeRegistry.empty), Set.empty)

  test("rolesOutside refuses a framework scope as an admission role"):
    val access = DeclaredAccess.inviteOnly.copy(policy =
      DeclaredAccess.inviteOnly.policy
        .copy(entry = EntryPolicy.OpenSignUp(AdmissionRoles(Rogue.`marcel:admin`)))
    )
    assertEquals(access.rolesOutside(summon[ScopeRegistry[OwnerAndMember]]), Set(admin))

  test("approval declared for app scope cases is held by their permissions"):
    assertEquals(
      ApprovalAuthority.declaredFor(AppRole.Owner, AppRole.Accountant),
      ApprovalAuthority.DeclaredFor(NonEmptySet.of(owner, accountant))
    )
    assertEquals(
      ApprovalAuthority.declaredFor(AppRole.Owner),
      ApprovalAuthority.DeclaredFor(NonEmptySet.one(owner))
    )

  test("rolesOutside refuses a framework scope as an assignable role"):
    val assignsAdmin =
      authority(owner, canInvite = true, assignableRoles = AdmissionRoles(Rogue.`marcel:admin`))
    val access = DeclaredAccess.inviteOnly.copy(policy =
      DeclaredAccess.inviteOnly.policy.copy(authorities = List(assignsAdmin))
    )
    assertEquals(access.rolesOutside(summon[ScopeRegistry[OwnerAndMember]]), Set(admin))

  test("only open sign-up opens registration"):
    def withEntry(entry: EntryPolicy): DeclaredAccess =
      DeclaredAccess.inviteOnly.copy(policy = DeclaredAccess.inviteOnly.policy.copy(entry = entry))
    assertEquals(DeclaredAccess.inviteOnly.opensRegistration, false)
    assertEquals(withEntry(EntryPolicy.OpenSignUp(AdmissionRoles.none)).opensRegistration, true)
    assertEquals(
      withEntry(EntryPolicy.ApprovalRequired(AdmissionRoles.none)).opensRegistration,
      false
    )

  test("the first admin holds the builder roles and marcel:admin"):
    assertEquals(DeclaredAccess.inviteOnly.firstAdminScopes, Set(admin))
    assertEquals(
      DeclaredAccess.inviteOnly.copy(builderRoles = Set(owner)).firstAdminScopes,
      Set(owner, admin)
    )

  test("AdmissionRoles refuses marcel:admin and names it"):
    assertEquals(
      AdmissionRoles.of(Set(member, admin)),
      Left(ReservedAdmissionRoles(NonEmptySet.one(admin)))
    )

  test("an entry policy granting marcel:admin on admission does not decode"):
    val initialAdmin = Json.obj(
      "OpenSignUp" -> Json.obj("initialRoles" -> Json.arr(member.asJson, admin.asJson))
    )
    val approvedAdmin = Json.obj(
      "ApprovalRequired" -> Json.obj("approvedRoles" -> Json.arr(admin.asJson))
    )
    assert(initialAdmin.as[EntryPolicy].isLeft)
    assert(approvedAdmin.as[EntryPolicy].isLeft)
    assertEquals(
      Json
        .obj("OpenSignUp" -> Json.obj("initialRoles" -> Json.arr(member.asJson)))
        .as[EntryPolicy],
      Right(EntryPolicy.OpenSignUp(admissionRoles(member)))
    )

  test("AccessPolicy round-trips through its codec under both approval authorities"):
    List(ApprovalAuthority.Undeclared, approvedByAccountant).foreach { approval =>
      val policy = AccessPolicy(
        EntryPolicy.ApprovalRequired(admissionRoles(member)),
        approval,
        List(ownerAuthority)
      )
      assertEquals(decode[AccessPolicy](policy.asJson.noSpaces), Right(policy))
    }

  test("widest picks the broader management reach regardless of order"):
    import ManagementReach.*
    val widestOf = Map(
      (Nobody, Nobody) -> Nobody,
      (Nobody, WithinAssignableRoles) -> WithinAssignableRoles,
      (Nobody, Everyone) -> Everyone,
      (WithinAssignableRoles, WithinAssignableRoles) -> WithinAssignableRoles,
      (WithinAssignableRoles, Everyone) -> Everyone,
      (Everyone, Everyone) -> Everyone
    )
    widestOf.foreach { case ((left, right), expected) =>
      assertEquals(left.widest(right), expected, s"$left, $right")
      assertEquals(right.widest(left), expected, s"$right, $left")
    }

  test("an actor holding no declared role has no authority"):
    val policy = policyOf(approvedByAccountant, ownerAuthority)
    assertEquals(policy.authorityOf(Set(member)), ActorAuthority.none)

  test("an actor receives the authority declared for each role it holds"):
    assertAuthority(
      policyOf(approvedByAccountant, ownerAuthority).authorityOf(Set(owner)),
      ownerAuthority.grants,
      canDecideApplications = false
    )

  test("several roles join into their union and the widest reach"):
    assertAuthority(
      policyOf(approvedByAccountant, ownerAuthority, accountantAuthority)
        .authorityOf(Set(owner, accountant)),
      PeopleGrants(
        canInvite = true,
        assignableRoles = admissionRoles(member, accountant),
        management = ManagementReach.Everyone
      ),
      canDecideApplications = true
    )

  test("declared approval authority goes to every holder of a declared role"):
    val policy = policyOf(
      ApprovalAuthority.DeclaredFor(NonEmptySet.of(owner, accountant)),
      ownerAuthority
    )
    assertAuthority(
      policy.authorityOf(Set(owner)),
      ownerAuthority.grants,
      canDecideApplications = true
    )
    assertAuthority(
      policy.authorityOf(Set(accountant)),
      PeopleGrants.none,
      canDecideApplications = true
    )
    assertEquals(policy.authorityOf(Set(member)), ActorAuthority.none)

  test("with approval undeclared, marcel:admin decides applications and nothing more"):
    assertAuthority(
      policyOf(ApprovalAuthority.Undeclared).authorityOf(Set(admin)),
      PeopleGrants.none,
      canDecideApplications = true
    )

  test("invite-only access grants app roles nothing and leaves applications to marcel:admin"):
    val policy = DeclaredAccess.inviteOnly.policy
    assertEquals(policy.entry.admissionRoles, AdmissionRoles.none)
    assertEquals(policy.authorityOf(Set(owner, member)), ActorAuthority.none)
    assertAuthority(
      policy.authorityOf(Set(admin)),
      PeopleGrants.none,
      canDecideApplications = true
    )
    assertEquals(DeclaredAccess.inviteOnly.builderRoles, Set.empty[PermissionScope])

  test("with approval undeclared, app roles never decide applications"):
    assertAuthority(
      policyOf(ApprovalAuthority.Undeclared, ownerAuthority).authorityOf(Set(owner)),
      ownerAuthority.grants,
      canDecideApplications = false
    )

  test("declared approval authority leaves marcel:admin without the fallback"):
    assertEquals(
      policyOf(approvedByAccountant, ownerAuthority, accountantAuthority).authorityOf(Set(admin)),
      ActorAuthority.none
    )

  test("an explicit marcel:admin declaration is never widened"):
    assertAuthority(
      policyOf(approvedByAccountant, explicitAdminAuthority).authorityOf(Set(admin)),
      explicitAdminAuthority.grants,
      canDecideApplications = false
    )
    assertAuthority(
      policyOf(ApprovalAuthority.Undeclared, explicitAdminAuthority).authorityOf(Set(admin)),
      explicitAdminAuthority.grants,
      canDecideApplications = true
    )

  test("a policy that lets a role assign marcel:admin does not decode"):
    val grants = Json.obj(
      "canInvite" -> Json.True,
      "assignableRoles" -> Json.arr(member.asJson, admin.asJson),
      "management" -> ManagementReach.Nobody.asJson
    )
    assert(grants.as[PeopleGrants].isLeft)
    assert(
      grants.mapObject(_.add("assignableRoles", Json.arr(member.asJson))).as[PeopleGrants].isRight
    )

  test("authorizeInvitation allows roleless and assignable invitations"):
    val inviter = policyOf(approvedByAccountant, ownerAuthority).authorityOf(Set(owner))
    assertEquals(inviter.authorizeInvitation(AdmissionRoles.none), Right(()))
    assertEquals(inviter.authorizeInvitation(admissionRoles(member)), Right(()))

  test("authorizeInvitation refuses actors without invitation authority"):
    val approver =
      policyOf(approvedByAccountant, accountantAuthority).authorityOf(Set(accountant))
    assertEquals(
      approver.authorizeInvitation(AdmissionRoles.none),
      Left(AuthorityRefusal.CannotInvite)
    )

  test("authorizeInvitation names roles outside the assignable budget"):
    val inviter = policyOf(approvedByAccountant, ownerAuthority).authorityOf(Set(owner))
    assertEquals(
      inviter.authorizeInvitation(admissionRoles(member, owner, accountant)),
      Left(AuthorityRefusal.RolesOutsideAuthority(outside(owner, accountant)))
    )

  test("authorizeApplicationDecision follows the approval authority"):
    val policy = policyOf(approvedByAccountant, ownerAuthority, accountantAuthority)
    assertEquals(policy.authorityOf(Set(accountant)).authorizeApplicationDecision, Right(()))
    assertEquals(
      policy.authorityOf(Set(owner)).authorizeApplicationDecision,
      Left(AuthorityRefusal.CannotDecideApplications)
    )

  test("authorizeManagement refuses actors that manage nobody"):
    assertEquals(
      ActorAuthority.none.authorizeManagement(Set.empty, AdmissionRoles.none),
      Left(AuthorityRefusal.CannotManagePeople)
    )

  test("bounded management refuses targets holding roles outside the budget"):
    val manager = policyOf(approvedByAccountant, ownerAuthority).authorityOf(Set(owner))
    assertEquals(manager.authorizeManagement(Set(member), AdmissionRoles.none), Right(()))
    assertEquals(
      manager.authorizeManagement(Set(member, owner), AdmissionRoles.none),
      Left(AuthorityRefusal.TargetOutsideAuthority(outside(owner)))
    )

  test("bounded management refuses granting roles outside the budget"):
    val manager = policyOf(approvedByAccountant, ownerAuthority).authorityOf(Set(owner))
    assertEquals(
      manager.authorizeManagement(Set(member), admissionRoles(accountant)),
      Left(AuthorityRefusal.RolesOutsideAuthority(outside(accountant)))
    )

  test("broad management reaches any target but still grants only its budget"):
    val manager =
      policyOf(approvedByAccountant, accountantAuthority).authorityOf(Set(accountant))
    assertEquals(
      manager.authorizeManagement(Set(owner, admin), admissionRoles(accountant)),
      Right(())
    )
    assertEquals(
      manager.authorizeManagement(Set(owner), admissionRoles(owner)),
      Left(AuthorityRefusal.RolesOutsideAuthority(outside(owner)))
    )

  test("authorizeListing admits any inviter, decider or manager and nobody else"):
    val inviteOnly = authority(member, canInvite = true, assignableRoles = AdmissionRoles.none)
    val policy = policyOf(approvedByAccountant, inviteOnly, ownerAuthority)
    assertEquals(policy.authorityOf(Set(member)).authorizeListing, Right(()))
    assertEquals(policy.authorityOf(Set(owner)).authorizeListing, Right(()))
    assertEquals(policy.authorityOf(Set(accountant)).authorizeListing, Right(()))
    assertEquals(
      policyOf(approvedByAccountant, ownerAuthority).authorityOf(Set(member)).authorizeListing,
      Left(AuthorityRefusal.CannotViewPeople)
    )

  test("the invite-only declared policy admits nobody and leaves deciding to marcel:admin"):
    val closed = DeclaredAccess.inviteOnly.policy
    assertEquals(closed.entry, EntryPolicy.InviteOnly)
    assertEquals(closed.authorityOf(Set(owner, member)), ActorAuthority.none)
    val adminAuthority = closed.authorityOf(Set(admin))
    assertEquals(adminAuthority.people, PeopleGrants.none)
    assert(adminAuthority.canDecideApplications)

  test("each authority refusal renders its permission code and copy"):
    def rendered(refusal: AuthorityRefusal): (String, String, String) =
      val error = refusal.toOperationError
      val kind = error match
        case _: OperationError.Permission => "permission"
        case other => fail(s"unexpected $other")
      (OperationError.code(error), kind, OperationError.sourceText(error))
    assertEquals(
      List(
        rendered(AuthorityRefusal.CannotInvite),
        rendered(AuthorityRefusal.CannotDecideApplications),
        rendered(AuthorityRefusal.CannotManagePeople),
        rendered(AuthorityRefusal.CannotViewPeople),
        rendered(AuthorityRefusal.TargetOutsideAuthority(NonEmptySet.of(owner, member))),
        rendered(AuthorityRefusal.RolesOutsideAuthority(NonEmptySet.of(member, admin)))
      ),
      List(
        ("CANNOT_INVITE", "permission", "You can't invite people to this app."),
        (
          "CANNOT_DECIDE_APPLICATIONS",
          "permission",
          "You can't decide access requests in this app."
        ),
        ("CANNOT_MANAGE_PEOPLE", "permission", "You can't manage people in this app."),
        ("CANNOT_VIEW_PEOPLE", "permission", "You can't see the people in this app."),
        (
          "PERSON_OUTSIDE_AUTHORITY",
          "permission",
          "You can't manage someone with these roles: Member, Owner."
        ),
        (
          "ROLES_OUTSIDE_AUTHORITY",
          "permission",
          "You can't assign these roles: Member, marcel:admin."
        )
      )
    )
