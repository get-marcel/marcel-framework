package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.appaccess.ManagementReach
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

final class AccessPolicyValidationSpec extends FunSuite:
  import ContractFixtures.*
  import EntryPolicyDeclaration.*

  private val member = Role("member", "Member", "member", "Uses the app.")
  private val manager = Role("manager", "Manager", "manager", "Manages the members.")
  private val withRoles =
    initializedDocument.copy(model = ContractModel(roles = List(member, manager)))

  private def withPolicy(
      entry: EntryPolicyDeclaration = InviteOnly,
      authorities: List[PeopleAuthorityDeclaration] = Nil
  ): ContractDocument =
    withRoles.copy(accessPolicy =
      Some(AccessPolicyDeclaration(entry, authorities, builderRoles = List("manager")))
    )

  private val managerInvitesMembers =
    PeopleAuthorityDeclaration(
      "manager",
      canInvite = true,
      List("member"),
      ManagementReach.Everyone
    )

  test("an initialized contract without an access policy reports it missing") {
    assertEquals(
      findingsOf(withRoles.copy(accessPolicy = None)),
      List(ContractCode.AccessPolicyRequired -> "accessPolicy")
    )
  }

  test("every entry mode is expressible, approval with or without approver roles") {
    val entries = List(
      InviteOnly,
      OpenSignUp(Nil),
      OpenSignUp(List("member")),
      ApprovalRequired(List("member"), List("manager")),
      ApprovalRequired(Nil, Nil)
    )
    entries.foreach(entry => assertEquals(findingsOf(withPolicy(entry)), Nil, entry))
  }

  test("a role may invite people without being able to assign any role") {
    val rolelessInviter =
      PeopleAuthorityDeclaration("member", canInvite = true, Nil, ManagementReach.Nobody)
    assertEquals(
      findingsOf(withPolicy(authorities = List(managerInvitesMembers, rolelessInviter))),
      Nil
    )
  }

  test("an authority that neither invites nor manages people grants nothing") {
    val idle = PeopleAuthorityDeclaration(
      "member",
      canInvite = false,
      List("member"),
      ManagementReach.Nobody
    )
    assertEquals(
      findingsOf(withPolicy(authorities = List(managerInvitesMembers, idle))),
      List(ContractCode.IneffectivePeopleAuthority -> "accessPolicy.authorities[1]")
    )
  }

  test("managing within assignable roles with none to assign grants nothing") {
    val emptyBudget = PeopleAuthorityDeclaration(
      "member",
      canInvite = false,
      Nil,
      ManagementReach.WithinAssignableRoles
    )
    assertEquals(
      findingsOf(withPolicy(authorities = List(managerInvitesMembers, emptyBudget))),
      List(ContractCode.IneffectivePeopleAuthority -> "accessPolicy.authorities[1]")
    )
  }

  test("an authority is effective when it invites or can manage someone") {
    def authority(
        canInvite: Boolean,
        assignableRoles: List[String],
        management: ManagementReach
    ) = PeopleAuthorityDeclaration("member", canInvite, assignableRoles, management)
    assert(authority(true, Nil, ManagementReach.Nobody).isEffective)
    assert(authority(false, Nil, ManagementReach.Everyone).isEffective)
    assert(authority(false, List("member"), ManagementReach.WithinAssignableRoles).isEffective)
    assert(!authority(false, Nil, ManagementReach.WithinAssignableRoles).isEffective)
    assert(!authority(false, List("member"), ManagementReach.Nobody).isEffective)
  }

  test("a role's people authority is declared once") {
    val again = managerInvitesMembers.copy(management = ManagementReach.Nobody)
    assertEquals(
      findingsOf(withPolicy(authorities = List(managerInvitesMembers, again))),
      List(ContractCode.DuplicateAuthorityRole -> "accessPolicy.authorities[1].role")
    )
  }

  private val familyRule = Rule(
    "family-access",
    "Family members only",
    Some("Only people listed as family members reach the finances."),
    Nil,
    RuleSeverity.Blocking,
    NonEmptyList.one(Enforcement.AccessRule("family-access", "NOT_FAMILY"))
  )

  private def gateFindings(
      accesses: List[Access],
      visibilities: List[Visibility] = Nil
  ): List[(DiagnosticCode, String)] =
    val cases = accesses.zipWithIndex.map((access, index) =>
      UseCase.Command(
        s"act-$index",
        s"Act $index",
        s"Act${index}Command",
        effects = NonEmptyList.one(Effect.EmitEvent("Acted")),
        access = access
      )
    )
    val entities = visibilities.zipWithIndex.map((visibility, index) =>
      Entity(s"ledger-$index", "Ledger", s"Ledger$index", "A ledger.", visibility = visibility)
    )
    val document = withPolicy().copy(
      model = withRoles.model.copy(entities = entities),
      domains = List(Domain("finances", None, None, cases, List(familyRule), Nil))
    )
    AccessPolicyValidation.diagnostics(document).map(issue => issue.code -> issue.path)

  private val gate = List(ContractCode.SecondAdmissionGate -> "domains[0].rules[0]")
  private val family = Access.Custom("family-access")

  test("one custom rule on every signed-in operation reads as a second entry gate") {
    assertEquals(gateFindings(List(family, family, Access.Public)), gate)
  }

  test("one custom rule on every visible entity reads as a second entry gate") {
    val familyRows = Visibility.Custom("family-access")
    assertEquals(gateFindings(Nil, List(familyRows, familyRows, Visibility.Hidden)), gate)
  }

  test("a custom rule on some signed-in operations is a workflow rule, not a gate") {
    assertEquals(gateFindings(List(family, Access.Authenticated)), Nil)
    assertEquals(gateFindings(List(family)), Nil)
    assertEquals(gateFindings(List(Access.Authenticated, Access.Authenticated)), Nil)
  }
