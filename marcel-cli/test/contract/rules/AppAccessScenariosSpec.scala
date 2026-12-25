package marcel.cli.contract.rules

import marcel.appaccess.ManagementReach
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import munit.FunSuite

/** The access policies Studio plans from a prompt, each as the contract it proposes. */
final class AppAccessScenariosSpec extends FunSuite:
  import ContractFixtures.*
  import EntryPolicyDeclaration.*

  private def role(id: String) = Role(id, id.capitalize, id, s"The $id of the app.")

  private def contractWith(
      roles: List[Role],
      policy: AccessPolicyDeclaration,
      decisions: List[ContractDecision] = Nil
  ): ContractDocument =
    initializedDocument.copy(
      model = ContractModel(roles = roles),
      accessPolicy = Some(policy),
      decisions = decisions
    )

  private def builderManagement(document: ContractDocument): ManagementReach =
    val access = loadedContract(document).declaredAccess(document.accessPolicy.get)
    access.policy.authorityOf(access.builderRoles).people.management

  private val partner = role("partner")
  private val member = role("member")
  private val manager = role("manager")
  private val student = role("student")
  private val teacher = role("teacher")

  test("a private couple's app is invite-only and its builder invites the partner") {
    val policy = AccessPolicyDeclaration(
      InviteOnly,
      List(PeopleAuthorityDeclaration("partner", true, List("partner"), ManagementReach.Everyone)),
      builderRoles = List("partner")
    )
    val document = contractWith(List(partner), policy)
    assertEquals(findingsOf(document), Nil)
    assertEquals(builderManagement(document), ManagementReach.Everyone)
  }

  test("an open community grants its initial role to whoever signs up, its builder manages") {
    val policy = AccessPolicyDeclaration(
      OpenSignUp(List("member")),
      List(PeopleAuthorityDeclaration("manager", false, Nil, ManagementReach.Everyone)),
      List("manager")
    )
    val document = contractWith(List(member, manager), policy)
    assertEquals(findingsOf(document), Nil)
    assertEquals(builderManagement(document), ManagementReach.Everyone)
  }

  test("an approval-required club names who approves and what approval grants") {
    val policy = AccessPolicyDeclaration(
      ApprovalRequired(List("member"), List("manager")),
      List(PeopleAuthorityDeclaration("manager", true, List("member"), ManagementReach.Everyone)),
      List("manager")
    )
    val document = contractWith(List(member, manager), policy)
    assertEquals(findingsOf(document), Nil)
    assertEquals(builderManagement(document), ManagementReach.Everyone)
  }

  test("ordinary users need no role at all") {
    val policy = AccessPolicyDeclaration(OpenSignUp(Nil), Nil, Nil)
    assertEquals(findingsOf(contractWith(Nil, policy)), Nil)
  }

  test("approval with no approver role leaves decisions to marcel:admin holders") {
    val policy = AccessPolicyDeclaration(ApprovalRequired(Nil, Nil), Nil, Nil)
    assertEquals(findingsOf(contractWith(Nil, policy)), Nil)
  }

  test("mutually exclusive roles give the builder the inviting role and record why") {
    val resolution = ContractDecision.Resolution(
      "builder-takes-teacher",
      Nil,
      NonBlankText.unsafe("Which role does the builder hold, a student or a teacher?"),
      NonBlankText.unsafe("The teacher, because only a teacher can invite people.")
    )
    val policy = AccessPolicyDeclaration(
      InviteOnly,
      List(PeopleAuthorityDeclaration("teacher", true, List("student"), ManagementReach.Everyone)),
      builderRoles = List("teacher")
    )
    assertEquals(findingsOf(contractWith(List(student, teacher), policy, List(resolution))), Nil)
  }
