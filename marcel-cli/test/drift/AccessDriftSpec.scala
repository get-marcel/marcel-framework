package marcel.cli.drift

import marcel.appaccess.{DeclaredAccess, ManagementReach}
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

final class AccessDriftSpec extends FunSuite:

  private val source = SourceLocation("shared/ContractAccess.scala", 9)

  private val policy = AccessPolicyDeclaration(
    EntryPolicyDeclaration.OpenSignUp(List("member")),
    List(
      PeopleAuthorityDeclaration(
        "manager",
        canInvite = true,
        List("member"),
        ManagementReach.WithinAssignableRoles
      )
    ),
    builderRoles = List("manager")
  )

  private val contract = ContractFixtures.loadedContract(
    ContractFixtures.initializedDocument.copy(
      model = ContractModel(roles =
        List(
          Role("manager", "Manager", "manager", "Runs the team."),
          Role("member", "Member", "member", "Works in the team.")
        )
      ),
      accessPolicy = Some(policy)
    )
  )

  private def snapshotOf(access: ActualAccessDeclaration): AppContractSnapshot =
    AppContractSnapshot(access = List(access))

  private def codes(contract: Contract, snapshot: AppContractSnapshot): List[DiagnosticCode] =
    AccessDrift.diagnostics(contract, snapshot).map(_.code)

  test("access equal to the contract's resolved policy is silent") {
    val matching = ActualAccessDeclaration.Read(contract.declaredAccess(policy), source)
    assertEquals(codes(contract, snapshotOf(matching)), Nil)
  }

  test("access that differs from the contract's policy is a mismatch at its source") {
    val differing = ActualAccessDeclaration.Read(DeclaredAccess.inviteOnly, source)
    val findings = AccessDrift.diagnostics(contract, snapshotOf(differing))
    assertEquals(findings.map(_.code), List(DriftCode.AccessPolicyMismatch))
    assertEquals(findings.flatMap(_.source), List(source))
  }

  test("a contract without an accessPolicy expects invite-only access with no builder roles") {
    val inviteOnly = ActualAccessDeclaration.Read(DeclaredAccess.inviteOnly, source)
    assertEquals(codes(ContractFixtures.emptyContract, snapshotOf(inviteOnly)), Nil)
    val declared = ActualAccessDeclaration.Read(contract.declaredAccess(policy), source)
    assertEquals(
      codes(ContractFixtures.emptyContract, snapshotOf(declared)),
      List(DriftCode.AccessPolicyMismatch)
    )
  }

  test("unreadable access reports its cause for the operator, not the app's policy") {
    val unreadable =
      ActualAccessDeclaration.Unreadable(UnreadableAccess.AppMainConstructorNotFound, source)
    val findings = AccessDrift.diagnostics(contract, snapshotOf(unreadable))
    assertEquals(findings.map(_.code), List(DriftCode.UninspectableAccessPolicy))
    assertEquals(
      findings.map(_.message),
      List(
        "the access AppMain is given cannot be read: " +
          "AppMain's MarcelApp constructor call is not written there"
      )
    )
  }

  test("an app with no AppMain access declaration has nothing to compare") {
    assertEquals(codes(contract, AppContractSnapshot()), Nil)
  }
