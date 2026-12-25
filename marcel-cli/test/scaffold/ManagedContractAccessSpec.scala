package marcel.cli.scaffold

import marcel.appaccess.ManagementReach
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import munit.FunSuite

import java.nio.file.{Files, Path}

final class ManagedContractAccessSpec extends FunSuite:
  import ContractFixtures.*

  test("an uninitialized contract renders invite-only access with no roles"):
    assertEquals(
      ManagedContractAccess.renderBody(emptyContract),
      """package app

import marcel.appaccess.*

/** The contract's accessPolicy; roles are AppAccess.AppScope cases. */
object ContractAccess:
  val declared: DeclaredAccess = DeclaredAccess(
    policy = AccessPolicy(
      entry = EntryPolicy.InviteOnly,
      approval = ApprovalAuthority.Undeclared,
      authorities = Nil
    ),
    builderRoles = Set.empty
  )

given DeclaredAccess = ContractAccess.declared
"""
    )

  test("the skeleton's access file is the invite-only rendering") {
    assertEquals(
      Files.readString(Path.of("framework/.skeleton/shared/ContractAccess.scala")),
      ScaffolderOwnedFile.content(ManagedContractAccess.renderBody(emptyContract))
    )
  }

  test("a declared policy renders each role as its AppScope case, sorted"):
    val roles = List(
      Role("manager", "Manager", "manager", "Runs the team."),
      Role("member", "Member", "member", "Works in the team."),
      Role("front-desk", "Front desk", "front-desk", "Greets clients.")
    )
    val policy = AccessPolicyDeclaration(
      EntryPolicyDeclaration.ApprovalRequired(List("member", "front-desk"), List("manager")),
      List(
        PeopleAuthorityDeclaration(
          "manager",
          canInvite = true,
          List("member", "front-desk"),
          ManagementReach.WithinAssignableRoles
        ),
        PeopleAuthorityDeclaration("front-desk", canInvite = true, Nil, ManagementReach.Nobody)
      ),
      builderRoles = List("manager")
    )
    val contract = loadedContract(
      initializedDocument.copy(
        model = ContractModel(roles = roles),
        accessPolicy = Some(policy)
      )
    )
    assertEquals(
      ManagedContractAccess.renderBody(contract),
      """package app

import marcel.appaccess.*

/** The contract's accessPolicy; roles are AppAccess.AppScope cases. */
object ContractAccess:
  val declared: DeclaredAccess = DeclaredAccess(
    policy = AccessPolicy(
      entry = EntryPolicy.ApprovalRequired(AdmissionRoles(AppAccess.AppScope.FrontDesk, AppAccess.AppScope.Member)),
      approval = ApprovalAuthority.declaredFor(AppAccess.AppScope.Manager),
      authorities = List(
        PeopleAuthority(
          AppAccess.AppScope.Manager.permission,
          PeopleGrants(
            canInvite = true,
            assignableRoles = AdmissionRoles(AppAccess.AppScope.FrontDesk, AppAccess.AppScope.Member),
            management = ManagementReach.WithinAssignableRoles
          )
        ),
        PeopleAuthority(
          AppAccess.AppScope.FrontDesk.permission,
          PeopleGrants(
            canInvite = true,
            assignableRoles = AdmissionRoles.none,
            management = ManagementReach.Nobody
          )
        )
      )
    ),
    builderRoles = Set(AppAccess.AppScope.Manager.permission)
  )

given DeclaredAccess = ContractAccess.declared
"""
    )

  test("open sign-up renders the roles it grants"):
    val contract = loadedContract(
      initializedDocument.copy(
        model = ContractModel(roles = List(Role("member", "Member", "member", "Joins."))),
        accessPolicy =
          Some(inviteOnlyPolicy.copy(entry = EntryPolicyDeclaration.OpenSignUp(List("member"))))
      )
    )
    val rendered = ManagedContractAccess.renderBody(contract)
    assert(
      rendered.contains(
        "entry = EntryPolicy.OpenSignUp(AdmissionRoles(AppAccess.AppScope.Member)),"
      ),
      rendered
    )
    assert(rendered.contains("approval = ApprovalAuthority.Undeclared,"), rendered)
