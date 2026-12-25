package marcel.cli.inspection.readers

import marcel.appaccess.ManagementReach
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.compile.Platform
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import marcel.cli.scaffold.*
import munit.FunSuite

import scala.concurrent.duration.*

class AccessDeclarationReaderSpec extends FunSuite:
  override val munitTimeout: Duration = 5.minutes

  // Mirrors the framework members the generated file names.
  private val frameworkStub =
    """package marcel

package policy {
final case class PermissionScope private[marcel] (value: String)

trait MarcelScope extends Product:
  final def permission: PermissionScope = PermissionScope(productPrefix)
}

package boot {
trait MarcelApp(using access: marcel.appaccess.DeclaredAccess)
}
"""

  private val appAccessStub =
    """package marcel.appaccess

import marcel.policy.{MarcelScope, PermissionScope}

final case class AdmissionRoles private (values: Set[PermissionScope])

object AdmissionRoles:
  val none: AdmissionRoles = new AdmissionRoles(Set.empty)
  def apply(roles: MarcelScope*): AdmissionRoles = new AdmissionRoles(roles.map(_.permission).toSet)

enum EntryPolicy:
  case InviteOnly
  case OpenSignUp(initialRoles: AdmissionRoles)
  case ApprovalRequired(approvedRoles: AdmissionRoles)

enum ApprovalAuthority:
  case Undeclared
  case DeclaredFor(roles: Set[PermissionScope])

object ApprovalAuthority:
  def declaredFor(role: MarcelScope, roles: MarcelScope*): ApprovalAuthority =
    DeclaredFor((role +: roles).map(_.permission).toSet)

enum ManagementReach:
  case Nobody, WithinAssignableRoles, Everyone

final case class PeopleGrants(
    canInvite: Boolean,
    assignableRoles: AdmissionRoles,
    management: ManagementReach
)

final case class PeopleAuthority(role: PermissionScope, grants: PeopleGrants)

final case class AccessPolicy(
    entry: EntryPolicy,
    approval: ApprovalAuthority,
    authorities: List[PeopleAuthority]
)

final case class DeclaredAccess(policy: AccessPolicy, builderRoles: Set[PermissionScope])
"""

  private val scopesSource =
    """package app

object AppAccess:
  enum AppScope extends marcel.policy.MarcelScope:
    case Manager, Member, FrontDesk
"""

  private val appMainSource =
    """package app

object AppMain extends marcel.boot.MarcelApp
"""

  private val roles = List(
    Role("manager", "Manager", "manager", "Runs the team."),
    Role("member", "Member", "member", "Works in the team."),
    Role("front-desk", "Front desk", "front-desk", "Greets clients.")
  )

  private val policy = AccessPolicyDeclaration(
    EntryPolicyDeclaration.ApprovalRequired(List("member", "front-desk"), List("manager")),
    List(
      PeopleAuthorityDeclaration(
        "manager",
        canInvite = true,
        List("member"),
        ManagementReach.WithinAssignableRoles
      ),
      PeopleAuthorityDeclaration("front-desk", canInvite = false, Nil, ManagementReach.Everyone)
    ),
    builderRoles = List("manager", "front-desk")
  )

  private val contract = ContractFixtures.loadedContract(
    ContractFixtures.initializedDocument.copy(
      model = ContractModel(roles = roles),
      accessPolicy = Some(policy)
    )
  )

  private def generated(of: Contract): String =
    ScaffolderOwnedFile.content(ManagedContractAccess.renderBody(of))

  private def accessOf(
      accessSource: String,
      mainSource: String = appMainSource,
      framework: String = frameworkStub,
      extraFiles: List[(String, String)] = Nil
  ): List[ActualAccessDeclaration] =
    AppWorkspace.inspectedJvm("marcel-access-declaration")(
      List(
        "shared/MarcelStub.scala" -> framework,
        "shared/AppAccessStub.scala" -> appAccessStub,
        "shared/Access.scala" -> scopesSource,
        "shared/ContractAccess.scala" -> accessSource,
        "jvm/AppMain.scala" -> mainSource
      ) ++ extraFiles*
    )((_, inspected) => inspected.contract.access)

  test("the access the scaffolder generates reads back as the contract resolves it") {
    assertEquals(
      accessOf(generated(contract)),
      List(
        ActualAccessDeclaration.Read(
          contract.declaredAccess(policy),
          SourceLocation("shared/ContractAccess.scala", 9)
        )
      )
    )
  }

  test("a given whose value the reader cannot follow is unreadable where it is declared") {
    val computed =
      """package app

import marcel.appaccess.*

def accessFor(open: Boolean): DeclaredAccess =
  DeclaredAccess(
    AccessPolicy(
      if open then EntryPolicy.OpenSignUp(AdmissionRoles.none) else EntryPolicy.InviteOnly,
      ApprovalAuthority.Undeclared,
      Nil
    ),
    Set.empty
  )

given DeclaredAccess = accessFor(open = true)
"""
    accessOf(computed) match
      case List(ActualAccessDeclaration.Unreadable(reason, source)) =>
        assertEquals(reason, UnreadableAccess.NotDeclaredAccess)
        assertEquals(source.file, "shared/ContractAccess.scala")
      case other => fail(s"expected an unreadable access, got $other")
  }

  test("an AppMain whose MarcelApp comes through a parent is unreadable, not absent") {
    val differing = generated(ContractFixtures.emptyContract)
    val viaParent = List(
      "jvm/AppBase.scala" ->
        """package app

abstract class AppBase(using marcel.appaccess.DeclaredAccess) extends marcel.boot.MarcelApp
"""
    )
    val main =
      """package app

object AppMain extends AppBase
"""
    assertEquals(
      accessOf(differing, mainSource = main, extraFiles = viaParent),
      List(
        ActualAccessDeclaration.Unreadable(
          UnreadableAccess.AppMainConstructorNotFound,
          SourceLocation("jvm/AppMain.scala", 3)
        )
      )
    )
  }

  test("a MarcelApp without the access parameter is an inspector fault, not prose") {
    val renamedParameter = frameworkStub.replace("using access:", "using grant:")
    val root = AppWorkspace.fixture("marcel-access-declaration-fault", Platform.Jvm)(
      "shared/MarcelStub.scala" -> renamedParameter,
      "shared/AppAccessStub.scala" -> appAccessStub,
      "shared/Access.scala" -> scopesSource,
      "shared/ContractAccess.scala" -> generated(contract),
      "jvm/AppMain.scala" -> appMainSource
    )
    AppInspection.inspectJvmPlatform(root) match
      case Left(InspectionFailure.UndecodableCalls(_, _, faults)) =>
        assertEquals(
          faults.toList.map(_.error.parameter),
          List(FrameworkTypes.MarcelAppAccess)
        )
      case other => fail(s"expected undecodable calls, got $other")
  }
