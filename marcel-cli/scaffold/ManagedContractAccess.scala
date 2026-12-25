package marcel.cli.scaffold

import marcel.policy.PermissionScope
import marcel.appaccess.{
  AdmissionRoles,
  ApprovalAuthority,
  DeclaredAccess,
  EntryPolicy,
  PeopleAuthority
}
import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*

object ManagedContractAccess:
  private[cli] val file: ScaffolderOwnedFile = new ScaffolderOwnedFile(
    SourceRoot.Shared.path("ContractAccess.scala"),
    FileChangeKind.ContractAccess,
    DriftCode.ContractAccessOutOfSync,
    "generated access policy is stale",
    renderBody,
    _ => List("ContractAccess"),
    RefreshTiming.AfterScaffold(render(DeclaredAccess.inviteOnly))
  )

  private[cli] def renderBody(contract: Contract): String =
    render(contract.document.accessPolicy.fold(DeclaredAccess.inviteOnly)(contract.declaredAccess))

  private def render(access: DeclaredAccess): String =
    val policy = access.policy
    s"""package app

import marcel.appaccess.*

/** The contract's accessPolicy; roles are AppAccess.AppScope cases. */
object ContractAccess:
  val declared: DeclaredAccess = DeclaredAccess(
    policy = AccessPolicy(
      entry = ${renderEntry(policy.entry)},
      approval = ${renderApproval(policy.approval)},
      authorities = ${renderAuthorities(policy.authorities)}
    ),
    builderRoles = ${renderPermissions(access.builderRoles)}
  )

given DeclaredAccess = ContractAccess.declared
"""

  private def renderEntry(entry: EntryPolicy): String = entry match
    case EntryPolicy.InviteOnly => "EntryPolicy.InviteOnly"
    case EntryPolicy.OpenSignUp(initialRoles) =>
      s"EntryPolicy.OpenSignUp(${renderAdmissionRoles(initialRoles)})"
    case EntryPolicy.ApprovalRequired(approvedRoles) =>
      s"EntryPolicy.ApprovalRequired(${renderAdmissionRoles(approvedRoles)})"

  private def renderAdmissionRoles(roles: AdmissionRoles): String =
    if roles.values.isEmpty then "AdmissionRoles.none"
    else s"AdmissionRoles(${sorted(roles.values).map(scopeCase).mkString(", ")})"

  private def renderApproval(approval: ApprovalAuthority): String = approval match
    case ApprovalAuthority.Undeclared => "ApprovalAuthority.Undeclared"
    case ApprovalAuthority.DeclaredFor(roles) =>
      s"ApprovalAuthority.declaredFor(${sorted(roles.toSortedSet).map(scopeCase).mkString(", ")})"

  private def renderAuthorities(authorities: List[PeopleAuthority]): String =
    if authorities.isEmpty then "Nil"
    else
      val rendered = authorities.map(authority => s"""        PeopleAuthority(
          ${permission(authority.role)},
          PeopleGrants(
            canInvite = ${authority.grants.canInvite},
            assignableRoles = ${renderAdmissionRoles(authority.grants.assignableRoles)},
            management = ManagementReach.${authority.grants.management}
          )
        )""")
      s"List(\n${rendered.mkString(",\n")}\n      )"

  private def renderPermissions(roles: Set[PermissionScope]): String =
    if roles.isEmpty then "Set.empty"
    else s"Set(${sorted(roles).map(permission).mkString(", ")})"

  private def sorted(roles: Iterable[PermissionScope]): List[PermissionScope] =
    roles.toList.sortBy(_.value)

  private def scopeCase(role: PermissionScope): String = s"AppAccess.AppScope.${role.value}"

  private def permission(role: PermissionScope): String = s"${scopeCase(role)}.permission"
