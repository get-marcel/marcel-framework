// Generated from .studio/app-contract.json by marcel app scaffold. Do not edit.
// format: off
package app

import marcel.appaccess.*

/** The contract's accessPolicy; roles are AppAccess.AppScope cases. */
object ContractAccess:
  val declared: DeclaredAccess = DeclaredAccess(
    policy = AccessPolicy(
      entry = EntryPolicy.OpenSignUp(AdmissionRoles.none),
      approval = ApprovalAuthority.Undeclared,
      authorities = Nil
    ),
    builderRoles = Set.empty
  )

given DeclaredAccess = ContractAccess.declared
