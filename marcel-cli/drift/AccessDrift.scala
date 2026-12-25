package marcel.cli.drift

import marcel.appaccess.DeclaredAccess
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.inventory.ActualAccessDeclaration.declaredAccessCodec
import marcel.cli.report.*

/** The access `AppMain` is given, held to the contract's `accessPolicy`. */
private[cli] object AccessDrift:

  def diagnostics(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    val expected =
      contract.document.accessPolicy.fold(DeclaredAccess.inviteOnly)(contract.declaredAccess)
    actual.access.flatMap {
      case ActualAccessDeclaration.Read(access, _) if access == expected => Nil
      case ActualAccessDeclaration.Read(access, source) =>
        List(
          DriftDiagnostic.mismatch(
            DriftCode.AccessPolicyMismatch,
            "accessPolicy",
            "AppMain is given access that differs from the contract's accessPolicy",
            Divergence.of(expected = expected, actual = access),
            source,
            hint = Some(generatedAccessHint)
          )
        )
      case ActualAccessDeclaration.Unreadable(reason, source) =>
        List(
          Diagnostic(
            DriftCode.UninspectableAccessPolicy,
            "accessPolicy",
            s"the access AppMain is given cannot be read: ${reason.operatorDescription}",
            hint = Some(generatedAccessHint),
            source = Some(source)
          )
        )
    }

  private val generatedAccessHint =
    "AppMain takes its access from the given in shared/ContractAccess.scala. Run marcel app " +
      "scaffold to refresh it."
