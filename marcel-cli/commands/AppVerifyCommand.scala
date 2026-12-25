package marcel.cli.commands

import marcel.cli.contract.load.*
import marcel.cli.drift.*
import marcel.cli.report.*
import marcel.cli.scaffold.*
import marcel.cli.workspace.*

/** `marcel app verify`: the read-only publish gate. */
object AppVerifyCommand:

  def run(workspace: WorkspaceLayout): ContractReport =
    // These checks run even when the app does not compile.
    ContractLoader
      .load(workspace)
      .fold(_.report, verify(workspace, _))
      .withIssues(
        AdversarialSuiteCheck.inspect(workspace) ++
          ReservedFrameworkResourceCheck.inspect(workspace) ++
          ProductionCapabilityBoundaryCheck.inspect(workspace)
      )

  private def verify(workspace: WorkspaceLayout, loaded: LoadedContract): ContractReport =
    val contract = loaded.contract
    val staleIssues = ScaffolderOwnedFiles.staleDiagnostics(workspace, contract) ++
      ManagedComments.staleDiagnostics(workspace, contract)
    AppConformance.inspect(workspace, SurfacedRuleSet.PublishGate) match
      case Left(failure) =>
        failure.amend(
          _.copy(
            contractHash = Some(loaded.hash),
            issues = loaded.warnings ++ staleIssues ++ failure.issues
          )
        )
      case Right(inspected) =>
        val sources = WorkspaceSourceSnapshot.read(workspace)
        val findings = AppConformance.compare(sources, contract, inspected)
        val completenessIssues = CompletenessCheck.inspect(contract, inspected.contract, sources)
        ContractReport.from(
          Some(loaded.hash),
          loaded.warnings ++ findings.contract ++ staleIssues ++ findings.rules ++
            completenessIssues,
          pending = SourceScaffolder.pending(sources)
        )
