package marcel.cli.commands

import marcel.cli.contract.load.*
import marcel.cli.drift.*
import marcel.cli.report.*
import marcel.cli.scaffold.*
import marcel.cli.workspace.*

/** `marcel app scaffold`: writes managed files and pending stubs; not the gate. */
object AppScaffoldCommand:

  def run(workspace: WorkspaceLayout): ContractReport =
    ContractLoader.load(workspace).fold(_.report, scaffold(workspace, _))

  private def scaffold(workspace: WorkspaceLayout, loaded: LoadedContract): ContractReport =
    val contract = loaded.contract
    val managedChanges = ScaffolderOwnedFiles.prepareForCompile(workspace, contract) ++
      ManagedComments.refresh(workspace, contract)
    def failed(
        failure: ContractReport,
        changes: List[FileChange],
        issues: List[Diagnostic],
        pending: List[String]
    ): ContractReport =
      failure.amend(
        _.copy(
          contractHash = Some(loaded.hash),
          issues = loaded.warnings ++ issues ++ failure.issues,
          changes = changes,
          pending = pending
        )
      )
    AppConformance.inspect(workspace, SurfacedRuleSet.DomainWrites) match
      case Left(failure) => failed(failure, managedChanges, Nil, Nil)
      case Right(inspected) =>
        val scaffolded = SourceScaffolder.addMissing(workspace, contract, inspected.contract)
        val ownedRefresh = scaffolded match
          case _: ScaffoldOutcome.Scaffolded =>
            ScaffolderOwnedFiles.refreshAfterScaffold(workspace, contract)
          // ContractAccess names role cases; keep its stub until they exist.
          case _: ScaffoldOutcome.RolesRefused => Nil
        val changes = (managedChanges ++ scaffolded.changes ++ ownedRefresh ++
          ManagedComments.refresh(workspace, contract)).distinct
        val reinspected =
          if changes.isEmpty then Right(inspected)
          else AppConformance.inspect(workspace, SurfacedRuleSet.DomainWrites)
        val sources = WorkspaceSourceSnapshot.read(workspace)
        reinspected match
          case Left(failure) =>
            failed(failure, changes, scaffolded.issues, SourceScaffolder.pending(sources))
          case Right(generated) =>
            val findings = AppConformance.compare(sources, contract, generated)
            ContractReport.from(
              Some(loaded.hash),
              loaded.warnings ++ scaffolded.issues ++ findings.contract ++ findings.rules,
              changes,
              SourceScaffolder.pending(sources)
            )
