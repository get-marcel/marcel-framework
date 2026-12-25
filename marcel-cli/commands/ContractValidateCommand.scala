package marcel.cli.commands

import marcel.cli.contract.load.*
import marcel.cli.i18n.*
import marcel.cli.inspection.rules.*
import marcel.cli.report.*
import marcel.cli.scaffold.*
import marcel.cli.workspace.*

/** `marcel contract validate`: checks the contract and related files; never compiles the app. */
object ContractValidateCommand:

  def run(workspace: WorkspaceLayout): ContractReport =
    // Neither reads the contract, so neither runs for an unreadable one.
    lazy val architectureIssues = DomainWriteRule.inspect(workspace)
    lazy val requirementIssues = StructuredRequirementsSource.diagnostics(workspace)
    ContractLoader.load(workspace) match
      case Left(rejected: ContractRejected.Unreadable) => rejected.report
      case Left(ContractRejected.Invalid(hash, issues)) =>
        ContractReport.validated(hash, issues.toList ++ architectureIssues ++ requirementIssues)
      case Right(loaded) =>
        val contractTestChecklistIssues =
          ContractTestChecklist.diagnostics(
            WorkspaceSourceSnapshot.read(workspace),
            loaded.contract
          )
        val translationIssues =
          ContractTranslationCheck.diagnostics(workspace, loaded.contract)
        ContractReport.validated(
          loaded.hash,
          loaded.warnings ++ architectureIssues ++ contractTestChecklistIssues ++ translationIssues ++
            requirementIssues
        )
