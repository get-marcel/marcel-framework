package marcel.cli.i18n

import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.Locale

/** Translation check: missing entries error, pending and orphans warn. */
object ContractTranslationCheck:

  /** Nothing until a translation exists, so a new app passes validation. */
  def diagnostics(
      workspace: WorkspaceLayout,
      contract: Contract,
      locale: Locale = Locale.PtBr
  ): List[Diagnostic] =
    val contractEntries = TranslatableContractText.entries(contract)
    ContractTranslationAnalysis.read(workspace, contractEntries, locale) match
      case ContractTranslationStatus.Absent => Nil
      case ContractTranslationStatus.Invalid(problems) => problems.toList
      case ContractTranslationStatus.Nonconforming(_, coverage, problems) =>
        problems.toList ++ coverageDiagnostics(workspace, locale, coverage)
      case ContractTranslationStatus.Loaded(_, coverage) =>
        coverageDiagnostics(workspace, locale, coverage)

  /** Every untranslated entry, also when no translation exists yet. */
  def coverageIssues(
      workspace: WorkspaceLayout,
      contractEntries: List[ContractEntry],
      locale: Locale
  ): List[Diagnostic] =
    val path = workspace.appContractTranslationFileForRead(locale)
    val status = ContractTranslationAnalysis.read(workspace, contractEntries, locale)
    status.fileProblems ++ (status match
      case ContractTranslationStatus.Absent =>
        contractEntries
          .filter(_.isRequired)
          .map(entry => ContractTranslationAnalysis.translationUnstarted(path, entry.path))
      case ContractTranslationStatus.Invalid(_) => Nil
      case ContractTranslationStatus.Nonconforming(_, coverage, _) =>
        ContractTranslationAnalysis.requiredKeyDiagnostics(path, coverage)
      case ContractTranslationStatus.Loaded(_, coverage) =>
        ContractTranslationAnalysis.requiredKeyDiagnostics(path, coverage))

  private def coverageDiagnostics(
      workspace: WorkspaceLayout,
      locale: Locale,
      coverage: ContractTranslationCoverage
  ): List[Diagnostic] =
    if !coverage.hasTranslatedEntry then Nil
    else
      val relativePath = workspace.appContractTranslationFileForRead(locale)
      ContractTranslationAnalysis.requiredKeyDiagnostics(relativePath, coverage) ++
        coverage.orphanedKeys.map(ContractTranslationAnalysis.translationOrphan(relativePath, _))
