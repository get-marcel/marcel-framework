package marcel.cli.i18n

import marcel.cli.contract.load.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.{AppCopy, Locale}

/** `check` is read-only; `sync` reports the files after writing. */
enum I18nMode:
  case Check, Sync

object I18nEngine:
  private val ContractLocale = Locale.PtBr

  /** The app's own texts, in the languages `copy` declares. */
  def runApp(workspace: WorkspaceLayout, mode: I18nMode, copy: AppCopy): ContractReport =
    val changes = mode match
      case I18nMode.Check => Nil
      case I18nMode.Sync => AppCatalogs.sync(workspace, copy)
    ContractReport.from(None, AppCatalogs.check(workspace, copy), changes)

  /** The contract's text, which a platform shows and the app never reads. */
  def runContract(workspace: WorkspaceLayout, mode: I18nMode): ContractReport =
    ContractLoader.load(workspace) match
      case Left(rejected) => rejected.report
      case Right(loaded) =>
        val contractEntries = TranslatableContractText.entries(loaded.contract)
        val (syncIssues, changes) = mode match
          case I18nMode.Check => Nil -> Nil
          case I18nMode.Sync =>
            ContractTranslationSync.run(workspace, contractEntries, ContractLocale)
        val issues =
          ContractTranslationCheck.coverageIssues(workspace, contractEntries, ContractLocale)
        ContractReport.from(Some(loaded.hash), issues ++ syncIssues, changes)
