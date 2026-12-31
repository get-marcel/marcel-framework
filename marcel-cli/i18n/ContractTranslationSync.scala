package marcel.cli.i18n

import marcel.cli.contract.model.NonBlankText
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.Locale

/** Reconciles a contract's translation file with the contract. */
object ContractTranslationSync:

  /** Leaves the file as it is when it does not decode, or when two entries claim one path, which it
    * reports.
    */
  def run(
      workspace: WorkspaceLayout,
      contractEntries: List[ContractEntry],
      locale: Locale
  ): (List[Diagnostic], List[FileChange]) =
    val path = WorkspaceLayout.appContractTranslationFile(locale)
    val repeated = contractEntries.map(_.path).diff(contractEntries.map(_.path).distinct).distinct
    if repeated.nonEmpty then List(duplicatePaths(path, repeated)) -> Nil
    else
      ContractTranslationAnalysis.read(workspace, contractEntries, locale) match
        case ContractTranslationStatus.Invalid(_) => Nil -> Nil
        case existing =>
          val translation = reconciled(contractEntries, existing.loadedTranslation, locale)
          val content = ContractTranslation.encode(translation)
          Nil -> TranslationFiles.writeIfChanged(workspace, path, content).toList

  private[i18n] def reconciled(
      contractEntries: List[ContractEntry],
      existing: Option[ContractTranslation],
      locale: Locale
  ): ContractTranslation =
    val translated = existing.fold(Map.empty[String, Option[String]])(_.byPath)
    val sourceTexts = existing.fold(Map.empty[String, String])(_.sourceTexts)
    ContractTranslation(
      locale,
      contractEntries.map { entry =>
        val path = entry.path.render
        entry.path -> translated
          .getOrElse(path, None)
          .filterNot(NonBlankText.isBlank)
          .filter(_ => sourceTexts.get(path).contains(entry.english))
      },
      contractEntries.map(entry => entry.path.render -> entry.english).toMap
    )

  private def duplicatePaths(path: String, repeated: List[ContractKey]): Diagnostic =
    Diagnostic(
      I18nCode.I18nDuplicateKey,
      path,
      s"${repeated.size} contract path(s) are claimed by more than one entry, and the file is " +
        s"left unwritten: ${repeated.map(_.render).sorted.take(10).mkString(", ")}"
    )
