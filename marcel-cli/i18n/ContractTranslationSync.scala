package marcel.cli.i18n

import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.Locale

object ContractTranslationSync:

  /** Never replaces a file that does not decode. Reports two entries on one path, and then writes
    * nothing.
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
    val values = existing.fold(Map.empty[String, Option[String]])(_.byPath)
    val sourceTexts = existing.fold(Map.empty[String, String])(_.sourceTexts)
    ContractTranslation(
      locale,
      contractEntries.map { entry =>
        val path = entry.path.render
        val value = values.get(path)
        val status = ContractTranslationAnalysis.statusOf(entry, value, sourceTexts.get(path))
        entry.path -> value.flatten.filter(_ => status == ContractKeyStatus.Translated)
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
