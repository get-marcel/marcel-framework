package marcel.cli.i18n

import cats.data.NonEmptyList
import marcel.cli.contract.load.*
import marcel.cli.contract.model.NonBlankText
import marcel.cli.env.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.Locale

import scala.util.control.NonFatal

enum ContractKeyStatus:
  case Translated, Pending, Stale, Missing

final case class ContractKeyCoverage(
    key: ContractKey,
    status: ContractKeyStatus
)

final case class ContractTranslationCoverage(
    requiredKeys: List[ContractKeyCoverage],
    orphanedKeys: List[ContractKey],
    hasTranslatedEntry: Boolean
):
  private def keysWith(status: ContractKeyStatus): List[ContractKey] =
    requiredKeys.collect {
      case ContractKeyCoverage(key, keyStatus) if keyStatus == status => key
    }

  def translatedKeys: List[ContractKey] =
    keysWith(ContractKeyStatus.Translated)

  def pendingKeys: List[ContractKey] =
    keysWith(ContractKeyStatus.Pending)

  def staleKeys: List[ContractKey] =
    keysWith(ContractKeyStatus.Stale)

  def missingKeys: List[ContractKey] =
    keysWith(ContractKeyStatus.Missing)

enum ContractTranslationStatus:
  case Absent
  case Invalid(problems: NonEmptyList[Diagnostic])
  case Nonconforming(
      translation: ContractTranslation,
      coverage: ContractTranslationCoverage,
      problems: NonEmptyList[Diagnostic]
  )
  case Loaded(translation: ContractTranslation, coverage: ContractTranslationCoverage)

  def loadedTranslation: Option[ContractTranslation] = this match
    case Loaded(translation, _) => Some(translation)
    case Nonconforming(translation, _, _) => Some(translation)
    case Absent | Invalid(_) => None

  def fileProblems: List[Diagnostic] = this match
    case Invalid(problems) => problems.toList
    case Nonconforming(_, _, problems) => problems.toList
    case Absent | Loaded(_, _) => Nil

object ContractTranslationAnalysis:

  def read(
      workspace: WorkspaceLayout,
      contractEntries: List[ContractEntry],
      locale: Locale
  ): ContractTranslationStatus =
    val translationFile = workspace.appContractTranslationFileForRead(locale)
    try
      workspace.read(translationFile) match
        case None => ContractTranslationStatus.Absent
        case Some(raw) => analyze(raw, workspace, contractEntries, locale, translationFile)
    catch
      case NonFatal(error) =>
        ContractTranslationStatus.Invalid(
          NonEmptyList.one(
            TranslationFiles.invalid(translationFile, s"could not be read: ${error.getMessage}")
          )
        )

  private[cli] def analyze(
      raw: String,
      workspace: WorkspaceLayout,
      contractEntries: List[ContractEntry],
      locale: Locale,
      translationRelativePath: String
  ): ContractTranslationStatus =
    ContractTranslation.decode(raw) match
      case Left(failure: I18nFailure.MalformedJson) =>
        ContractTranslationStatus.Invalid(
          NonEmptyList.one(TranslationFiles.invalid(translationRelativePath, failure.render))
        )
      case Left(failure) =>
        ContractTranslationStatus.Invalid(
          NonEmptyList.ofInitLast(
            schemaProblems(workspace, raw, translationRelativePath),
            TranslationFiles.invalid(translationRelativePath, failure.render)
          )
        )
      case Right(translation) if translation.locale != locale =>
        ContractTranslationStatus.Invalid(
          NonEmptyList.ofInitLast(
            schemaProblems(workspace, raw, translationRelativePath),
            TranslationFiles.invalid(
              translationRelativePath,
              s"declares locale '${translation.locale.tag}' but is named for '${locale.tag}'"
            )
          )
        )
      case Right(translation) =>
        val translationCoverage = coverage(contractEntries, translation)
        NonEmptyList.fromList(schemaProblems(workspace, raw, translationRelativePath)) match
          case None => ContractTranslationStatus.Loaded(translation, translationCoverage)
          case Some(problems) =>
            ContractTranslationStatus.Nonconforming(translation, translationCoverage, problems)

  /** The file holds `value` for `entry`, where `Some(None)` is a `null`. */
  private[i18n] def statusOf(
      entry: ContractEntry,
      value: Option[Option[String]],
      translatedFrom: Option[String]
  ): ContractKeyStatus = value match
    case None => ContractKeyStatus.Missing
    case Some(text) if text.forall(NonBlankText.isBlank) => ContractKeyStatus.Pending
    case Some(_) if translatedFrom.contains(entry.english) => ContractKeyStatus.Translated
    case Some(_) => ContractKeyStatus.Stale

  def coverage(
      contractEntries: List[ContractEntry],
      translation: ContractTranslation
  ): ContractTranslationCoverage =
    val valuesByPath = translation.entries.toMap
    val requiredKeys = contractEntries.filter(_.isRequired).map { entry =>
      val translatedFrom = translation.sourceTexts.get(entry.path.render)
      ContractKeyCoverage(
        entry.path,
        statusOf(entry, valuesByPath.get(entry.path), translatedFrom)
      )
    }
    val expectedPaths = contractEntries.map(_.path).toSet
    val orphanedKeys = translation.entries
      .map((path, _) => path)
      .filterNot(expectedPaths)
      .sortBy(_.render)
    val hasTranslatedEntry =
      translation.entries.exists(_._2.exists(value => !NonBlankText.isBlank(value)))
    ContractTranslationCoverage(requiredKeys, orphanedKeys, hasTranslatedEntry)

  private[cli] def requiredKeyDiagnostics(
      relativePath: String,
      coverage: ContractTranslationCoverage
  ): List[Diagnostic] =
    coverage.requiredKeys.flatMap {
      case ContractKeyCoverage(_, ContractKeyStatus.Translated) => Nil
      case ContractKeyCoverage(path, ContractKeyStatus.Pending) =>
        List(translationPending(relativePath, path))
      case ContractKeyCoverage(path, ContractKeyStatus.Stale) =>
        List(translationStale(relativePath, path))
      case ContractKeyCoverage(path, ContractKeyStatus.Missing) =>
        List(translationMissing(relativePath, path))
    }

  private[cli] def translationMissing(relativePath: String, path: ContractKey): Diagnostic =
    Diagnostic(
      I18nCode.TranslationMissing,
      relativePath,
      s"contract entry '${path.render}' is not in the translation file",
      hint = Some(SyncHint)
    )

  private[cli] def translationPending(relativePath: String, path: ContractKey): Diagnostic =
    pendingDiagnostic(
      relativePath,
      path,
      "is not translated yet",
      hint = s"Write its translation in $relativePath."
    )

  private[cli] def translationStale(relativePath: String, path: ContractKey): Diagnostic =
    pendingDiagnostic(
      relativePath,
      path,
      "is stale because its English source changed",
      hint =
        "Run marcel i18n sync --contract-only, which empties it, before you translate it again."
    )

  private[cli] def translationUnstarted(relativePath: String, path: ContractKey): Diagnostic =
    pendingDiagnostic(relativePath, path, "has no translation file yet", SyncHint)

  private[cli] def translationOrphan(relativePath: String, path: ContractKey): Diagnostic =
    Diagnostic(
      I18nCode.TranslationOrphan,
      relativePath,
      s"'${path.render}' is not a field of the contract",
      hint = Some("Run marcel i18n sync --contract-only to remove it.")
    )

  private def pendingDiagnostic(
      relativePath: String,
      path: ContractKey,
      reason: String,
      hint: String
  ): Diagnostic =
    Diagnostic(
      I18nCode.TranslationPending,
      relativePath,
      s"contract entry '${path.render}' $reason",
      hint = Some(hint)
    )

  private val SyncHint = "Run marcel i18n sync --contract-only, then translate it."

  private def schemaProblems(
      workspace: WorkspaceLayout,
      raw: String,
      relativePath: String
  ): List[Diagnostic] =
    CliEnv
      .translationSchemaPath(workspace.appContract)
      .toList
      .flatMap(schemaPath =>
        JsonSchemaCheck.diagnostics(
          schemaPath,
          raw,
          I18nCode.I18nFileInvalid,
          JsonSchemaCheck.ReportedAt.File(relativePath)
        )
      )
