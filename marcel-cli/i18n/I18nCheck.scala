package marcel.cli.i18n

import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.{Catalog, CatalogCoverage, CopyCatalog, Locale}

import scala.util.control.NonFatal

/** Absence and decode failure have different recovery semantics. */
enum FileStatus[+A]:
  case Absent

  /** Carries the single diagnostic for an unreadable file. */
  case Invalid(issue: Diagnostic)

  case Loaded(value: A)

  def toOption: Option[A] = this match
    case Loaded(value) => Some(value)
    case Absent | Invalid(_) => None

  def issues: List[Diagnostic] = this match
    case Invalid(issue) => List(issue)
    case Absent | Loaded(_) => Nil

final case class LocaleFiles(
    locale: Locale,
    catalog: FileStatus[Catalog],
    contractTranslation: ContractTranslationStatus,
    appContractTranslationPath: String
):
  def issues: List[Diagnostic] = catalog.issues ++ contractTranslation.fileProblems

/** No artifact differs from an app with an empty manifest. */
enum CopySource:
  case App(catalog: CopyCatalog)

  /** Skips runtime catalog checks before an app artifact exists. */
  case ContractOnly

object I18nCheck:

  def load(
      workspace: WorkspaceLayout,
      locale: Locale,
      contractEntries: List[ContractEntry]
  ): LocaleFiles =
    LocaleFiles(
      locale,
      loadCatalog(workspace, locale),
      ContractTranslationAnalysis.read(
        workspace,
        contractEntries,
        locale
      ),
      workspace.appContractTranslationFileForRead(locale)
    )

  def loadCatalog(workspace: WorkspaceLayout, locale: Locale): FileStatus[Catalog] =
    val catalogFile = WorkspaceLayout.appCatalogFile(locale)
    try
      workspace.read(catalogFile).map(Catalog.parse) match
        case None => FileStatus.Absent
        case Some(Right(value)) if value.locale == locale => FileStatus.Loaded(value)
        case Some(Right(value)) =>
          FileStatus.Invalid(
            fileInvalid(
              catalogFile,
              s"declares locale '${value.locale.tag}' but is named for '${locale.tag}'"
            )
          )
        case Some(Left(failure)) => FileStatus.Invalid(fileInvalid(catalogFile, failure.render))
    catch
      case NonFatal(error) =>
        FileStatus.Invalid(fileInvalid(catalogFile, s"could not be read: ${error.getMessage}"))

  private def fileInvalid(path: String, message: String): Diagnostic =
    Diagnostic(
      I18nCode.I18nFileInvalid,
      path,
      message,
      hint =
        Some("Run marcel i18n translate to rewrite the file through the framework's own writer.")
    )

  def compare(
      contractEntries: List[ContractEntry],
      files: LocaleFiles,
      source: CopySource
  ): List[Diagnostic] =
    files.issues ++ checkCatalog(files, source) ++ checkContractTranslation(contractEntries, files)

  /** Skip invalid files to avoid cascading missing-key diagnostics. */
  private def checkCatalog(files: LocaleFiles, source: CopySource): List[Diagnostic] =
    val path = WorkspaceLayout.appCatalogFile(files.locale)
    source match
      case CopySource.ContractOnly => Nil
      case CopySource.App(manifest) =>
        files.catalog match
          case FileStatus.Invalid(_) => Nil
          // An empty manifest needs no catalog file.
          case FileStatus.Absent =>
            coverageDiagnostics(path, CatalogCoverage.of(manifest, Catalog.empty(files.locale)))
          case FileStatus.Loaded(catalog) =>
            coverageDiagnostics(path, CatalogCoverage.of(manifest, catalog))

  private def coverageDiagnostics(path: String, coverage: List[CatalogCoverage]): List[Diagnostic] =
    coverage.map {
      case missing @ CatalogCoverage.Missing(_, _) =>
        Diagnostic(
          I18nCode.I18nMissing,
          path,
          missing.render,
          hint = Some("Run marcel i18n translate to scaffold and translate it.")
        )
      case orphan @ CatalogCoverage.Orphan(_) =>
        Diagnostic(
          I18nCode.I18nOrphan,
          path,
          orphan.render,
          hint = Some("Run marcel i18n translate to prune it.")
        )
      case pending @ CatalogCoverage.Pending(_, _) =>
        Diagnostic(
          I18nCode.I18nPending,
          path,
          pending.render,
          hint = Some("Run marcel i18n translate with ANTHROPIC_API_KEY set to fill it.")
        )
      case shape @ CatalogCoverage.ShapeMismatch(_, _, _) =>
        Diagnostic(I18nCode.I18nShapeMismatch, path, shape.render)
      case placeholders @ CatalogCoverage.PlaceholderMismatch(_, _, _, _) =>
        Diagnostic(I18nCode.I18nPlaceholderMismatch, path, placeholders.render)
    }

  private def checkContractTranslation(
      contractEntries: List[ContractEntry],
      files: LocaleFiles
  ): List[Diagnostic] =
    val path = files.appContractTranslationPath

    // Missing files mean sync has not run yet, not that translations drifted.
    files.contractTranslation match
      case ContractTranslationStatus.Absent =>
        contractEntries
          .filter(_.isRequired)
          .map(entry => ContractTranslationAnalysis.translationUnstarted(path, entry.path))
      case ContractTranslationStatus.Invalid(_) => Nil
      case ContractTranslationStatus.Nonconforming(_, coverage, _) =>
        contractCoverageIssues(path, coverage)
      case ContractTranslationStatus.Loaded(_, coverage) =>
        contractCoverageIssues(path, coverage)

  private def contractCoverageIssues(
      path: String,
      coverage: ContractTranslationCoverage
  ): List[Diagnostic] =
    ContractTranslationAnalysis.requiredKeyDiagnostics(path, coverage)
