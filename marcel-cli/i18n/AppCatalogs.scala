package marcel.cli.i18n

import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.*

import scala.util.control.NonFatal

/** An app's `web/i18n/<tag>.json` files, held against what the app says in English. */
object AppCatalogs:

  /** Every finding, in each language the app declares. Writes nothing. */
  def check(workspace: WorkspaceLayout, copy: AppCopy): List[Diagnostic] =
    copy.translatedLocales.flatMap(locale =>
      findings(locale, load(workspace, locale), copy.definitions)
    ) ++ AuthPageCopyCheck.check(workspace, copy.definitions)

  /** Gives each text an entry, empties the ones whose English changed and drops the unused ones.
    * Never replaces a file that does not decode.
    */
  def sync(workspace: WorkspaceLayout, copy: AppCopy): List[FileChange] =
    copy.translatedLocales.flatMap { locale =>
      val existing = load(workspace, locale) match
        case FileStatus.Loaded(file) => Some(file)
        case FileStatus.Absent if !copy.definitions.isEmpty => Some(CatalogFile.empty(locale))
        case FileStatus.Absent | FileStatus.Invalid(_) => None
      existing.flatMap(file =>
        TranslationFiles.writeIfChanged(
          workspace,
          WorkspaceLayout.appCatalogFile(locale),
          reconciled(copy.definitions, file).render
        )
      )
    }

  def load(workspace: WorkspaceLayout, locale: Locale): FileStatus[CatalogFile] =
    val path = WorkspaceLayout.appCatalogFile(locale)
    try
      workspace.read(path).map(CatalogFile.parse) match
        case None => FileStatus.Absent
        case Some(Right(file)) if file.catalog.locale == locale => FileStatus.Loaded(file)
        case Some(Right(file)) =>
          val declared = file.catalog.locale.tag
          FileStatus.Invalid(
            TranslationFiles.invalid(
              path,
              s"declares locale '$declared' but is named for '${locale.tag}'"
            )
          )
        case Some(Left(failure)) =>
          FileStatus.Invalid(TranslationFiles.invalid(path, failure.render))
    catch
      case NonFatal(error) =>
        FileStatus.Invalid(
          TranslationFiles.invalid(path, s"could not be read: ${error.getMessage}")
        )

  /** The file `source` needs, with each translation that still applies. */
  private[i18n] def reconciled(source: CopyCatalog, existing: CatalogFile): CatalogFile =
    val catalog = withoutBlankZeroForms(existing.catalog)
    val untranslated = CatalogCoverage
      .of(source, catalog, existing.sourceTexts)
      .filter {
        case _: CatalogCoverage.Missing | _: CatalogCoverage.Pending | _: CatalogCoverage.Stale |
            _: CatalogCoverage.ShapeMismatch =>
          true
        case _: CatalogCoverage.Orphan | _: CatalogCoverage.PlaceholderMismatch => false
      }
      .map(_.key)
      .toSet
    val messages = source.messages.map { entry =>
      entry.key -> catalog.messages
        .get(entry.key)
        .filterNot(_ => untranslated(entry.key))
        .getOrElse(emptyEntry(entry))
    }
    val enums = source.enums.map { section =>
      val labels = catalog.enums.getOrElse(section.enumName, Map.empty)
      section.enumName -> section.cases.map { value =>
        val isUntranslated = untranslated(CopyKey.enumCase(section.enumName, value.caseName))
        value.caseName -> labels.get(value.caseName).filterNot(_ => isUntranslated).getOrElse("")
      }.toMap
    }
    CatalogFile(
      Catalog(catalog.locale, messages.toMap, enums.toMap),
      SourceTexts.of(source)
    )

  private def emptyEntry(entry: CopyEntry): CatalogEntry = entry match
    case _: CopyEntry.Plural => CatalogEntry.PendingPlural
    case _: CopyEntry.Text | _: CopyEntry.Enum => CatalogEntry.Pending

  /** A blank `zero` is a form left out, not a plural to translate again. */
  private def withoutBlankZeroForms(catalog: Catalog): Catalog =
    catalog.copy(messages = catalog.messages.map {
      case (key, plural: CatalogEntry.Plural) =>
        key -> plural.copy(zero = plural.zero.filterNot(_.isBlank))
      case entry => entry
    })

  private[i18n] def findings(
      locale: Locale,
      file: FileStatus[CatalogFile],
      source: CopyCatalog
  ): List[Diagnostic] =
    file match
      case FileStatus.Invalid(issue) => List(issue)
      case FileStatus.Absent => coverageOf(locale, CatalogFile.empty(locale), source)
      case FileStatus.Loaded(loaded) => coverageOf(locale, loaded, source)

  private def coverageOf(
      locale: Locale,
      file: CatalogFile,
      source: CopyCatalog
  ): List[Diagnostic] =
    val path = WorkspaceLayout.appCatalogFile(locale)
    val english = englishByKey(source)
    def withEnglish(finding: CatalogCoverage): String =
      finding.render + english.get(finding.key).fold("")(text => s". English: $text")
    CatalogCoverage.of(source, file.catalog, file.sourceTexts).map {
      case missing: CatalogCoverage.Missing =>
        Diagnostic(I18nCode.I18nMissing, path, withEnglish(missing), hint = Some(SyncHint))
      case pending: CatalogCoverage.Pending =>
        Diagnostic(
          I18nCode.I18nPending,
          path,
          withEnglish(pending),
          hint = Some(s"Write its ${locale.tag} translation in $path.")
        )
      case stale: CatalogCoverage.Stale =>
        Diagnostic(
          I18nCode.I18nStale,
          path,
          stale.render,
          hint =
            Some("Run marcel i18n sync, which empties this entry, before you translate it again.")
        )
      case orphan: CatalogCoverage.Orphan =>
        Diagnostic(
          I18nCode.I18nOrphan,
          path,
          orphan.render,
          hint = Some("Run marcel i18n sync to remove it.")
        )
      case shape: CatalogCoverage.ShapeMismatch =>
        Diagnostic(I18nCode.I18nShapeMismatch, path, shape.render, hint = Some(SyncHint))
      case placeholders: CatalogCoverage.PlaceholderMismatch =>
        Diagnostic(I18nCode.I18nPlaceholderMismatch, path, placeholders.render)
    }

  private val SyncHint = "Run marcel i18n sync, then translate the entry it leaves empty."

  /** The English a key does not show: a plural's forms and an enum label. */
  private def englishByKey(source: CopyCatalog): Map[String, String] =
    source.entries.flatMap {
      case _: CopyEntry.Text => Nil
      case entry: CopyEntry.Plural =>
        List(entry.key -> s"\"${entry.one}\" and \"${entry.other}\"")
      case section: CopyEntry.Enum =>
        section.cases.map(value =>
          CopyKey.enumCase(section.enumName, value.caseName) -> s"\"${value.label}\""
        )
    }.toMap
