package marcel.cli.i18n

import cats.data.NonEmptyList
import marcel.cli.contract.load.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.Locale

import java.nio.file.Path

/** `check` is read-only; `translate` reports the files after writing. */
enum I18nMode:
  case Check, Translate

/** Selects full artifact validation or contract-only validation. */
enum I18nScope:
  case Full(appJar: Path)

  /** Contract-only mode never touches the runtime catalog. */
  case ContractOnly

final case class I18nOptions(
    mode: I18nMode,
    scope: I18nScope,
    locales: List[Locale] = List(Locale.PtBr)
)

/** A translation file and its rendering policy. */
enum TranslationFile:
  case App, Contract

  /** Where the file sits, as the report names it. */
  def relativePath(locale: Locale): String = this match
    case App => WorkspaceLayout.appCatalogFile(locale)
    case Contract => WorkspaceLayout.appContractTranslationFile(locale)

  def render(draft: TranslationDraft): String = this match
    case App => I18nSync.renderApp(draft)
    case Contract => I18nSync.renderContract(draft)

private[cli] enum I18nTranslationIdentity:
  case App(identity: AppTranslationIdentity)
  case Contract(identity: ContractKey)

/** Reconciles translation files using the artifact's exposed copy manifest. */
object I18nEngine:

  def run(
      workspace: WorkspaceLayout,
      options: I18nOptions,
      provider: () => Either[
        TranslationFailure,
        TranslationProvider[TranslationFile, I18nTranslationIdentity]
      ],
      readSourceCopy: Path => Either[I18nFailure, marcel.i18n.CopyCatalog] =
        AppCopyCatalogReader.read(_)
  ): ContractReport =
    ContractLoader.load(workspace) match
      case Left(rejected) => rejected.report
      case Right(loaded) =>
        val contractEntries = TranslatableContractText.entries(loaded.contract)
        // Reuse one manifest across locales; artifact inspection starts a JVM.
        sourceOf(options.scope, readSourceCopy) match
          case Left(issue) =>
            ContractReport.from(Some(loaded.hash), List(issue))
          case Right(source) =>
            val perLocale = options.locales.map(locale =>
              runLocale(workspace, locale, options, contractEntries, source, provider)
            )
            val issues = perLocale.flatMap(_.issues) ++ AuthPageCopyCheck.check(workspace, source)
            val changes = perLocale.flatMap(_.changes)
            ContractReport.from(Some(loaded.hash), issues, changes)

  private def sourceOf(
      scope: I18nScope,
      readSourceCopy: Path => Either[I18nFailure, marcel.i18n.CopyCatalog]
  ): Either[Diagnostic, CopySource] = scope match
    case I18nScope.ContractOnly => Right(CopySource.ContractOnly)
    case I18nScope.Full(appJar) =>
      readSourceCopy(appJar).left
        .map(failure =>
          Diagnostic(
            I18nCode.I18nFileInvalid,
            appJar.toString,
            failure.render,
            hint = Some("Package the app first, then pass --jar <candidate.jar>.")
          )
        )
        .map(CopySource.App(_))

  private final case class LocaleResult(issues: List[Diagnostic], changes: List[FileChange])

  private def runLocale(
      workspace: WorkspaceLayout,
      locale: Locale,
      options: I18nOptions,
      contractEntries: List[ContractEntry],
      source: CopySource,
      provider: () => Either[
        TranslationFailure,
        TranslationProvider[TranslationFile, I18nTranslationIdentity]
      ]
  ): LocaleResult =
    val before = I18nCheck.load(workspace, locale, contractEntries)
    options.mode match
      case I18nMode.Check =>
        LocaleResult(I18nCheck.compare(contractEntries, before, source), Nil)
      case I18nMode.Translate =>
        val (messages, enums) = source match
          case CopySource.App(manifest) =>
            I18nSync.draftApp(manifest, before.catalog.toOption)
          // Without a manifest, reconciling the catalog would prune every key.
          case CopySource.ContractOnly => (Nil, Nil)
        val scaffolded = TranslationDraft(
          locale = locale,
          messages = messages,
          enums = enums,
          contractEntries = I18nSync.draftContract(
            contractEntries,
            before.contractTranslation.loadedTranslation
          )
        )
        // Duplicate identities block only their file before provider calls.
        val appWork = I18nSync.pendingApp(scaffolded)
        val contractWork = I18nSync.pendingContract(scaffolded)
        val duplicateIssues =
          appWork.left.toOption.toList.map(duplicate =>
            duplicateIdentity(locale, TranslationFile.App, duplicate.addresses.toList)
          ) ++
            contractWork.left.toOption.toList.map(duplicate =>
              duplicateIdentity(locale, TranslationFile.Contract, duplicate.addresses.toList)
            )
        val (filled, translationIssues) =
          translate(scaffolded, appWork.getOrElse(Nil), contractWork.getOrElse(Nil), provider)
        // Never rewrite an unreadable catalog from an empty base.
        val isCatalogWritable = appWork.isRight && (source match
          case CopySource.ContractOnly => false
          case CopySource.App(_) =>
            before.catalog match
              case FileStatus.Invalid(_) => false
              case FileStatus.Absent => messages.nonEmpty || enums.nonEmpty
              case FileStatus.Loaded(_) => true)
        // Catalog writes also require a manifest and writable catalog state.
        val writableFiles = TranslationFile.values.toSet.filter {
          case TranslationFile.App => isCatalogWritable
          case TranslationFile.Contract => contractWork.isRight
        }
        val changes = write(workspace, filled, writableFiles)
        val contractTranslationAfter =
          if writableFiles(TranslationFile.Contract) then
            ContractTranslationAnalysis.analyze(
              I18nSync.renderContract(filled),
              workspace,
              contractEntries,
              locale,
              WorkspaceLayout.appContractTranslationFile(locale)
            )
          else before.contractTranslation
        val after = LocaleFiles(
          locale,
          I18nCheck.loadCatalog(workspace, locale),
          contractTranslationAfter,
          WorkspaceLayout.appContractTranslationFile(locale)
        )
        LocaleResult(
          I18nCheck.compare(contractEntries, after, source) ++ duplicateIssues ++ translationIssues,
          changes
        )

  /** Warnings retry; typed identities isolate translation files. */
  private def translate(
      draft: TranslationDraft,
      appPending: List[TranslationWork[AppTranslationIdentity]],
      contractPending: List[TranslationWork[ContractKey]],
      provider: () => Either[
        TranslationFailure,
        TranslationProvider[TranslationFile, I18nTranslationIdentity]
      ]
  ): (TranslationDraft, List[Diagnostic]) =
    if appPending.isEmpty && contractPending.isEmpty then (draft, Nil)
    else
      // Point warnings at files with pending translations only.
      val waitingFiles = TranslationFile.values.toList.filter {
        case TranslationFile.App => appPending.nonEmpty
        case TranslationFile.Contract => contractPending.nonEmpty
      }
      provider() match
        case Left(failure) =>
          (
            draft,
            waitingFiles.map(file => translatorUnavailable(draft.locale, file, failure.render))
          )
        case Right(translator) =>
          val glossary = I18nSync.glossary(draft)
          val appWork = appPending.map(work =>
            TranslationWork(I18nTranslationIdentity.App(work.identity), work.kind)
          )
          val contractWork = contractPending.map(work =>
            TranslationWork(I18nTranslationIdentity.Contract(work.identity), work.kind)
          )
          val groups =
            NonEmptyList
              .fromList(appWork)
              .map(TranslationGroup(TranslationFile.App, _))
              .toList ++
              NonEmptyList
                .fromList(contractWork)
                .map(TranslationGroup(TranslationFile.Contract, _))
                .toList
          val result = translator.run(groups, glossary, draft.locale)
          val appTranslations = result.groups
            .collect { case TranslationGroupResult(TranslationFile.App, translations, _) =>
              translations.collect { case (I18nTranslationIdentity.App(identity), value) =>
                identity -> value
              }
            }
            .foldLeft(Map.empty[AppTranslationIdentity, TranslatedValue])(_ ++ _)
          val contractTranslations = result.groups
            .collect { case TranslationGroupResult(TranslationFile.Contract, translations, _) =>
              translations.collect { case (I18nTranslationIdentity.Contract(identity), value) =>
                identity -> value
              }
            }
            .foldLeft(Map.empty[ContractKey, TranslatedValue])(_ ++ _)
          val (appFilled, appRejected) = I18nSync.applyAppTranslations(draft, appTranslations)
          val (filled, contractRejected) =
            I18nSync.applyContractTranslations(appFilled, contractTranslations)
          val failureIssues = result.groups.flatMap(group =>
            group.failures.distinct.map(failure =>
              translatorUnavailable(draft.locale, group.groupIdentity, failure.render)
            )
          )
          val rejectedIssues =
            rejectedIssue(draft.locale, TranslationFile.App, appRejected).toList ++
              rejectedIssue(draft.locale, TranslationFile.Contract, contractRejected)
          (filled, failureIssues ++ rejectedIssues)

  /** Invalid provider answers differ from provider unavailability. */
  private def rejectedIssue(
      locale: Locale,
      file: TranslationFile,
      keys: List[String]
  ): Option[Diagnostic] =
    Option.when(keys.nonEmpty)(
      Diagnostic(
        I18nCode.I18nTranslationRejected,
        file.relativePath(locale),
        s"${keys.size} translation(s) were rejected as invalid and stay untranslated: " +
          keys.sorted.take(10).mkString(", "),
        hint = Some(
          "The translator answered but the value failed validation; re-run marcel i18n translate " +
            "to ask again."
        )
      )
    )

  private def translatorUnavailable(
      locale: Locale,
      file: TranslationFile,
      reason: String
  ): Diagnostic =
    Diagnostic(
      I18nCode.I18nTranslatorUnavailable,
      file.relativePath(locale),
      reason,
      hint = Some("Set ANTHROPIC_API_KEY and re-run marcel i18n translate.")
    )

  /** Duplicate identities leave the whole file unwritten. */
  private def duplicateIdentity(
      locale: Locale,
      file: TranslationFile,
      addresses: List[String]
  ): Diagnostic =
    Diagnostic(
      I18nCode.I18nDuplicateKey,
      file.relativePath(locale),
      s"${addresses.size} translation identity(ies) are claimed by more than one entry, and the " +
        s"file is left unwritten: ${addresses.sorted.take(10).mkString(", ")}"
    )

  /** Writes only caller-approved files and reports content changes. */
  private def write(
      workspace: WorkspaceLayout,
      draft: TranslationDraft,
      writable: Set[TranslationFile]
  ): List[FileChange] =
    TranslationFile.values.toList.filter(writable).flatMap(writeIfChanged(workspace, draft, _))

  private def writeIfChanged(
      workspace: WorkspaceLayout,
      draft: TranslationDraft,
      file: TranslationFile
  ): Option[FileChange] =
    val relativePath = file.relativePath(draft.locale)
    val content = file.render(draft)
    val existing = workspace.read(relativePath)
    if existing.contains(content) then None
    else
      workspace.write(relativePath, content)
      Some(
        FileChange(
          relativePath,
          if existing.isEmpty then FileChangeKind.I18nCreated else FileChangeKind.I18nUpdated
        )
      )
