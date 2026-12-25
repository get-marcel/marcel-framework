package marcel.cli.i18n

import cats.data.NonEmptyList
import marcel.cli.contract.load.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.Locale
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}

class ContractTranslationAnalysisSpec extends FunSuite:

  private val locale = Locale.PtBr
  private val repository = Path.of(".").toAbsolutePath.normalize

  private def entry(path: String, english: String, isRequired: Boolean = true): ContractEntry =
    ContractEntry(ContractKey(path.split('.').toList), english, isRequired)

  private def translationOf(entries: (String, Option[String])*): ContractTranslation =
    ContractTranslation(
      locale,
      entries.toList.map((path, value) => ContractKey(path.split('.').toList) -> value)
    )

  private def freshWorkspace(): WorkspaceLayout =
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-contract-translation"))
    val studio = workspace.resolve(WorkspaceLayout.StudioDirectory)
    Files.createDirectories(studio)
    Files.copy(
      repository.resolve("marcel-cli/test/fixtures/pending-scaffold/reference.use-cases.json"),
      workspace.appContract,
      StandardCopyOption.REPLACE_EXISTING
    )
    Files.copy(
      repository.resolve("framework/contract/app-contract.schema.json"),
      studio.resolve("app-contract.schema.json"),
      StandardCopyOption.REPLACE_EXISTING
    )
    Files.copy(
      repository.resolve("framework/contract/app-contract-translation.schema.json"),
      studio.resolve("app-contract-translation.schema.json"),
      StandardCopyOption.REPLACE_EXISTING
    )
    workspace

  private def translationPath(workspace: WorkspaceLayout): Path =
    workspace.resolve(WorkspaceLayout.appContractTranslationFile(locale))

  private def contractOf(workspace: WorkspaceLayout): Contract =
    ContractLoader.load(workspace) match
      case Left(rejected) => fail(rejected.report.issues.mkString("\n"))
      case Right(loaded) => loaded.contract

  private def contractEntriesOf(workspace: WorkspaceLayout): List[ContractEntry] =
    TranslatableContractText.entries(contractOf(workspace))

  private def writeTranslation(workspace: WorkspaceLayout, translation: ContractTranslation): Unit =
    val persisted =
      if translation.sourceTexts.nonEmpty then translation
      else
        translation.copy(
          sourceTexts =
            contractEntriesOf(workspace).map(entry => entry.path.render -> entry.english).toMap
        )
    Files.writeString(
      translationPath(workspace),
      ContractTranslation.encode(persisted),
      StandardCharsets.UTF_8
    ): Unit

  private def read(workspace: WorkspaceLayout): ContractTranslationStatus =
    ContractTranslationAnalysis.read(workspace, contractEntriesOf(workspace), locale)

  test("coverage classifies required paths and sorts orphans") {
    val contractEntries = List(
      entry("app", "Barbershop"),
      entry("entities.booking.title", "Booking"),
      entry("entities.booking.description", "One booking"),
      entry("rules.no-overlap.title", "No overlap"),
      entry("diagrams.flow.mermaid", "graph TD", isRequired = false)
    )
    val coverage = ContractTranslationAnalysis.coverage(
      contractEntries,
      ContractTranslation(
        locale,
        List(
          "app" -> Some("Barbearia"),
          "entities.booking.title" -> None,
          "entities.booking.description" -> Some("   "),
          "diagrams.flow.mermaid" -> Some("graph TD"),
          "roles.ghost.title" -> Some("Fantasma"),
          "entities.gone.title" -> None
        ).map((path, value) => ContractKey(path.split('.').toList) -> value),
        Map("app" -> "Barbershop")
      )
    )

    assertEquals(
      coverage.requiredKeys.map(value => value.key.render -> value.status),
      List(
        "app" -> ContractKeyStatus.Translated,
        "entities.booking.title" -> ContractKeyStatus.Pending,
        "entities.booking.description" -> ContractKeyStatus.Pending,
        "rules.no-overlap.title" -> ContractKeyStatus.Missing
      )
    )
    assertEquals(coverage.translatedKeys.map(_.render), List("app"))
    assertEquals(
      coverage.pendingKeys.map(_.render),
      List("entities.booking.title", "entities.booking.description")
    )
    assertEquals(coverage.missingKeys.map(_.render), List("rules.no-overlap.title"))
    assertEquals(
      coverage.orphanedKeys.map(_.render),
      List("entities.gone.title", "roles.ghost.title")
    )
    assert(coverage.hasTranslatedEntry)
    assert(
      !ContractTranslationAnalysis
        .coverage(contractEntries, translationOf("app" -> None))
        .hasTranslatedEntry
    )
  }

  test("coverage marks translated prose stale when source provenance is absent or changed") {
    val contractEntry = entry("useCases.add-task.description", "Adds a task with required priority")
    val changed = ContractTranslation(
      locale,
      List(ContractKey.of("useCases", "add-task", "description") -> Some("Adiciona uma tarefa")),
      Map("useCases.add-task.description" -> "Adds a task")
    )
    val legacy = translationOf("useCases.add-task.description" -> Some("Adiciona uma tarefa"))

    assertEquals(
      ContractTranslationAnalysis.coverage(List(contractEntry), changed).staleKeys.map(_.render),
      List("useCases.add-task.description")
    )
    assertEquals(
      ContractTranslationAnalysis.coverage(List(contractEntry), legacy).staleKeys.map(_.render),
      List("useCases.add-task.description")
    )
  }

  test("requiredKeyDiagnostics maps pending and missing keys while excluding translated keys") {
    val path = WorkspaceLayout.appContractTranslationFile(locale)
    val coverage = ContractTranslationCoverage(
      requiredKeys = List(
        ContractKeyCoverage(ContractKey.of("app"), ContractKeyStatus.Translated),
        ContractKeyCoverage(
          ContractKey.of("entities", "booking", "title"),
          ContractKeyStatus.Pending
        ),
        ContractKeyCoverage(
          ContractKey.of("rules", "no-overlap", "title"),
          ContractKeyStatus.Missing
        )
      ),
      orphanedKeys = List(ContractKey.of("roles", "ghost", "title")),
      hasTranslatedEntry = true
    )

    val diagnostics = ContractTranslationAnalysis.requiredKeyDiagnostics(path, coverage)

    assertEquals(
      diagnostics.map(diagnostic => diagnostic.code -> diagnostic.severity),
      List(
        I18nCode.TranslationPending -> Severity.Warning,
        I18nCode.TranslationMissing -> Severity.Error
      )
    )
    assertEquals(diagnostics.map(_.path), List(path, path))
    assert(diagnostics.head.message.contains("entities.booking.title"))
    assert(diagnostics.last.message.contains("rules.no-overlap.title"))
  }

  test("status exposes loaded translations and file problems") {
    val translation = ContractTranslation(
      locale,
      List(ContractKey.of("app") -> Some("Barbearia")),
      Map("app" -> "Barbershop")
    )
    val coverage =
      ContractTranslationAnalysis.coverage(List(entry("app", "Barbershop")), translation)
    val problem = Diagnostic(I18nCode.I18nFileInvalid, ".studio/use-cases.pt-BR.json", "broken")

    assertEquals(ContractTranslationStatus.Absent.loadedTranslation, None)
    assertEquals(ContractTranslationStatus.Absent.fileProblems, Nil)
    assertEquals(
      ContractTranslationStatus.Invalid(NonEmptyList.one(problem)).fileProblems,
      List(problem)
    )
    assertEquals(
      ContractTranslationStatus.Loaded(translation, coverage).loadedTranslation,
      Some(translation)
    )
    assertEquals(
      ContractTranslationStatus
        .Nonconforming(translation, coverage, NonEmptyList.one(problem))
        .loadedTranslation,
      Some(translation)
    )
  }

  test("read distinguishes absent, malformed, and unreadable files") {
    val workspace = freshWorkspace()
    assertEquals(read(workspace), ContractTranslationStatus.Absent)

    Files.writeString(translationPath(workspace), "{ not json", StandardCharsets.UTF_8): Unit
    read(workspace) match
      case ContractTranslationStatus.Invalid(problems) =>
        assertEquals(problems.map(_.code).toList, List(I18nCode.I18nFileInvalid))
      case other => fail(s"expected Invalid, got $other")

    Files.write(translationPath(workspace), Array[Byte](0x7b, 0xc3.toByte)): Unit
    read(workspace) match
      case invalid @ ContractTranslationStatus.Invalid(problems) =>
        assertEquals(invalid.loadedTranslation, None)
        assertEquals(invalid.fileProblems, problems.toList)
        assert(problems.head.message.contains("could not be read"), clues(problems.head.message))
      case other => fail(s"expected Invalid, got $other")
  }

  test("read accepts a legacy-only translation and reports its legacy path") {
    val workspace = freshWorkspace()
    val contractEntries = contractEntriesOf(workspace)
    val legacyPath = workspace.resolve(WorkspaceLayout.legacyAppContractTranslationFile(locale))
    Files.writeString(legacyPath, "{ not json", StandardCharsets.UTF_8): Unit

    ContractTranslationAnalysis.read(workspace, contractEntries, locale) match
      case ContractTranslationStatus.Invalid(problems) =>
        assertEquals(
          problems.map(_.path).toList,
          List(WorkspaceLayout.legacyAppContractTranslationFile(locale))
        )
      case other => fail(s"expected Invalid, got $other")
  }

  test("a malformed canonical translation never falls through to a valid legacy companion") {
    val workspace = freshWorkspace()
    val contractEntries = contractEntriesOf(workspace)
    val validLegacy = ContractTranslation(
      locale,
      contractEntries.map(entry => entry.path -> Some(s"pt:${entry.english}")),
      contractEntries.map(entry => entry.path.render -> entry.english).toMap
    )
    Files.writeString(
      workspace.resolve(WorkspaceLayout.legacyAppContractTranslationFile(locale)),
      ContractTranslation.encode(validLegacy),
      StandardCharsets.UTF_8
    ): Unit
    Files.writeString(translationPath(workspace), "{ not json", StandardCharsets.UTF_8): Unit

    ContractTranslationAnalysis.read(workspace, contractEntries, locale) match
      case ContractTranslationStatus.Invalid(problems) =>
        assertEquals(
          problems.map(_.path).toList,
          List(WorkspaceLayout.appContractTranslationFile(locale))
        )
      case other => fail(s"expected Invalid, got $other")
  }

  test("a decodable schema violation preserves its value and coverage") {
    val workspace = freshWorkspace()
    val contractEntries = contractEntriesOf(workspace)
    writeTranslation(
      workspace,
      ContractTranslation(
        locale,
        contractEntries.map(value => value.path -> Some(s"pt:${value.english}")) :+
          (ContractKey.of("unknownSection", "nope") -> Some("nope"))
      )
    )

    read(workspace) match
      case state @ ContractTranslationStatus.Nonconforming(translation, coverage, problems) =>
        assertEquals(state.loadedTranslation, Some(translation))
        assertEquals(state.fileProblems, problems.toList)
        assert(problems.forall(_.code == I18nCode.I18nFileInvalid), clues(problems.toList))
        assertEquals(coverage.missingKeys, Nil)
        assertEquals(coverage.orphanedKeys.map(_.render), List("unknownSection.nope"))
      case other => fail(s"expected Nonconforming, got $other")
  }

  test("a declared locale that contradicts the file name is invalid") {
    val workspace = freshWorkspace()
    writeTranslation(workspace, ContractTranslation(Locale.En, List(ContractKey.of("app") -> None)))
    read(workspace) match
      case ContractTranslationStatus.Invalid(problems) =>
        assert(problems.exists(_.message.contains("'en'")), clues(problems.toList))
      case other => fail(s"expected Invalid, got $other")
  }

  test("an unreadable catalog is invalid instead of terminating the check") {
    val workspace = freshWorkspace()
    val catalogPath = workspace.resolve(WorkspaceLayout.appCatalogFile(locale))
    Files.createDirectories(catalogPath.getParent)
    Files.write(catalogPath, Array[Byte](0x7b, 0xc3.toByte)): Unit

    I18nCheck.loadCatalog(workspace, locale) match
      case FileStatus.Invalid(issue) =>
        assertEquals(issue.code, I18nCode.I18nFileInvalid)
        assert(issue.message.contains("could not be read"), clues(issue.message))
      case other => fail(s"expected Invalid, got $other")
  }

  test("validate and i18n apply different policies to the same coverage") {
    val workspace = freshWorkspace()
    val contract = contractOf(workspace)
    val contractEntries = TranslatableContractText.entries(contract)
    writeTranslation(
      workspace,
      ContractTranslation(
        locale,
        contractEntries.drop(1).map(value => value.path -> Some(s"pt:${value.english}")) :+
          (ContractKey.of("roles", "ghost", "title") -> Some("Fantasma"))
      )
    )

    val validationIssues = ContractTranslationCheck.diagnostics(workspace, contract)
    assertEquals(
      validationIssues.map(value => value.code -> value.severity),
      List(
        I18nCode.TranslationMissing -> Severity.Error,
        I18nCode.TranslationOrphan -> Severity.Warning
      )
    )

    val checkIssues = I18nCheck.compare(
      contractEntries,
      I18nCheck.load(workspace, locale, contractEntries),
      CopySource.ContractOnly
    )
    assertEquals(
      checkIssues.map(value => value.code -> value.severity),
      List(I18nCode.TranslationMissing -> Severity.Error)
    )
    assertEquals(checkIssues.head.message, validationIssues.head.message)
  }

  test("an all-pending file opts out of validation and remains pending in i18n") {
    val workspace = freshWorkspace()
    val contract = contractOf(workspace)
    val contractEntries = TranslatableContractText.entries(contract)
    writeTranslation(
      workspace,
      ContractTranslation(locale, contractEntries.map(value => value.path -> None))
    )

    assertEquals(ContractTranslationCheck.diagnostics(workspace, contract), Nil)
    val issues = I18nCheck.compare(
      contractEntries,
      I18nCheck.load(workspace, locale, contractEntries),
      CopySource.ContractOnly
    )
    assertEquals(issues.map(_.code).distinct, List(I18nCode.TranslationPending))
  }

  test("sync analyzes its rendered translation and keeps schema tool failures visible") {
    val workspace = freshWorkspace()
    Files.writeString(
      workspace.resolve(".studio/app-contract-translation.schema.json"),
      "{ not a schema",
      StandardCharsets.UTF_8
    ): Unit
    val noProvider: () => Either[
      TranslationFailure,
      TranslationProvider[TranslationFile, I18nTranslationIdentity]
    ] = () => Left(TranslationFailure.NotConfigured("ANTHROPIC_API_KEY is not set"))

    val report = I18nEngine.run(
      workspace,
      I18nOptions(I18nMode.Translate, I18nScope.ContractOnly),
      noProvider
    )

    assert(report.changes.exists(_.path == WorkspaceLayout.appContractTranslationFile(locale)))
    assert(
      report.issues.exists(_.code == ToolCode.ContractSchemaToolError),
      clues(report.issues)
    )
    read(workspace) match
      case ContractTranslationStatus.Nonconforming(_, _, problems) =>
        assert(problems.exists(_.code == ToolCode.ContractSchemaToolError), clues(problems.toList))
      case other => fail(s"expected Nonconforming, got $other")
  }

  test("sync reports the repaired in-memory translation after pruning an orphan") {
    val workspace = freshWorkspace()
    val contractEntries = contractEntriesOf(workspace)
    writeTranslation(
      workspace,
      ContractTranslation(
        locale,
        (contractEntries.map(value => value.path -> None)) :+
          (ContractKey.of("roles", "ghost", "title") -> Some("Fantasma"))
      )
    )
    val noProvider: () => Either[
      TranslationFailure,
      TranslationProvider[TranslationFile, I18nTranslationIdentity]
    ] = () => Left(TranslationFailure.NotConfigured("ANTHROPIC_API_KEY is not set"))

    val report = I18nEngine.run(
      workspace,
      I18nOptions(I18nMode.Translate, I18nScope.ContractOnly),
      noProvider
    )

    assert(!report.issues.exists(_.code == I18nCode.I18nFileInvalid), clues(report.issues))
    assert(!report.issues.exists(_.code == I18nCode.TranslationOrphan), clues(report.issues))
    val written = ContractTranslation
      .decode(Files.readString(translationPath(workspace), StandardCharsets.UTF_8))
      .fold(failure => fail(failure.render), identity)
    assert(!written.entries.exists(_._1.render == "roles.ghost.title"))
  }
