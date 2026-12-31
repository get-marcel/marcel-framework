package marcel.cli.i18n

import marcel.cli.contract.load.ContractLoader
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.Locale
import munit.FunSuite

import java.nio.file.{Files, Path}

class ContractTranslationSyncSpec extends FunSuite:

  private val locale = Locale.PtBr
  private val path = WorkspaceLayout.appContractTranslationFile(locale)

  private def freshWorkspace(): WorkspaceLayout =
    val repository = Path.of(".").toAbsolutePath.normalize
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-contract-sync"))
    val studio = workspace.resolve(WorkspaceLayout.StudioDirectory)
    Files.createDirectories(studio)
    Files.copy(
      repository.resolve("marcel-cli/test/fixtures/pending-scaffold/reference.use-cases.json"),
      workspace.appContract
    )
    List("app-contract.schema.json", "app-contract-translation.schema.json").foreach(name =>
      Files.copy(repository.resolve(s"framework/contract/$name"), studio.resolve(name))
    )
    workspace

  private def sync(workspace: WorkspaceLayout): ContractReport =
    I18nEngine.runContract(workspace, I18nMode.Sync)

  private def check(workspace: WorkspaceLayout): ContractReport =
    I18nEngine.runContract(workspace, I18nMode.Check)

  private def translationOf(workspace: WorkspaceLayout): ContractTranslation =
    ContractTranslation
      .decode(workspace.read(path).getOrElse(fail("the translation was not written")))
      .fold(failure => fail(failure.render), identity)

  private def translate(workspace: WorkspaceLayout)(values: (String, String)*): Unit =
    val current = translationOf(workspace)
    val byPath = values.toMap
    workspace.write(
      path,
      ContractTranslation.encode(
        current.copy(entries =
          current.entries.map((key, value) => key -> byPath.get(key.render).orElse(value))
        )
      )
    )

  private def entry(key: ContractKey, english: String, isRequired: Boolean = true) =
    ContractEntry(key, english, isRequired)

  test("sync writes every entry as null, which only warns") {
    val workspace = freshWorkspace()
    val report = sync(workspace)
    assertEquals(report.changes, List(FileChange(path, FileChangeKind.I18nCreated)))
    val translation = translationOf(workspace)
    assertEquals(translation.locale, locale)
    assert(translation.entries.forall(_._2.isEmpty))
    assert(translation.byPath.contains("app"))
    assert(translation.byPath.contains("entities.service.title"))
    assert(translation.byPath.contains("entities.service.fields.name.label"))
    assertEquals(report.issues.map(_.code).distinct, List(I18nCode.TranslationPending))
    assertEquals(
      report.issues.map(_.hint).distinct,
      List(Some(s"Write its translation in $path."))
    )
    assertEquals(report.exitCode, 0)
  }

  test("sync leaves the app's own catalog alone and does not look at its auth pages") {
    val workspace = freshWorkspace()
    val catalog = WorkspaceLayout.appCatalogFile(locale)
    workspace.write(catalog, "{ not json")
    workspace.write("web/auth-login.html", "{{copy:app.missing}}")
    val report = sync(workspace)
    assertEquals(report.changes.map(_.path), List(path))
    assertEquals(report.exitCode, 0, report.issues)
    assertEquals(workspace.read(catalog), Some("{ not json"))
  }

  test("sync reads the file under its old name and writes the current one") {
    val workspace = freshWorkspace()
    sync(workspace): Unit
    translate(workspace)("app" -> "Agenda")
    val existing = workspace.read(path)
    val legacy = WorkspaceLayout.legacyAppContractTranslationFile(locale)
    Files.move(workspace.resolve(path), workspace.resolve(legacy)): Unit
    assertEquals(sync(workspace).changes.map(_.path), List(path))
    assertEquals(workspace.read(path), existing)
    assertEquals(workspace.read(legacy), existing)
  }

  test("a second sync keeps the translations and writes nothing") {
    val workspace = freshWorkspace()
    sync(workspace): Unit
    translate(workspace)("app" -> "Agenda", "entities.service.title" -> "Serviço")
    assertEquals(sync(workspace).changes, Nil)
    assertEquals(translationOf(workspace).byPath("app"), Some("Agenda"))
    assertEquals(translationOf(workspace).byPath("entities.service.title"), Some("Serviço"))
  }

  test("a section the schema forbids is one finding, and sync removes it with nothing else") {
    val workspace = freshWorkspace()
    sync(workspace): Unit
    translate(workspace)("app" -> "Agenda")
    val valid = workspace.read(path)
    workspace.write(path, valid.get.replaceFirst("\\{", """{ "unknownSection": { "a": "b" },"""))
    val invalid = check(workspace).issues.filter(_.code == I18nCode.I18nFileInvalid)
    assertEquals(invalid.map(_.path), List(path))
    sync(workspace): Unit
    assertEquals(workspace.read(path), valid)
  }

  test("a file that does not decode is reported and never replaced") {
    val workspace = freshWorkspace()
    workspace.write(path, "{ not json")
    val report = sync(workspace)
    assertEquals(report.changes, Nil)
    assertEquals(report.issues.map(_.code), List(I18nCode.I18nFileInvalid))
    assertEquals(workspace.read(path), Some("{ not json"))
  }

  test("an entry the contract no longer has is removed") {
    val workspace = freshWorkspace()
    sync(workspace): Unit
    val current = translationOf(workspace)
    val ghost = ContractKey.of("roles", "ghost", "title")
    workspace.write(
      path,
      ContractTranslation.encode(current.copy(entries = current.entries :+ (ghost -> Some("X"))))
    )
    val report = sync(workspace)
    assert(!translationOf(workspace).byPath.contains(ghost.render))
    assertEquals(report.issues.map(_.code).distinct, List(I18nCode.TranslationPending))
  }

  test("an entry the file lacks is an error, unless it is optional") {
    val workspace = freshWorkspace()
    val contract =
      ContractLoader.load(workspace).fold(_ => fail("the fixture is valid"), _.contract)
    val entries = TranslatableContractText.entries(contract)
    val optional = entry(ContractKey.of("diagrams", "flow", "mermaid"), "graph TD", false)
    def issuesFor(required: List[ContractEntry]) =
      ContractTranslationCheck.coverageIssues(workspace, required :+ optional, locale)
    assertEquals(issuesFor(Nil), Nil)
    sync(workspace): Unit
    val added = entry(ContractKey.of("roles", "added", "title"), "Added")
    val missing = issuesFor(entries :+ added).filter(_.severity == Severity.Error)
    assertEquals(missing.map(_.code), List(I18nCode.TranslationMissing))
    assert(missing.head.message.contains("roles.added.title"), missing.head.message)
  }

  test("a translation stays only while its English does") {
    val title = ContractKey.of("entities", "task", "title")
    val note = ContractKey.of("entities", "task", "description")
    val existing = ContractTranslation(
      locale,
      List(title -> Some("Tarefa"), note -> Some("Uma tarefa")),
      Map(title.render -> "Task", note.render -> "A task")
    )
    val entries = List(entry(title, "Task"), entry(note, "A task to do"))
    assertEquals(
      ContractTranslationSync.reconciled(entries, Some(existing), locale),
      ContractTranslation(
        locale,
        List(title -> Some("Tarefa"), note -> None),
        Map(title.render -> "Task", note.render -> "A task to do")
      )
    )
  }

  test("two entries on one path are an error, and the file is not written") {
    val workspace = freshWorkspace()
    val app = ContractKey.of("app")
    val (issues, changes) =
      ContractTranslationSync.run(workspace, List(entry(app, "A"), entry(app, "B")), locale)
    assertEquals(issues.map(_.code), List(I18nCode.I18nDuplicateKey))
    assert(issues.head.message.contains("app"), issues.head.message)
    assertEquals((changes, workspace.read(path)), (Nil, None))
  }
