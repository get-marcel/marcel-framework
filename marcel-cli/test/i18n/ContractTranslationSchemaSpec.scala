package marcel.cli.i18n

import com.networknt.schema.{InputFormat, SchemaRegistry}
import com.networknt.schema.dialect.Dialects
import marcel.cli.contract.load.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.i18n.Locale
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import scala.jdk.CollectionConverters.*

/** Covers translation schema validation and flat/nested round-tripping. */
class ContractTranslationSchemaSpec extends FunSuite:

  private val repository: Path = Path.of(".").toAbsolutePath.normalize

  private lazy val schema =
    SchemaRegistry
      .withDialect(Dialects.getDraft202012())
      .getSchema(
        Files.readString(
          repository.resolve("framework/contract/app-contract-translation.schema.json"),
          StandardCharsets.UTF_8
        ),
        InputFormat.JSON
      )

  private def errorsOf(raw: String): List[String] =
    schema.validate(raw, InputFormat.JSON).asScala.toList.map(_.getMessage)

  test("the skeleton's empty contract translation file validates") {
    val raw = Files.readString(
      repository.resolve("framework/.skeleton/.studio/app-contract.pt-BR.json"),
      StandardCharsets.UTF_8
    )
    assertEquals(errorsOf(raw), Nil)
  }

  test("transition action titles translate under their entity without machine fields") {
    val raw = """{"schemaVersion":1,"locale":"pt-BR",
      "entities":{"booking":{"transitions":{"cancel":{"title":"Cancelar agendamento"}}}}}"""
    assertEquals(errorsOf(raw), Nil)
    val decoded = ContractTranslation.decode(raw).fold(failure => fail(failure.render), identity)
    assertEquals(
      decoded.entries,
      List(
        ContractKey.of("entities", "booking", "transitions", "cancel", "title") -> Some(
          "Cancelar agendamento"
        )
      )
    )
    assert(errorsOf(raw.replace("\"title\"", "\"ref\"")).nonEmpty)
  }

  test("a fully scaffolded contract translation file validates, nulls included") {
    val raw = """{
      "schemaVersion": 1,
      "locale": "pt-BR",
      "sourceTexts": { "app": "Barbershop" },
      "app": "Agenda da Barbearia",
      "description": null,
      "entities": { "booking": { "title": "Agendamento", "description": null,
        "fields": { "startAt": { "label": "Início", "type": { "description": null } } } } },
      "enums": { "booking-status": { "title": "Status", "values": { "confirmed": { "title": "Confirmado" } } } },
      "roles": { "admin": { "title": "Administrador", "description": "Gerencia tudo" } },
      "useCases": { "book": { "title": "Agendar", "precondition": null,
        "args": { "when": { "label": "Quando" } }, "result": { "description": null } } },
      "rules": { "no-overlap": { "title": "Sem sobreposição", "description": null } },
      "temporalRules": { "remind": { "title": "Lembrete", "description": null,
        "steps": { "first": { "title": "Primeiro", "emissions": { "Ping": { "description": null } } } } } },
      "diagrams": { "flow": { "title": "Fluxo", "description": null, "mermaid": null } },
      "domains": { "agenda": { "title": "Agenda", "description": null } }
    }"""
    assertEquals(errorsOf(raw), Nil)
  }

  test("a machine field, a wrong schemaVersion and a non-text leaf are all rejected") {
    assert(errorsOf("""{"schemaVersion": 1, "locale": "pt-BR",
      "entities": { "booking": { "id": "booking" } } }""").nonEmpty)
    assert(errorsOf("""{"schemaVersion": 2, "locale": "pt-BR"}""").nonEmpty)
    assert(errorsOf("""{"schemaVersion": 1, "locale": "pt-BR", "app": 42}""").nonEmpty)
    assert(
      errorsOf("""{"schemaVersion": 1, "locale": "pt-BR", "sourceTexts": {"app": 42}}""").nonEmpty
    )
    assert(errorsOf("""{"locale": "pt-BR"}""").nonEmpty)
    assert(errorsOf("""{"schemaVersion": 1, "locale": "pt-BR", "unknown": {}}""").nonEmpty)
  }

  test("the flat/nested round-trip preserves order, nulls and nesting") {
    val entries = List(
      ContractKey.of("app") -> Some("Agenda"),
      ContractKey.of("entities", "booking", "title") -> Some("Agendamento"),
      ContractKey.of("entities", "booking", "fields", "startAt", "label") -> None
    )
    val rendered = ContractTranslation.encode(
      ContractTranslation(Locale.PtBr, entries, Map("app" -> "Barbershop"))
    )
    assertEquals(errorsOf(rendered), Nil)
    val decoded =
      ContractTranslation.decode(rendered).fold(failure => fail(failure.render), identity)
    assertEquals(decoded.locale, Locale.PtBr)
    assertEquals(decoded.entries, entries)
    assertEquals(decoded.sourceTexts, Map("app" -> "Barbershop"))
  }

  /** Root `$schema` describes the file, not a translatable contract entry. */
  test("a legacy root $schema annotation is file metadata, not a contractEntries entry") {
    val raw = """{"$schema": "https://marcel.dev/contract/use-cases-translation-v1.json",
      "schemaVersion": 1, "locale": "pt-BR", "app": "Agenda"}"""
    assertEquals(errorsOf(raw), Nil)
    val decoded = ContractTranslation.decode(raw).fold(failure => fail(failure.render), identity)
    assertEquals(decoded.entries, List(ContractKey.of("app") -> Some("Agenda")))
  }

  test("a malformed translation file decodes to a named reason rather than a partial result") {
    assert(ContractTranslation.decode("not json").isLeft)
    assert(ContractTranslation.decode("""{"locale": "pt-BR"}""").isLeft)
    assert(ContractTranslation.decode("""{"schemaVersion": 1}""").isLeft)
    assert(ContractTranslation.decode("""{"schemaVersion": 1, "locale": "zz"}""").isLeft)
    assert(
      ContractTranslation.decode("""{"schemaVersion": 1, "locale": "pt-BR", "app": 3}""").isLeft
    )
    assert(
      ContractTranslation
        .decode("""{"schemaVersion": 1, "locale": "pt-BR", "sourceTexts": null}""")
        .isLeft
    )
  }

  test("a malformed nested leaf reports its contract path") {
    val decoded = ContractTranslation.decode(
      """{"schemaVersion":1,"locale":"pt-BR","entities":{"lead":{"title":3}}}"""
    )
    decoded match
      case Left(I18nFailure.UnexpectedShape(_, detail)) =>
        assert(detail.contains("title"), clues(detail))
        assert(detail.contains("lead"), clues(detail))
      case other => fail(s"expected a shape failure, got $other")
  }

  private def contractWorkspace(): WorkspaceLayout =
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-translation-rule"))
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

  private def translationFileOf(workspace: WorkspaceLayout): Path =
    workspace.resolve(WorkspaceLayout.appContractTranslationFile(Locale.PtBr))

  private def contractOf(workspace: WorkspaceLayout): Contract =
    ContractLoader.load(workspace) match
      case Left(rejected) => fail(rejected.report.issues.mkString("\n"))
      case Right(loaded) => loaded.contract

  test(
    "an app with no translation file at all reports nothing — that is marcel i18n check's job"
  ) {
    val workspace = contractWorkspace()
    val issues =
      ContractTranslationCheck.diagnostics(workspace, contractOf(workspace))
    assertEquals(issues, Nil)
  }

  /** A fresh skeleton without entries must pass validation before sync. */
  test("the skeleton's empty translation file reads as never-synced, not as all-missing entries") {
    val workspace = contractWorkspace()
    val contract = contractOf(workspace)
    Files.copy(
      repository.resolve("framework/.skeleton/.studio/app-contract.pt-BR.json"),
      translationFileOf(workspace),
      StandardCopyOption.REPLACE_EXISTING
    )
    assertEquals(
      ContractTranslationCheck.diagnostics(workspace, contract),
      Nil
    )
  }

  /** Null leaves warn; files without translations remain opt-in. */
  test("a null leaf is TRANSLATION_PENDING, and an all-null translation file engages no rule") {
    val workspace = contractWorkspace()
    val contract = contractOf(workspace)
    val contractEntries = TranslatableContractText.entries(contract)
    val appContractTranslationFile = translationFileOf(workspace)

    Files.writeString(
      appContractTranslationFile,
      ContractTranslation.encode(
        ContractTranslation(Locale.PtBr, contractEntries.map(entry => entry.path -> None))
      ),
      StandardCharsets.UTF_8
    )
    assertEquals(ContractTranslationCheck.diagnostics(workspace, contract), Nil)

    val onePending = contractEntries.zipWithIndex.map { (entry, index) =>
      entry.path -> Option.when(index > 0)(s"pt:${entry.english}")
    }
    val sourceTexts = contractEntries.map(entry => entry.path.render -> entry.english).toMap
    Files.writeString(
      appContractTranslationFile,
      ContractTranslation.encode(ContractTranslation(Locale.PtBr, onePending, sourceTexts)),
      StandardCharsets.UTF_8
    )
    val pending = ContractTranslationCheck.diagnostics(workspace, contract)
    assertEquals(pending.map(_.code), List(I18nCode.TranslationPending), clues(pending))
    assertEquals(pending.head.severity, Severity.Warning)
  }

  test("a translation file that lost an entry is TRANSLATION_MISSING, an extra one is an orphan") {
    val workspace = contractWorkspace()
    val contract = contractOf(workspace)
    val contractEntries = TranslatableContractText.entries(contract)
    val complete = contractEntries.map(entry => entry.path -> Some(s"pt:${entry.english}"))
    val sourceTexts = contractEntries.map(entry => entry.path.render -> entry.english).toMap
    val appContractTranslationFile = translationFileOf(workspace)

    Files.writeString(
      appContractTranslationFile,
      ContractTranslation.encode(ContractTranslation(Locale.PtBr, complete, sourceTexts)),
      StandardCharsets.UTF_8
    )
    assertEquals(ContractTranslationCheck.diagnostics(workspace, contract), Nil)

    Files.writeString(
      appContractTranslationFile,
      ContractTranslation.encode(
        ContractTranslation(Locale.PtBr, complete.drop(1), sourceTexts)
      ),
      StandardCharsets.UTF_8
    )
    val missing = ContractTranslationCheck.diagnostics(workspace, contract)
    assertEquals(missing.map(_.code), List(I18nCode.TranslationMissing))
    assertEquals(missing.head.severity, Severity.Error)

    Files.writeString(
      appContractTranslationFile,
      ContractTranslation.encode(
        ContractTranslation(
          Locale.PtBr,
          complete :+ (ContractKey.of("roles", "ghost", "title") -> Some("Fantasma")),
          sourceTexts
        )
      ),
      StandardCharsets.UTF_8
    )
    val orphan = ContractTranslationCheck.diagnostics(workspace, contract)
    assertEquals(orphan.map(_.code), List(I18nCode.TranslationOrphan))
    assertEquals(orphan.head.severity, Severity.Warning)
  }
