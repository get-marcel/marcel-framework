package marcel.cli.report

import cats.syntax.traverse.*
import io.circe.{Json, JsonObject}
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.cli.naming.*
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** Shares the diagnostic code catalog fixture with other readers of the CLI's reports. */
class DiagnosticCodeSpec extends FunSuite:

  private val catalogFixture: Path =
    Path.of(".").toAbsolutePath.normalize.resolve("marcel-cli/test/fixtures/diagnostic-codes.json")

  test("the shared catalog maps exactly the wire names the CLI can emit to severity, sorted") {
    val catalog = decode[JsonObject](Files.readString(catalogFixture, StandardCharsets.UTF_8))
      .flatMap(_.toList.traverse((wireName, severity) => severity.as[Severity].map(wireName -> _)))
    val expected = DiagnosticCode.all.map(code => code.wireName -> code.severity).sortBy(_._1)
    assertEquals(catalog, Right(expected))
  }

  test("a code carries its severity, and a diagnostic takes the severity of its code") {
    assertEquals(DriftCode.UnownedExposedOperation.severity, Severity.Error)
    assertEquals(DriftCode.UnownedOperationDeclaration.severity, Severity.Warning)
    val diagnostic = Diagnostic(I18nCode.I18nPending, "i18n/pt-BR.json", "pending")
    assertEquals(diagnostic.severity, Severity.Warning)
    assertEquals(diagnostic.asJson.hcursor.get[String]("severity"), Right("warning"))
  }

  test("each wire name has one owning code") {
    val duplicated = DiagnosticCode.all.groupBy(_.wireName).collect {
      case (wireName, owners) if owners.sizeIs > 1 => wireName
    }
    assertEquals(duplicated.toList, Nil)
  }

  test("a wire name is its case name in UPPER_SNAKE_CASE") {
    assertEquals(ContractCode.UnknownEntityRef.wireName, "UNKNOWN_ENTITY_REF")
    assertEquals(ToolCode.ContractToolError.wireName, "CONTRACT_TOOL_ERROR")
  }

  test("every case name is capitalized words, so no acronym merges into the next word") {
    val CapitalizedWords = "([A-Z][a-z0-9]+)+".r
    val malformed = DiagnosticCode.all.map(_.toString).filterNot(CapitalizedWords.matches)
    assertEquals(malformed, Nil)
  }

  test("a digit stays in the word it follows") {
    assertEquals(I18nCode.I18nFileInvalid.wireName, "I18N_FILE_INVALID")
    assertEquals(I18nCode.I18nPlaceholderMismatch.wireName, "I18N_PLACEHOLDER_MISMATCH")
  }

  test("decoder names every accepted wire name when it meets an unknown one") {
    val decoder = CaseName.decoder(List(ToolCode.ContractToolError))(_.wireName)
    assertEquals(
      decoder.decodeJson(Json.fromString("CONTRACT_TOOL_ERROR")),
      Right(ToolCode.ContractToolError)
    )
    assertEquals(
      decoder.decodeJson(Json.fromString("NOPE")).left.map(_.message),
      Left("expected one of CONTRACT_TOOL_ERROR, got 'NOPE'")
    )
  }

  test("a diagnostic encodes its code by wire name and decodes it back") {
    val diagnostic = Diagnostic(DriftCode.ManagedCommentsOutOfSync, "shared/App.scala", "stale")
    val json = diagnostic.asJson
    assertEquals(json.hcursor.get[String]("code"), Right("MANAGED_COMMENTS_OUT_OF_SYNC"))
    assertEquals(json.as[Diagnostic], Right(diagnostic))
    assert(json.mapObject(_.add("code", "NOT_A_CODE".asJson)).as[Diagnostic].isLeft)
  }
