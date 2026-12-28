package marcel.cli.report

import io.circe.Json
import io.circe.syntax.*
import munit.FunSuite

class ContractReportRenderingSpec extends FunSuite:

  private val routeMismatch = Diagnostic(
    DriftCode.RouteMismatch,
    "pages.ranking",
    "RankingPage has a different literal route",
    expected = Some("/classificacao".asJson),
    actual = Some("/ranking".asJson),
    source = Some(SourceLocation("js/App.scala", 43))
  )

  test("a diagnostic with expected and actual renders both as compact JSON under its headline") {
    val report = ContractReport(status = ReportStatus.Conflict, issues = List(routeMismatch))
    assertEquals(
      report.renderHuman(ReportSubject.PublishGate),
      List(
        "Publish gate: blocked.",
        "  [error] ROUTE_MISMATCH pages.ranking: RankingPage has a different literal route (js/App.scala:43)",
        "      expected: \"/classificacao\"  actual: \"/ranking\""
      ).mkString("\n")
    )
  }

  test("a diagnostic with only one side renders only that side") {
    val onlyActual = routeMismatch.copy(expected = None)
    val report = ContractReport(status = ReportStatus.Conflict, issues = List(onlyActual))
    assert(
      report.renderHuman(ReportSubject.PublishGate).endsWith("\n      actual: \"/ranking\""),
      report.renderHuman(ReportSubject.PublishGate)
    )
  }

  test("a diagnostic without expected or actual adds no comparison line") {
    val report = ContractReport(
      status = ReportStatus.Conflict,
      issues = List(
        Diagnostic(
          DriftCode.MissingNavigationDeclaration,
          "pages.ranking",
          "RankingPage is missing"
        )
      )
    )
    assertEquals(
      report.renderHuman(ReportSubject.PublishGate),
      "Publish gate: blocked.\n  [error] MISSING_NAVIGATION_DECLARATION pages.ranking: RankingPage is missing"
    )
  }

  test("a hint renders on its own line under the diagnostic") {
    val hinted = Diagnostic(
      DriftCode.ManagedCommentsOutOfSync,
      "shared/App.scala",
      "managed AppContract comments are stale",
      hint = Some("Run marcel app scaffold to refresh JSON-owned comments.")
    )
    val report = ContractReport(status = ReportStatus.Conflict, issues = List(hinted))
    assert(
      report
        .renderHuman(ReportSubject.PublishGate)
        .endsWith(
          "\n      hint: Run marcel app scaffold to refresh JSON-owned comments."
        ),
      report.renderHuman(ReportSubject.PublishGate)
    )
  }

  test("a long comparison value is truncated rather than flooding the report") {
    val longValue = Json.arr((1 to 200).map(index => s"entity-$index".asJson)*)
    val report = ContractReport(
      status = ReportStatus.Conflict,
      issues = List(routeMismatch.copy(expected = Some(longValue), actual = None))
    )
    val comparison = report.renderHuman(ReportSubject.PublishGate).linesIterator.toList.last
    assert(comparison.startsWith("      expected: [\"entity-1\""), comparison)
    assert(comparison.endsWith("…"), comparison)
    assert(comparison.length < 400, comparison)
  }

  test("a compile error renders the tail of the compiler output") {
    val compilerOutput =
      ((1 to 100).map(index => s"line-$index") :+ "" :+ "Compilation failed").mkString("\n")
    val report = ContractReport(
      status = ReportStatus.CompileError,
      issues =
        List(Diagnostic(InspectionCode.ContractCompileFailed, "jvm", "jvm compilation failed")),
      compilerOutput = Some(compilerOutput)
    )
    val rendered = report.renderHuman(ReportSubject.PublishGate)
    assert(
      rendered.startsWith(
        "Publish gate: Scala compilation failed before inspection.\n" +
          "  [error] CONTRACT_COMPILE_FAILED jvm: jvm compilation failed\n" +
          "  compiler output:\n"
      ),
      rendered
    )
    assert(rendered.endsWith("    line-100\n    Compilation failed"), rendered)
    assert(rendered.contains("    line-42\n"), rendered)
    assert(!rendered.contains("    line-41\n"), rendered)
  }

  test("an empty compiler output adds nothing") {
    val report = ContractReport(status = ReportStatus.CompileError, compilerOutput = Some("\n  \n"))
    assertEquals(
      report.renderHuman(ReportSubject.PublishGate),
      "Publish gate: Scala compilation failed before inspection."
    )
  }

  test("a page that does not compile is not reported as an inspection") {
    assertEquals(
      ContractReport(status = ReportStatus.CompileError).renderHuman(ReportSubject.Bundle),
      "Page bundle: the page does not compile or link."
    )
  }

  test("the JSON report has no snapshot field") {
    val report = ContractReport(status = ReportStatus.Clean)
    assertEquals(report.asJson.hcursor.downField("actual").focus, None)
  }

  test("a changed report with blocking findings says so in its headline") {
    val scaffold = FileChange("shared/App.scala", FileChangeKind.Scaffold)
    val blocked = ContractReport.from(None, List(routeMismatch), changes = List(scaffold))
    val blockedText = blocked.renderHuman(ReportSubject.Scaffold)
    assert(
      blockedText.startsWith("Scaffold: changed files with blocking findings."),
      blockedText
    )
    val unblocked = ContractReport.from(None, Nil, changes = List(scaffold))
    val unblockedText = unblocked.renderHuman(ReportSubject.Scaffold)
    assert(unblockedText.startsWith("Scaffold: changed files.\n"), unblockedText)
  }

  test("a scaffold report never reads as the gate, and always points at app verify") {
    val clean = ContractReport.from(None, Nil).renderHuman(ReportSubject.Scaffold)
    assertEquals(
      clean,
      "Scaffold: nothing to write.\n" +
        "Scaffolding is not the publish gate: run `marcel app verify` before finishing."
    )
    assert(!clean.contains("synchronized"), clean)
  }

  test("a scaffold that could not run does not point at app verify") {
    List(
      ContractReport.invalid(Nil),
      ContractReport(status = ReportStatus.CompileError),
      ContractReport.toolError("boom")
    ).foreach { failed =>
      val text = failed.renderHuman(ReportSubject.Scaffold)
      assert(!text.contains("marcel app verify"), text)
    }
  }

  test("each clean command says what its own verdict means") {
    val clean = ContractReport.from(None, Nil)
    assertEquals(clean.renderHuman(ReportSubject.Contract), "Contract: valid.")
    assertEquals(clean.renderHuman(ReportSubject.PublishGate), "Publish gate: passed.")
    assertEquals(clean.renderHuman(ReportSubject.Translations), "Translations: up to date.")
  }

  test("report enums spell their wire values in kebab case") {
    FileChangeKind.values.foreach(kind => assertEquals(kind.asJson.as[FileChangeKind], Right(kind)))
    assertEquals(FileChangeKind.I18nCreated.asJson.noSpaces, "\"i18n-created\"")
    assert(Json.fromString("invalid_contract").as[ReportStatus].isLeft)
    assertEquals(Severity.Warning.wireName, "warning")
  }
