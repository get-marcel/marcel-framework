package marcel.cli.report

import munit.FunSuite

class ContractReportStatusSpec extends FunSuite:

  private val error = Diagnostic(DriftCode.AccessMismatch, "domains[0].cases[0].access", "differs")
  private val warning =
    Diagnostic(DriftCode.UninspectableLifecycleAccess, "model", "review")
  private val scaffold = FileChange("shared/App.scala", FileChangeKind.Scaffold, List("Slot"))
  private val hash = ContractHash.of("{}")

  test("a report with nothing to act on is clean, even with warnings") {
    val report = ContractReport.from(Some(hash), List(warning))
    assertEquals(report.status, ReportStatus.Clean)
    assertEquals(report.contractHash, Some(hash))
  }

  test("an error finding or a pending scaffold is a conflict") {
    assertEquals(ContractReport.from(None, List(error)).status, ReportStatus.Conflict)
    assertEquals(
      ContractReport.from(None, Nil, pending = List("Slot")).status,
      ReportStatus.Conflict
    )
  }

  test("written changes make the report changed whatever it found") {
    val report = ContractReport.from(None, List(error), changes = List(scaffold))
    assertEquals(report.status, ReportStatus.Changed)
    assertEquals(report.exitCode, 2)
  }

  test("a validated contract is invalid only when it has an error") {
    assertEquals(ContractReport.validated(hash, List(warning)).status, ReportStatus.Clean)
    assertEquals(
      ContractReport.validated(hash, List(warning, error)).status,
      ReportStatus.InvalidContract
    )
  }

  test("findings added later re-derive a sync verdict") {
    val changed = ContractReport.from(None, Nil, changes = List(scaffold))
    assertEquals(changed.withIssues(List(error)).status, ReportStatus.Changed)
    val clean = ContractReport.from(None, Nil)
    assertEquals(clean.withIssues(List(error)).status, ReportStatus.Conflict)
    assertEquals(clean.withIssues(List(warning)).status, ReportStatus.Clean)
    assertEquals(clean.withIssues(List(warning)).exitCode, 0)
  }

  test("an amended sync verdict is re-derived from the amended findings") {
    val diverged = ContractReport.from(None, List(error))
    val amended = diverged.amend(_.copy(changes = List(scaffold)))
    assertEquals(amended.status, ReportStatus.Changed)
    val compileError = ContractReport(status = ReportStatus.CompileError)
    assertEquals(
      compileError.amend(_.copy(changes = List(scaffold))).status,
      ReportStatus.CompileError
    )
  }

  test("findings added later never mask a failure verdict") {
    val invalid = ContractReport.invalid(List(error))
    assertEquals(invalid.withIssues(List(warning)).status, ReportStatus.InvalidContract)
    assertEquals(invalid.withIssues(List(warning)).issues, List(error, warning))
  }

  test("any error-severity finding counts as an error") {
    assert(Diagnostic.hasError(List(warning, error)))
    assert(!Diagnostic.hasError(List(warning)))
    assert(!Diagnostic.hasError(Nil))
  }

  test("firstPerSite keeps each code's first finding per source, by file, line then code") {
    def at(code: DiagnosticCode, file: String, line: Int, message: String): Diagnostic =
      Diagnostic(code, file, message, source = Some(SourceLocation(file, line)))
    val leak = InspectionCode.FrontendHatchLeak
    val access = InspectionCode.FrontendHatchPublicMember
    assertEquals(
      Diagnostic
        .firstPerSite(
          List(
            at(access, "js/b.scala", 3, "later code"),
            at(leak, "js/b.scala", 3, "first"),
            at(leak, "js/b.scala", 3, "repeat"),
            at(leak, "js/a.scala", 9, "earlier file"),
            at(leak, "js/b.scala", 1, "earlier line")
          )
        )
        .map(_.message),
      List("earlier file", "earlier line", "first", "later code")
    )
  }
