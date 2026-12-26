package marcel.cli.report

import io.circe.syntax.*
import munit.FunSuite

/** Tool failures stay distinct in the CLI report and exit code. */
class ContractReportToolErrorSpec extends FunSuite:

  private val report = ContractReport.toolError("workspace not found: /apps/missing")

  test("toolError reports the tool-error status with the message as its single diagnostic") {
    assertEquals(report.status, ReportStatus.ToolError)
    assertEquals(
      report.issues,
      List(Diagnostic(ToolCode.ContractToolError, "", "workspace not found: /apps/missing"))
    )
  }

  test("the diagnostic is an error, pathless, and carries no source location") {
    val diagnostic = report.issues match
      case single :: Nil => single
      case other => fail(s"expected exactly one diagnostic, got $other")
    assertEquals(diagnostic.severity, Severity.Error)
    assertEquals(diagnostic.path, "")
    assertEquals(diagnostic.hint, None)
    assertEquals(diagnostic.source, None)
  }

  test("toolError carries no contract hash, changes, pending items or compiler output") {
    assertEquals(report.contractHash, None)
    assertEquals(report.changes, Nil)
    assertEquals(report.pending, Nil)
    assertEquals(report.compilerOutput, None)
  }

  test("toolError blocks and exits 4, distinct from an invalid contract's 2") {
    assert(report.isBlocking)
    assertEquals(report.exitCode, 4)
    assertEquals(ContractReport.invalid(report.issues).exitCode, 2)
  }

  test("toolError renders the human report as its heading plus the message") {
    assertEquals(
      report.renderHuman(ReportSubject.PublishGate),
      "Publish gate: tooling failed.\n  [error] CONTRACT_TOOL_ERROR workspace not found: /apps/missing"
    )
  }

  test("toolError serializes its status, issue code and issue message") {
    val json = report.asJson
    assertEquals(json.hcursor.get[String]("status"), Right("tool-error"))
    assertEquals(
      json.hcursor.downField("issues").downArray.get[String]("code"),
      Right("CONTRACT_TOOL_ERROR")
    )
    assertEquals(
      json.hcursor.downField("issues").downArray.get[String]("message"),
      Right("workspace not found: /apps/missing")
    )
  }

  test("toolError keeps an empty message rather than inventing one") {
    val empty = ContractReport.toolError("")
    assertEquals(empty.issues.map(_.message), List(""))
    assertEquals(empty.exitCode, 4)
  }
