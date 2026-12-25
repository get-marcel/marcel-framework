package marcel.cli

import io.circe.parser.parse
import io.circe.syntax.*
import marcel.cli.inspection.inventory.AppContractSnapshot
import marcel.cli.Main.Outcome
import marcel.cli.report.{ContractReport, ReportStatus, ReportSubject}
import munit.FunSuite

class MainOutcomeSpec extends FunSuite:

  private val snapshot = AppContractSnapshot(schemaEntities = List("Lead"))

  test("app snapshot answers the snapshot itself, as JSON in both modes") {
    val outcome = Outcome.Snapshot(snapshot)
    assertEquals(outcome.render(isJson = true), snapshot.asJson.spaces2)
    assertEquals(outcome.render(isJson = false), snapshot.asJson.spaces2)
    assertEquals(
      parse(outcome.render(isJson = true)).flatMap(_.as[AppContractSnapshot]),
      Right(snapshot)
    )
  }

  test("a snapshot exits 0") {
    assertEquals(Outcome.Snapshot(snapshot).exitCode, 0)
  }

  test("a failed inspection still answers the shared report and its exit code") {
    val failure =
      Outcome.Report(ContractReport(status = ReportStatus.CompileError), ReportSubject.Snapshot)
    assertEquals(failure.exitCode, 3)
  }
