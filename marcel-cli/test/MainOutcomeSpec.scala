package marcel.cli

import io.circe.parser.{decode, parse}
import io.circe.syntax.*
import marcel.cli.cloud.{CloudFailure, CloudResult, CreatedToken}
import marcel.cli.inspection.inventory.{ActualSchemaLabel, AppContractSnapshot}
import marcel.cli.Main.Outcome
import marcel.cli.report.{ContractReport, ReportStatus, ReportSubject}
import munit.FunSuite

class MainOutcomeSpec extends FunSuite:

  private val snapshot =
    AppContractSnapshot(schemaLabels = List(ActualSchemaLabel("Lead", "leads")))

  test("app snapshot answers the snapshot itself, as JSON in both modes") {
    val outcome = Outcome.Snapshot(snapshot)
    assertEquals(outcome.render(isJson = true), snapshot.asJson.spaces2)
    assertEquals(outcome.render(isJson = false), snapshot.asJson.spaces2)
    assertEquals(
      parse(outcome.render(isJson = true)).flatMap(_.as[AppContractSnapshot]),
      Right(snapshot)
    )
    assertEquals(
      snapshot.asJson.hcursor.get[List[String]]("schemaEntities"),
      Right(List("Lead"))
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

  test("a new Marcel Cloud token is alone in the output that a script reads") {
    val answer =
      """{"token":{"id":"t1","name":"ci","grant":{"kind":"account"},"expiresAt":0},
         "secret":"mrcl_new"}"""
    val outcome =
      decode[CreatedToken](answer).map(CloudResult.TokenCreated(_)).map(Outcome.Cloud(_))
    assertEquals(outcome.map(_.render(isJson = false)), Right("mrcl_new"))
    assertEquals(outcome.map(_.exitCode), Right(0))
  }

  test("a Marcel Cloud failure keeps its own exit code") {
    val refusal = Outcome.CloudRefusal(CloudFailure.NotSignedIn)
    assertEquals(refusal.render(isJson = false), "You are not signed in. Run: marcel login")
    assertEquals(refusal.exitCode, 8)
  }
