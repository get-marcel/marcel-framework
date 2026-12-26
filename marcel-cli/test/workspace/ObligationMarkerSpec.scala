package marcel.cli.workspace

import io.circe.parser.decode
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** Shares the marker label fixture with other readers of the markers. */
class ObligationMarkerSpec extends FunSuite:
  private val labelsFixture: Path =
    Path
      .of(".")
      .toAbsolutePath
      .normalize
      .resolve("marcel-cli/test/fixtures/obligation-markers.json")

  test("the shared fixture lists exactly the marker labels, sorted") {
    assertEquals(
      decode[List[String]](Files.readString(labelsFixture, StandardCharsets.UTF_8)),
      Right(ObligationMarker.Kind.values.toList.map(_.label).sorted)
    )
  }

  test("render spells a comment line that parse reads back") {
    val markers = List(
      ObligationMarker.pending("test:create-ticket"),
      ObligationMarker.contractTest("ticket.lifecycle.finish"),
      ObligationMarker.lifecycle("Ticket"),
      ObligationMarker.ownership("ticket.lifecycle.finish (TicketFinishCommand)")
    )
    assertEquals(markers.map(_.render).map(ObligationMarker.parse), markers.map(Some(_)))
    assertEquals(markers.head.render, "// marcel-pending: test:create-ticket")
  }

  test("parse tolerates indentation and spacing but needs a comment and a subject") {
    assertEquals(
      ObligationMarker.parse("    //marcel-contract-test:  create-ticket  "),
      Some(ObligationMarker.contractTest("create-ticket"))
    )
    assertEquals(ObligationMarker.parse("val x = 1 // marcel-pending: Lead"), None)
    assertEquals(ObligationMarker.parse("// marcel-pending:"), None)
    assertEquals(ObligationMarker.parse("// marcel-pendings: Lead"), None)
    assertEquals(ObligationMarker.parse("// a note"), None)
  }

  test("a marker without a subject cannot be built") {
    intercept[IllegalArgumentException](ObligationMarker.pending(""))
    intercept[IllegalArgumentException](ObligationMarker.contractTest(" padded "))
  }

  test("transition obligations and pending test names share one spelling") {
    assertEquals(
      ObligationMarker.transitionObligationId("ticket", "finish"),
      "ticket.lifecycle.finish"
    )
    assertEquals(ObligationMarker.pendingTestName("create-ticket"), "PENDING create-ticket")
  }
