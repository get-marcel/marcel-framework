package marcel.cli.drift

import io.circe.parser.parse
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

final class WriteConstraintDriftSpec extends FunSuite:
  import ContractFixtures.BookingHours.document

  private val location = SourceLocation("jvm/services/BookingWriteConstraints.scala", 1)

  private val conformingApp = AppContractSnapshot(
    entities =
      List(ActualEntity("Booking", List(ActualField("startsAt", "Instant", "Instant")), location)),
    operations = List(
      ActualOperation(
        "CreateBookingCommand",
        OperationKind.Command,
        Nil,
        None,
        SpecAccess.Declared(ActualAccess.Authenticated),
        Some(location),
        location,
        location
      )
    ),
    registrations = List(ActualRegistration("CreateBookingCommand", location)),
    schemaLabels = List(ActualSchemaLabel("Booking", "bookings"))
  )

  private def constraint(
      errorCode: String,
      verbs: List[ContractMutationVerb] =
        List(ContractMutationVerb.Create, ContractMutationVerb.Update),
      isRegistered: Boolean = true
  ): ActualWriteConstraint =
    ActualWriteConstraint(
      "booking-hours",
      errorCode,
      "Booking",
      verbs,
      List("startsAt"),
      registered = isRegistered,
      location
    )

  private def drift(constraints: List[ActualWriteConstraint]): List[Diagnostic] =
    ContractDiff.compare(
      ContractFixtures.loadedContract(document),
      conformingApp.copy(writeConstraints = constraints)
    )

  test("contract diff blocks missing, mismatched and unregistered constraints") {
    def driftCodes(constraints: List[ActualWriteConstraint]): List[DiagnosticCode] =
      drift(constraints).map(_.code)
    assertEquals(driftCodes(List(constraint("OUTSIDE_BUSINESS_HOURS"))), Nil)
    assertEquals(driftCodes(Nil), List(DriftCode.MissingWriteConstraintDeclaration))
    assertEquals(
      driftCodes(List(constraint("WRONG"))),
      List(DriftCode.WriteConstraintMetadataMismatch)
    )
    assertEquals(
      driftCodes(List(constraint("OUTSIDE_BUSINESS_HOURS", isRegistered = false))),
      List(DriftCode.MissingWriteConstraintRegistration)
    )
  }

  test("verbs compare as a set and report in create, update, delete order") {
    def findings(verbs: List[ContractMutationVerb]) =
      drift(List(constraint("OUTSIDE_BUSINESS_HOURS", verbs)))
        .map(issue => (issue.code, issue.expected, issue.actual))
    assertEquals(findings(List(ContractMutationVerb.Update, ContractMutationVerb.Create)), Nil)
    def payload(verbs: String) =
      parse(s"""["OUTSIDE_BUSINESS_HOURS","Booking",$verbs,["startsAt"]]""").toOption
    assertEquals(
      findings(
        List(ContractMutationVerb.Update, ContractMutationVerb.Delete, ContractMutationVerb.Create)
      ),
      List(
        (
          DriftCode.WriteConstraintMetadataMismatch,
          payload("""["create","update"]"""),
          payload("""["create","update","delete"]""")
        )
      )
    )
  }
