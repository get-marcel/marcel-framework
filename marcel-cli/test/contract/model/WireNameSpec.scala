package marcel.cli.contract.model

import io.circe.syntax.*
import munit.FunSuite

/** Pins wire names to the runtime's single trailing-dollar removal rule. */
class WireNameSpec extends FunSuite:

  test("a spec object's wire name is its own name, suffix included") {
    // Keep the spec object's suffix in its wire name.
    assertEquals(WireName.ofSpecObject("LookupAppointmentQuery"), "LookupAppointmentQuery")
    assertEquals(WireName.ofSpecObject("CreateBookingCommand"), "CreateBookingCommand")
  }

  test("the module class's trailing `$` is stripped, exactly like getSimpleName's") {
    // TASTy module classes carry the runtime's trailing `$`.
    assertEquals(WireName.ofSpecObject("LookupAppointmentQuery$"), "LookupAppointmentQuery")
    assertEquals(WireName.ofSpecObject("CreateBookingCommand$"), "CreateBookingCommand")
  }

  test("only ONE trailing `$` goes, and none anywhere else") {
    // Strip one trailing `$`; preserve internal and repeated markers.
    assertEquals(WireName.ofSpecObject("WeirdCommand$$"), "WeirdCommand$")
    assertEquals(WireName.ofSpecObject("Weird$Command"), "Weird$Command")
  }

  test("no suffix is trimmed and no case is changed") {
    // Preserve suffix and case; dispatch names are not normalized.
    assertEquals(WireName.ofSpecObject("CreateBookingCommand"), "CreateBookingCommand")
    assertNotEquals(WireName.ofSpecObject("CreateBookingCommand"), "CreateBooking")
    assertNotEquals(WireName.ofSpecObject("LookupAppointmentQuery"), "LookupAppointment")
  }

  test("with no `name` member the card reports the derived name") {
    assertEquals(
      WireName.of("LookupAppointmentQuery$", None),
      SpecWireName.Known("LookupAppointmentQuery", WireNameOrigin.Derived)
    )
  }

  test("a spec that overrides `name` with a literal reports the literal, marked declared") {
    assertEquals(
      WireName.of(
        "PlaceOrderCommand$",
        Some(SpecNameDeclaration.Literal("PlaceOrderCommand", "place-order"))
      ),
      SpecWireName.Known("place-order", WireNameOrigin.Declared)
    )
  }

  test("a `name` override the compiler did not fold is reported as unknown, never guessed") {
    // An uninspectable override must not fall back to the derived name.
    assertEquals(
      WireName
        .of("PlaceOrderCommand$", Some(SpecNameDeclaration.Uninspectable("PlaceOrderCommand"))),
      SpecWireName.Uninspectable("PlaceOrderCommand")
    )
  }

  test("operation kinds round-trip through the snapshot discriminant and nothing else") {
    assertEquals(OperationKind.Command.asJson, "command".asJson)
    assertEquals(OperationKind.ExternalQuery.asJson, "external-query".asJson)
    assertEquals("command".asJson.as[OperationKind], Right(OperationKind.Command))
    assertEquals("external-query".asJson.as[OperationKind], Right(OperationKind.ExternalQuery))
    assertEquals(OperationKind.LiveQuery.asJson, "live-query".asJson)
    assertEquals("live-query".asJson.as[OperationKind], Right(OperationKind.LiveQuery))
    assert("Command".asJson.as[OperationKind].isLeft)
    assert("effect".asJson.as[OperationKind].isLeft)
    assert("query".asJson.as[OperationKind].isLeft)
  }

  test("each operation kind is the use-case type of the same spelling") {
    assertEquals(OperationKind.Command.useCaseType, UseCase.Type.Command)
    assertEquals(OperationKind.ExternalQuery.useCaseType, UseCase.Type.ExternalQuery)
    assertEquals(OperationKind.LiveQuery.useCaseType, UseCase.Type.LiveQuery)
    OperationKind.values.foreach(kind => assertEquals(kind.useCaseType.wireName, kind.wireName))
  }

  test("a wire name round-trips through JSON with its origin intact") {
    val derived: SpecWireName = SpecWireName.Known("LookupAppointmentQuery", WireNameOrigin.Derived)
    val declared: SpecWireName = SpecWireName.Known("place-order", WireNameOrigin.Declared)
    val unknown: SpecWireName = SpecWireName.Uninspectable("PlaceOrderCommand")
    List(derived, declared, unknown).foreach { value =>
      assertEquals(value.asJson.as[SpecWireName], Right(value))
    }
    // JSON preserves whether the name was derived, declared, or unknown.
    assertEquals(derived.asJson.hcursor.get[String]("origin"), Right("derived"))
    assertEquals(declared.asJson.hcursor.get[String]("origin"), Right("declared"))
    assertEquals(unknown.asJson.hcursor.get[String]("kind"), Right("uninspectable"))
  }
