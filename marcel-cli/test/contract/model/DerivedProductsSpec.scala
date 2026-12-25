package marcel.cli.contract.model

import cats.data.NonEmptyList
import marcel.cli.contract.ContractFixtures
import munit.FunSuite

/** Covers contract-position names for anonymous object shapes. */
final class DerivedProductsSpec extends FunSuite:
  import ContractFixtures.DerivedNameShapes.*

  test("operationStem drops the role suffix and leaves a bare ref alone") {
    assertEquals(DerivedProducts.operationStem("GetAvailableSlotsQuery"), "GetAvailableSlots")
    assertEquals(DerivedProducts.operationStem("BookAppointmentCommand"), "BookAppointment")
    assertEquals(DerivedProducts.operationStem("Lookup"), "Lookup")
  }

  test("handlerName drops one operation suffix and appends Handler") {
    assertEquals(
      DerivedProducts.handlerName("CreateProfessionalServiceCommand"),
      "CreateProfessionalServiceHandler"
    )
    assertEquals(
      DerivedProducts.handlerName("ListProfessionalServicesQuery"),
      "ListProfessionalServicesHandler"
    )
    assertEquals(DerivedProducts.handlerName("Archive"), "ArchiveHandler")
  }

  test("generated handlers name every operation and each transition no command drives") {
    assertEquals(
      DerivedProducts.generatedHandlers(ContractFixtures.valid),
      Map(
        "CancelFlowHandler" -> "the handler of use case cancel-flow",
        "ClientCancelHandler" -> "the handler of use case client-cancel",
        "StaffCancelHandler" -> "the handler of use case staff-cancel",
        "BatchCancelHandler" -> "the handler of use case batch-cancel",
        "CloseOutHandler" -> "the handler of use case close-out",
        "OpenInvoiceHandler" -> "the handler of use case open-invoice",
        "InvoiceVoidHandler" -> "the handler of transition invoice.void"
      )
    )
  }

  test("an object result is named <Operation>Result") {
    assertEquals(
      DerivedProducts.resultRoot(query("LookupAppointmentQuery", slot)),
      "LookupAppointmentResult"
    )
  }

  test("a list result names its ELEMENT <Operation>Item") {
    assertEquals(
      DerivedProducts.resultRoot(query("GetAvailableSlotsQuery", ValueShape.ListOf(slot))),
      "GetAvailableSlotsItem"
    )
  }

  test("a list of lists still names one element type") {
    val useCase = query("GetAvailableSlotsQuery", ValueShape.ListOf(ValueShape.ListOf(slot)))
    assertEquals(DerivedProducts.resultRoot(useCase), "GetAvailableSlotsItem")
    assertEquals(DerivedProducts.ofOperation(useCase).map(_.name), List("GetAvailableSlotsItem"))
  }

  test("a command derives only its argument products") {
    val command = UseCase.Command(
      "book",
      "Book",
      "BookAppointmentCommand",
      NonEmptyList.one(Effect.EmitEvent("AppointmentBooked")),
      args = List(field("contact", ValueShape.ObjectOf(List(field("email", ValueShape.Text())))))
    )
    assertEquals(
      DerivedProducts.ofOperation(command).map(_.name),
      List("BookAppointmentCommandContact")
    )
  }

  test("a nested object is named under the product that holds it, recursively") {
    val address = ValueShape.ObjectOf(
      List(
        field("city", ValueShape.Text()),
        field("geo", ValueShape.ObjectOf(List(field("latitude", ValueShape.Decimal()))))
      )
    )
    assertEquals(
      DerivedProducts.in(address, "OrderAddress").map(_.name),
      List("OrderAddress", "OrderAddressGeo")
    )
  }

  test("a list-wrapped nested field keeps the element's name") {
    val result = ValueShape.ObjectOf(
      List(
        field(
          "lines",
          ValueShape.ListOf(ValueShape.ObjectOf(List(field("sku", ValueShape.Text()))))
        )
      )
    )
    assertEquals(
      DerivedProducts.in(result, "OrderSummaryResult").map(_.name),
      List("OrderSummaryResult", "OrderSummaryResultLines")
    )
  }

  test("argument object shapes are named under the operation's own args type") {
    val useCase = query(
      "BookAppointmentQuery",
      ValueShape.Bool,
      args = List(field("contact", ValueShape.ObjectOf(List(field("email", ValueShape.Text())))))
    )
    assertEquals(
      DerivedProducts.ofOperation(useCase).map(_.name),
      List("BookAppointmentQueryContact")
    )
  }

  test("entity object fields are named under the entity ref") {
    val entity = Entity(
      "order",
      "Order",
      "Order",
      "An order.",
      List(field("address", ValueShape.ObjectOf(List(field("city", ValueShape.Text()))))),
      visibility = Visibility.Authenticated
    )
    assertEquals(DerivedProducts.ofEntity(entity).map(_.name), List("OrderAddress"))
  }

  test("shapes that carry no object derive no product") {
    assertEquals(DerivedProducts.in(ValueShape.ListOf(ValueShape.Text()), "Anything"), Nil)
    assertEquals(DerivedProducts.in(ValueShape.Reference("order"), "Anything"), Nil)
  }
