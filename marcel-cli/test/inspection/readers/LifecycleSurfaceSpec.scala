package marcel.cli.inspection.readers

import cats.data.NonEmptySet
import marcel.cli.compile.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import munit.FunSuite

/** Covers lifecycle facts extracted from compiled TASTy. */
class LifecycleSurfaceSpec extends FunSuite:

  private val appSource =
    """package app

import java.time.Instant
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.rules.*

enum AppScope extends MarcelScope:
  case Admin, Editor

enum TicketStatus:
  case Draft, Sent, Approved, Rejected, Archived

case class Ticket(id: String, createdAt: Instant, updatedAt: Instant, status: TicketStatus)
    extends Entity[Ticket]

object TicketPolicies:
  val canArchive: AccessRule[Any, Any, Ticket, Any] =
    AccessRule.when[Any, Any, Ticket](_ => true)

// A commented-out state machine over the wrong field, and a commented-out edge, both of which the text
// pass could see:
// Transitions[Ticket, WrongStatus](_.wrong)(initial = WrongStatus.Nope, ghost)
//   val ghost = transition[Ticket, TicketStatus]("ghost", from = TicketStatus.Draft, to = TicketStatus.Archived)
object Ticket extends MarcelEntityCompanion[Ticket]:
  val send2fa = transition[Ticket, TicketStatus](
    "send-2fa",
    from = TicketStatus.Draft,
    to = TicketStatus.Sent,
    guard = (row, _) => row != null
  )
  val approve = transition[Ticket, TicketStatus](
    "approve",
    from = List(TicketStatus.Draft, TicketStatus.Sent),
    to = TicketStatus.Approved
  )
  val reject = transition[Ticket, TicketStatus](
    "reject",
    from = TicketStatus.Sent,
    to = TicketStatus.Rejected,
    access = AccessRule.requireScope[Any, Ticket](AppScope.Admin),
    guard = Transitions.noGuard[Ticket]
  )
  val archive = transition[Ticket, TicketStatus](
    "archive",
    from = TicketStatus.Approved,
    to = TicketStatus.Archived,
    access = TicketPolicies.canArchive
  )
  // An unlisted declaration is not a lifecycle edge.
  val unlisted = transition[Ticket, TicketStatus](
    "unlisted",
    from = TicketStatus.Draft,
    to = TicketStatus.Archived
  )

  given workflow: Transitions[Ticket, TicketStatus] =
    Transitions[Ticket, TicketStatus](_.status)(
      initial = TicketStatus.Draft,
      send2fa,
      approve,
      reject,
      archive
    )(terminal = Set(TicketStatus.Rejected, TicketStatus.Archived))

enum OrderState:
  case Open, Cancelled

case class Order(id: String, createdAt: Instant, updatedAt: Instant, state: OrderState)
    extends Entity[Order]

object Order extends MarcelEntityCompanion[Order]:
  // Matching an edge name does not link different state machines.
  val approve = "approve"
  val cancel = transition[Order, OrderState](
    "cancel",
    from = OrderState.Open,
    to = OrderState.Cancelled,
    access = AccessRule.public[Any, Order]
  )
  def reopenSuffix: String = "open"
  val reopen = transition[Order, OrderState](
    "re" + reopenSuffix,
    from = OrderState.Cancelled,
    to = OrderState.Open
  )
  given workflow: Transitions[Order, OrderState] =
    Transitions[Order, OrderState](_.state)(initial = OrderState.Open, cancel, reopen)(
      terminal = Set(OrderState.Cancelled)
    )

enum InvoiceState:
  case Draft, Paid, Void

case class Invoice(id: String, createdAt: Instant, updatedAt: Instant, state: InvoiceState)
    extends Entity[Invoice]

object Invoice extends MarcelEntityCompanion[Invoice]:
  val drafted = InvoiceState.Draft
  def paid: InvoiceState = InvoiceState.Paid
  val pay = transition[Invoice, InvoiceState]("pay", from = InvoiceState.Draft, to = paid)
  val void = transition[Invoice, InvoiceState]("void", from = drafted, to = InvoiceState.Void)
  val reset =
    transition[Invoice, InvoiceState]("", from = InvoiceState.Void, to = InvoiceState.Draft)
  val ghost = transition[Invoice, InvoiceState]("", from = drafted, to = paid)
  given workflow: Transitions[Invoice, InvoiceState] =
    import InvoiceState.*
    Transitions[Invoice, InvoiceState](_.state)(initial = Draft, pay, void, reset)(
      terminal = Set(Paid)
    )

enum ShipmentState:
  case Packed, Sent

case class Shipment(id: String, createdAt: Instant, updatedAt: Instant, state: ShipmentState)
    extends Entity[Shipment]

object Shipment extends MarcelEntityCompanion[Shipment]:
  val byState: Shipment => ShipmentState = _.state
  val send =
    transition[Shipment, ShipmentState]("send", from = ShipmentState.Packed, to = ShipmentState.Sent)
  given workflow: Transitions[Shipment, ShipmentState] =
    Transitions[Shipment, ShipmentState](byState)(initial = ShipmentState.Packed, send)(
      terminal = Set(ShipmentState.Sent)
    )

enum ParcelState:
  case Open, Closed

case class Parcel(id: String, createdAt: Instant, updatedAt: Instant, state: ParcelState)
    extends Entity[Parcel]

object Parcel extends MarcelEntityCompanion[Parcel]:
  val close =
    transition[Parcel, ParcelState]("close", from = ParcelState.Open, to = ParcelState.Closed)
  given workflow: Transitions[Parcel, ParcelState] =
    val start = ParcelState.Open
    Transitions[Parcel, ParcelState](_.state)(initial = start, close)(terminal = Set(ParcelState.Closed))
"""

  private lazy val actual: AppContractSnapshot =
    AppWorkspace.inspect("marcel-lifecycle-surface", Platform.Jvm)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/workflow.scala" -> AppWorkspace.workflowStub,
      "shared/App.scala" -> appSource
    )

  private val shapesSource =
    """package app

import java.time.Instant
import marcel.core.*
import marcel.entity.*
import marcel.rules.*

enum BillState:
  case Draft, Paid, Void

case class Bill(id: String, createdAt: Instant, updatedAt: Instant, state: BillState)
    extends Entity[Bill]

object Bill extends MarcelEntityCompanion[Bill]:
  val drafted = BillState.Draft
  val mixed =
    transition[Bill, BillState]("mixed", from = List(drafted, BillState.Paid), to = BillState.Void)
  val computed =
    transition[Bill, BillState]("computed", from = BillState.Draft, to = Option(BillState.Paid).get)
  given workflow: Transitions[Bill, BillState] =
    Transitions[Bill, BillState](_.state)(initial = BillState.Draft, mixed, computed)(
      terminal = Set(BillState.Void)
    )

case class Quote(id: String, createdAt: Instant, updatedAt: Instant, state: BillState)
    extends Entity[Quote]

object Quote extends MarcelEntityCompanion[Quote]:
  val isQuick: Boolean = true
  val pay = transition[Quote, BillState]("pay", from = BillState.Draft, to = BillState.Paid)
  given workflow: Transitions[Quote, BillState] =
    Transitions[Quote, BillState](_.state)(
      initial = if isQuick then BillState.Draft else BillState.Paid,
      pay
    )(terminal = Set(BillState.Paid))

case class Receipt(id: String, createdAt: Instant, updatedAt: Instant, state: BillState)
    extends Entity[Receipt]

object Receipt extends MarcelEntityCompanion[Receipt]:
  val finalStates: Set[BillState] = Set(BillState.Paid)
  val pay = transition[Receipt, BillState]("pay", from = BillState.Draft, to = BillState.Paid)
  given workflow: Transitions[Receipt, BillState] =
    Transitions[Receipt, BillState](_.state)(initial = BillState.Draft, pay)(terminal = finalStates)

case class Refund(id: String, createdAt: Instant, updatedAt: Instant, state: BillState)
    extends Entity[Refund]

object Refund extends MarcelEntityCompanion[Refund]:
  val closedState = BillState.Void
  val void = transition[Refund, BillState]("void", from = BillState.Draft, to = BillState.Void)
  given workflow: Transitions[Refund, BillState] =
    Transitions[Refund, BillState](_.state)(initial = BillState.Draft, void)(
      terminal = Set(closedState)
    )

case class Credit(id: String, createdAt: Instant, updatedAt: Instant, state: BillState)
    extends Entity[Credit]

object Credit extends MarcelEntityCompanion[Credit]:
  given workflow: Transitions[Credit, BillState] =
    Transitions[Credit, BillState](_.state)(
      initial = BillState.Draft,
      transition[Credit, BillState]("pay", from = BillState.Draft, to = BillState.Paid)
    )(terminal = Set(BillState.Paid))

case class Debit(id: String, createdAt: Instant, updatedAt: Instant, state: BillState)
    extends Entity[Debit]

object Debit extends MarcelEntityCompanion[Debit]:
  val pay = transition[Debit, BillState]("pay", from = BillState.Draft, to = BillState.Paid)
  val edges = List(pay)
  given workflow: Transitions[Debit, BillState] =
    Transitions[Debit, BillState](_.state)(initial = BillState.Draft, edges*)(
      terminal = Set(BillState.Paid)
    )

case class Ledger(id: String, createdAt: Instant, updatedAt: Instant, state: BillState)
    extends Entity[Ledger]

object Ledger extends MarcelEntityCompanion[Ledger]:
  val opening = BillState.Draft
  val settled = BillState.Paid
  val byState: Ledger => BillState = _.state
  val settle = transition[Ledger, BillState]("settle", from = opening, to = settled)
  given workflow: Transitions[Ledger, BillState] =
    Transitions[Ledger, BillState](byState)(initial = opening, settle)(
      terminal = Set(BillState.Paid)
    )
"""

  private lazy val shapes: AppContractSnapshot =
    AppWorkspace.inspect("marcel-lifecycle-shapes", Platform.Jvm)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/workflow.scala" -> AppWorkspace.workflowStub,
      "shared/App.scala" -> shapesSource
    )

  test("a state or transition that only contains a case, or is held by a val, is unreadable") {
    assertEquals(
      shapes.unreadableLifecycleDeclarations
        .filterNot(_.entityRef == "Ledger")
        .map(value => (value.entityRef, value.reason))
        .sortBy(_.toString),
      List(
        ("Bill", UnreadableLifecycleReason.FromNotCase),
        ("Bill", UnreadableLifecycleReason.ToNotCase),
        ("Quote", UnreadableLifecycleReason.InitialNotCase),
        ("Receipt", UnreadableLifecycleReason.TerminalNotCase),
        ("Refund", UnreadableLifecycleReason.TerminalNotCase),
        ("Credit", UnreadableLifecycleReason.TransitionNotReference),
        ("Debit", UnreadableLifecycleReason.TransitionNotReference)
      ).sortBy(_.toString)
    )
    assertEquals(
      shapes.lifecycles.map(value => (value.entityRef, value.transitions)),
      List(("Bill", Nil))
    )
  }

  test("every unreadable argument of one call is reported, not only the first") {
    assertEquals(
      shapes.unreadableLifecycleDeclarations
        .filter(_.entityRef == "Ledger")
        .map(value => (value.valName, value.reason))
        .sortBy(_.toString),
      List(
        ("workflow", UnreadableLifecycleReason.StateFieldNotSelector),
        ("workflow", UnreadableLifecycleReason.InitialNotCase),
        ("settle", UnreadableLifecycleReason.FromNotCase),
        ("settle", UnreadableLifecycleReason.ToNotCase)
      ).sortBy(_.toString)
    )
  }

  private val listedSource =
    """package app

import java.time.Instant
import marcel.core.*
import marcel.entity.*
import marcel.rules.*

enum ClaimState:
  case Open, Approved, Cancelled

case class Claim(id: String, createdAt: Instant, updatedAt: Instant, state: ClaimState)
    extends Entity[Claim]

object Claim extends MarcelEntityCompanion[Claim]:
  val approve =
    transition[Claim, ClaimState]("approve", from = ClaimState.Open, to = ClaimState.Approved)
  val approval = approve
  val secondApproval = approve
  given workflow: Transitions[Claim, ClaimState] =
    Transitions[Claim, ClaimState](_.state)(initial = ClaimState.Open, approval, secondApproval)(
      terminal = Set(ClaimState.Approved)
    )

case class Booking(id: String, createdAt: Instant, updatedAt: Instant, state: ClaimState)
    extends Entity[Booking]

object Booking extends MarcelEntityCompanion[Booking]:
  def ownerCancel(name: String): WorkflowTransition[Booking, ClaimState] =
    transition[Booking, ClaimState](name, from = ClaimState.Open, to = ClaimState.Cancelled)
  val customerCancel = ownerCancel("customer-cancel")
  given workflow: Transitions[Booking, ClaimState] =
    Transitions[Booking, ClaimState](_.state)(initial = ClaimState.Open, customerCancel)(
      terminal = Set(ClaimState.Cancelled)
    )
"""

  private lazy val listed: AppContractSnapshot =
    AppWorkspace.inspect("marcel-lifecycle-listed", Platform.Jvm)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/workflow.scala" -> AppWorkspace.workflowStub,
      "shared/App.scala" -> listedSource
    )

  test("a listed alias or helper result is unreadable at the given, not silently dropped") {
    def givenLine(entityRef: String): Int =
      listedSource.linesIterator.indexWhere(_.trim.startsWith(s"Transitions[$entityRef,")) + 1
    assertEquals(
      listed.unreadableLifecycleDeclarations
        .map(value => (value.entityRef, value.valName, value.reason, value.source.line))
        .sortBy(_.toString),
      List(
        ("Claim", "approval", UnreadableLifecycleReason.ListedNotTransition, givenLine("Claim")),
        (
          "Claim",
          "secondApproval",
          UnreadableLifecycleReason.ListedNotTransition,
          givenLine("Claim")
        ),
        (
          "Booking",
          "customerCancel",
          UnreadableLifecycleReason.ListedNotTransition,
          givenLine("Booking")
        )
      ).sortBy(_.toString)
    )
    assertEquals(
      listed.lifecycles.map(value => (value.entityRef, value.transitions)).sortBy(_._1),
      List(("Booking", Nil), ("Claim", Nil))
    )
  }

  private def lifecycle(entityRef: String): ActualLifecycle =
    actual.lifecycles
      .find(_.entityRef == entityRef)
      .getOrElse(fail(s"$entityRef lifecycle missing"))

  test("the state machine's states, status field and enum come from the call's own arguments") {
    val ticket = lifecycle("Ticket")
    assertEquals(ticket.field, "status")
    assertEquals(ticket.enumRef, "TicketStatus")
    assertEquals(ticket.initial, "Draft")
    assertEquals(ticket.terminal, List("Rejected", "Archived"))

    // Each state machine keeps its own selector and enum.
    val order = lifecycle("Order")
    assertEquals(order.field, "state")
    assertEquals(order.enumRef, "OrderState")
    assertEquals(order.initial, "Open")
    assertEquals(order.terminal, List("Cancelled"))
  }

  test("edges keep declaration order, with single and multi source states") {
    assertEquals(
      lifecycle("Ticket").transitions.map(value => (value.id, value.from, value.to, value.ref)),
      List(
        ("send-2fa", List("Draft"), "Sent", "TicketSend2faCommand"),
        ("approve", List("Draft", "Sent"), "Approved", "TicketApproveCommand"),
        ("reject", List("Sent"), "Rejected", "TicketRejectCommand"),
        ("archive", List("Approved"), "Archived", "TicketArchiveCommand")
      )
    )
    // Only transitions referenced by the state machine are lifecycle edges.
    assertEquals(lifecycle("Order").transitions.map(_.id), List("cancel"))
  }

  test("access is classified by the builder symbol, and its ABSENCE is the authenticated default") {
    assertEquals(
      lifecycle("Ticket").transitions.map(value =>
        value.id -> (value.access, value.declaresAccess)
      ),
      List(
        "send-2fa" -> (ActualAccess.Authenticated, false),
        "approve" -> (ActualAccess.Authenticated, false),
        "reject" -> (
          ActualAccess.Scoped(NonEmptySet.of("admin"), ScopeMode.All),
          true
        ),
        // App-defined rules are custom but still declared.
        "archive" -> (ActualAccess.Custom, true)
      )
    )
    assertEquals(
      lifecycle("Order").transitions.map(value => value.access -> value.declaresAccess),
      List(ActualAccess.Public -> true)
    )
  }

  test("guard presence is contract relevant, and Transitions.noGuard is not a guard") {
    assertEquals(
      lifecycle("Ticket").transitions.map(value => value.id -> value.declaresGuard).toMap,
      Map("send-2fa" -> true, "approve" -> false, "reject" -> false, "archive" -> false)
    )
  }

  test("a listed declaration the contract cannot read is reported with its reason, not dropped") {
    assertEquals(actual.lifecycleIssues, Nil)
    // Invoice.ghost is in no state machine, so the runtime never registers it.
    assertEquals(
      actual.unreadableLifecycleDeclarations
        .map(value => (value.entityRef, value.enumRef, value.reason))
        .sortBy(_.toString),
      List(
        ("Order", "OrderState", UnreadableLifecycleReason.NameNotLiteral),
        ("Invoice", "InvoiceState", UnreadableLifecycleReason.ToNotCase),
        ("Invoice", "InvoiceState", UnreadableLifecycleReason.FromNotCase),
        ("Invoice", "InvoiceState", UnreadableLifecycleReason.NameEmpty),
        ("Shipment", "ShipmentState", UnreadableLifecycleReason.StateFieldNotSelector),
        ("Parcel", "ParcelState", UnreadableLifecycleReason.InitialNotCase)
      ).sortBy(_.toString)
    )
    assertEquals(actual.lifecycles.map(_.entityRef).toSet, Set("Ticket", "Order", "Invoice"))
  }

  test("a state machine is read past an import its body writes first") {
    val invoice = lifecycle("Invoice")
    assertEquals(invoice.initial, "Draft")
    assertEquals(invoice.terminal, List("Paid"))
  }

  test("the lifecycle points at the state machine declaration") {
    val ticket = lifecycle("Ticket")
    assertEquals(ticket.source.file, "shared/App.scala")
    val expected = appSource.linesIterator.indexWhere(
      _.trim.startsWith("Transitions[Ticket, TicketStatus](_.status)")
    ) + 1
    assertEquals(ticket.source.line, expected)
  }
