package marcel.cli.inspection.readers

import cats.data.NonEmptyList
import marcel.cli.compile.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

/** Pins lifecycle extraction to the state machine the runtime registers. */
class LifecycleDivergenceSpec extends FunSuite:

  private val appSource =
    """package app

import java.time.Instant
import marcel.core.*
import marcel.entity.*
import marcel.rules.*

enum AppointmentStatus:
  case Scheduled, Cancelled

case class Appointment(id: String, createdAt: Instant, updatedAt: Instant, status: AppointmentStatus)
    extends Entity[Appointment]

object Appointment extends MarcelEntityCompanion[Appointment]:
  val customerCancel = transition[Appointment, AppointmentStatus](
    "customer-cancel",
    from = AppointmentStatus.Scheduled,
    to = AppointmentStatus.Cancelled
  )
  val adminCancel = transition[Appointment, AppointmentStatus](
    "admin-cancel",
    from = AppointmentStatus.Scheduled,
    to = AppointmentStatus.Cancelled
  )

  // The facade, declared FIRST: exactly what the positional rule used to inspect.
  val contractWorkflowShape: Transitions[Appointment, AppointmentStatus] =
    Transitions[Appointment, AppointmentStatus](_.status)(
      initial = AppointmentStatus.Scheduled,
      customerCancel,
      adminCancel
    )(terminal = Set(AppointmentStatus.Cancelled))

  // The state machine entity derivation actually summons.
  given workflow: Transitions[Appointment, AppointmentStatus] =
    Transitions[Appointment, AppointmentStatus](_.status)(
      initial = AppointmentStatus.Scheduled,
      customerCancel
    )(terminal = Set(AppointmentStatus.Cancelled))

enum OrderState:
  case Open, Cancelled

case class Order(id: String, createdAt: Instant, updatedAt: Instant, state: OrderState)
    extends Entity[Order]

// No given at all: the entity has no lifecycle at runtime, whatever this value declares.
object Order extends MarcelEntityCompanion[Order]:
  val cancel = transition[Order, OrderState](
    "cancel",
    from = OrderState.Open,
    to = OrderState.Cancelled
  )
  val shape: Transitions[Order, OrderState] =
    Transitions[Order, OrderState](_.state)(initial = OrderState.Open, cancel)(
      terminal = Set(OrderState.Cancelled)
    )

enum TicketStatus:
  case Draft, Archived

case class Ticket(id: String, createdAt: Instant, updatedAt: Instant, status: TicketStatus)
    extends Entity[Ticket]

object Ticket extends MarcelEntityCompanion[Ticket]:
  val archive = transition[Ticket, TicketStatus](
    "archive",
    from = TicketStatus.Draft,
    to = TicketStatus.Archived
  )
  given workflow: Transitions[Ticket, TicketStatus] =
    Transitions[Ticket, TicketStatus](_.status)(initial = TicketStatus.Draft, archive)(
      terminal = Set(TicketStatus.Archived)
    )

// A second given for the same entity, out of the companion: which one the runtime summons is not
// something the inspection may guess.
object LegacyTicketWorkflow:
  given workflow: Transitions[Ticket, TicketStatus] =
    Transitions[Ticket, TicketStatus](_.status)(initial = TicketStatus.Draft, Ticket.archive)(
      terminal = Set(TicketStatus.Archived)
    )
"""

  private lazy val actual: AppContractSnapshot =
    AppWorkspace.inspect("marcel-lifecycle-divergence", Platform.Jvm)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/workflow.scala" -> AppWorkspace.workflowStub,
      "shared/App.scala" -> appSource
    )

  private def issuesFor(entityRef: String): List[ActualLifecycleIssue] =
    actual.lifecycleIssues.filter(_.entityRef == entityRef)

  /** Lists the facade before the registered workflow. */
  private lazy val appointmentMachineLines: List[Int] =
    appSource.linesIterator.zipWithIndex.collect {
      case (line, index)
          if line.trim.startsWith("Transitions[Appointment, AppointmentStatus](_.status)") =>
        index + 1
    }.toList

  test("the given state machine is inspected, not the facade declared before it") {
    val appointment = actual.lifecycles
      .find(_.entityRef == "Appointment")
      .getOrElse(fail("Appointment lifecycle missing"))
    assertEquals(appointment.transitions.map(_.id), List("customer-cancel"))
    assertEquals(appointmentMachineLines.size, 2)
    assertEquals(appointment.source.line, appointmentMachineLines(1))
  }

  test("a Transitions value that is not a given is reported against its own declaration") {
    val problems = issuesFor("Appointment")
    assertEquals(problems.map(_.code), List(DriftCode.UnregisteredLifecycleDeclaration))
    assert(clue(problems.head.message).contains("not a given"))
    assertEquals(problems.head.source.line, appointmentMachineLines.head)
  }

  test("an entity whose only state machine is a plain val has no inspected lifecycle") {
    assertEquals(actual.lifecycles.find(_.entityRef == "Order"), None)
    val problems = issuesFor("Order")
    assertEquals(problems.map(_.code), List(DriftCode.UnregisteredLifecycleDeclaration))
    assert(clue(problems.head.message).contains("no lifecycle at runtime"))
  }

  test("two given state machines for the same entity are ambiguous, never a positional pick") {
    assertEquals(actual.lifecycles.find(_.entityRef == "Ticket"), None)
    val problems = issuesFor("Ticket")
    assertEquals(problems.map(_.code), List(DriftCode.AmbiguousLifecycleDeclaration))
    assert(clue(problems.head.message).contains("2 given Transitions state machines"))
  }

  private val source = SourceLocation("shared/Entities.scala", 10)

  private def listedEdge(symbol: String): ListedEdge =
    ListedEdge(symbol, symbol.split('.').last)

  private def stateMachine(
      entityRef: String,
      isGiven: Boolean,
      offset: Int,
      edgeSymbols: String*
  ): LifecycleDeclaration.StateMachine =
    LifecycleDeclaration.StateMachine(
      LifecycleSite(entityRef, s"${entityRef}Status", "workflow", source.copy(line = offset)),
      edgeSymbols.toList.map(listedEdge),
      isGiven,
      offset,
      Right(StateMachineContent("status", "Draft", List("Archived")))
    )

  private def edge(symbol: String, name: String, offset: Int): LifecycleDeclaration.Edge =
    LifecycleDeclaration.Edge(
      symbol,
      name,
      List("Draft"),
      "Archived",
      ActualAccess.Authenticated,
      declaresAccess = false,
      declaresGuard = false,
      offset,
      source.copy(line = offset)
    )

  test("surface: one given state machine yields the lifecycle and no issue") {
    val result = LifecycleReader.surface(
      List(
        edge("app.Ticket.archive", "archive", 1),
        stateMachine("Ticket", true, 2, "app.Ticket.archive")
      )
    )
    assertEquals(result.lifecycles.map(_.entityRef), List("Ticket"))
    assertEquals(result.lifecycles.head.transitions.map(_.id), List("archive"))
    assertEquals(result.issues, Nil)
  }

  test("surface: a detached state machine never wins over the given one, whatever its position") {
    val result = LifecycleReader.surface(
      List(
        edge("app.Ticket.archive", "archive", 1),
        edge("app.Ticket.purge", "purge", 2),
        stateMachine("Ticket", false, 3, "app.Ticket.archive", "app.Ticket.purge"),
        stateMachine("Ticket", true, 4, "app.Ticket.archive")
      )
    )
    assertEquals(result.lifecycles.head.transitions.map(_.id), List("archive"))
    assertEquals(result.lifecycles.head.source.line, 4)
    assertEquals(
      result.issues.map(problem => (problem.code, problem.source.line)),
      List((DriftCode.UnregisteredLifecycleDeclaration, 3))
    )
  }

  test("surface: no given state machine means no lifecycle at all") {
    val result = LifecycleReader.surface(
      List(
        edge("app.Ticket.archive", "archive", 1),
        stateMachine("Ticket", false, 2, "app.Ticket.archive")
      )
    )
    assertEquals(result.lifecycles, Nil)
    assertEquals(result.issues.map(_.code), List(DriftCode.UnregisteredLifecycleDeclaration))
  }

  test("surface: several given state machines report one ambiguity anchored at the first") {
    val result = LifecycleReader.surface(
      List(
        edge("app.Ticket.archive", "archive", 1),
        stateMachine("Ticket", true, 5, "app.Ticket.archive"),
        stateMachine("Ticket", true, 9, "app.Ticket.archive")
      )
    )
    assertEquals(result.lifecycles, Nil)
    assertEquals(
      result.issues.map(problem => (problem.code, problem.source.line)),
      List((DriftCode.AmbiguousLifecycleDeclaration, 5))
    )
    assert(clue(result.issues.head.message).contains("shared/Entities.scala:9"))
  }

  test("surface: entities keep their own state machines and are reported in a stable order") {
    val result = LifecycleReader.surface(
      List(
        edge("app.Ticket.archive", "archive", 1),
        edge("app.Order.cancel", "cancel", 2),
        stateMachine("Ticket", false, 3, "app.Ticket.archive"),
        stateMachine("Order", false, 4, "app.Order.cancel")
      )
    )
    assertEquals(result.issues.map(_.entityRef), List("Order", "Ticket"))
  }

  private def unreadableStateMachine(
      entityRef: String,
      isGiven: Boolean,
      offset: Int,
      reason: UnreadableLifecycleReason,
      edgeSymbols: String*
  ): LifecycleDeclaration.StateMachine =
    LifecycleDeclaration.StateMachine(
      LifecycleSite(entityRef, s"${entityRef}Status", "workflow", source.copy(line = offset)),
      edgeSymbols.toList.map(listedEdge),
      isGiven,
      offset,
      Left(NonEmptyList.one(reason))
    )

  private def unreadableEdge(
      symbol: String,
      offset: Int,
      reason: UnreadableLifecycleReason
  ): LifecycleDeclaration.UnreadableEdge =
    LifecycleDeclaration.UnreadableEdge(
      symbol,
      NonEmptyList.one(
        UnreadableLifecycleDeclaration(
          "Ticket",
          "TicketStatus",
          listedEdge(symbol).valName,
          reason,
          source.copy(line = offset)
        )
      )
    )

  test("surface: an unreadable state machine that is not a given is unregistered, not unread") {
    val result = LifecycleReader.surface(
      List(
        edge("app.Ticket.archive", "archive", 1),
        unreadableStateMachine(
          "Ticket",
          false,
          2,
          UnreadableLifecycleReason.InitialNotCase,
          "app.Ticket.archive"
        ),
        stateMachine("Ticket", true, 3, "app.Ticket.archive")
      )
    )
    assertEquals(result.lifecycles.map(_.entityRef), List("Ticket"))
    assertEquals(
      result.issues.map(problem => (problem.code, problem.source.line)),
      List((DriftCode.UnregisteredLifecycleDeclaration, 2))
    )
    assertEquals(result.unreadableDeclarations, Nil)
  }

  test("surface: a detached state machine next to an unreadable given points at that given") {
    val result = LifecycleReader.surface(
      List(
        edge("app.Ticket.archive", "archive", 1),
        stateMachine("Ticket", false, 2, "app.Ticket.archive"),
        unreadableStateMachine(
          "Ticket",
          true,
          3,
          UnreadableLifecycleReason.InitialNotCase,
          "app.Ticket.archive"
        )
      )
    )
    assertEquals(result.lifecycles, Nil)
    assertEquals(result.issues.map(_.code), List(DriftCode.UnregisteredLifecycleDeclaration))
    assert(
      clue(result.issues.head.message).contains("given state machine at shared/Entities.scala:3")
    )
    assertEquals(
      result.unreadableDeclarations.map(_.reason),
      List(UnreadableLifecycleReason.InitialNotCase)
    )
  }

  test("surface: an unreadable edge only a detached state machine lists is not reported") {
    val result = LifecycleReader.surface(
      List(
        edge("app.Ticket.archive", "archive", 1),
        unreadableEdge("app.Ticket.purge", 2, UnreadableLifecycleReason.FromNotCase),
        stateMachine("Ticket", false, 3, "app.Ticket.archive", "app.Ticket.purge"),
        stateMachine("Ticket", true, 4, "app.Ticket.archive")
      )
    )
    assertEquals(result.lifecycles.head.transitions.map(_.id), List("archive"))
    assertEquals(result.unreadableDeclarations, Nil)
  }

  test("surface: an unreadable edge no state machine lists is never registered, so not reported") {
    val result = LifecycleReader.surface(
      List(
        edge("app.Ticket.archive", "archive", 1),
        unreadableEdge("app.Ticket.ghost", 2, UnreadableLifecycleReason.NameEmpty),
        stateMachine("Ticket", true, 3, "app.Ticket.archive")
      )
    )
    assertEquals(result.lifecycles.head.transitions.map(_.id), List("archive"))
    assertEquals(result.unreadableDeclarations, Nil)
  }

  test("surface: an unreadable edge the given lists is reported beside its readable edges") {
    val result = LifecycleReader.surface(
      List(
        edge("app.Ticket.archive", "archive", 1),
        unreadableEdge("app.Ticket.purge", 2, UnreadableLifecycleReason.FromNotCase),
        stateMachine("Ticket", true, 3, "app.Ticket.archive", "app.Ticket.purge")
      )
    )
    assertEquals(result.lifecycles.head.transitions.map(_.id), List("archive"))
    assertEquals(
      result.unreadableDeclarations.map(_.reason),
      List(UnreadableLifecycleReason.FromNotCase)
    )
  }

  test("surface: each symbol the given lists that is no read transition is named at the given") {
    val result = LifecycleReader.surface(
      List(
        edge("app.Ticket.archive", "archive", 1),
        stateMachine(
          "Ticket",
          true,
          3,
          "app.Ticket.archive",
          "app.Ticket.alias",
          "app.Ticket.otherAlias"
        )
      )
    )
    assertEquals(result.lifecycles.head.transitions.map(_.id), List("archive"))
    assertEquals(
      result.unreadableDeclarations,
      List("alias", "otherAlias").map(valName =>
        UnreadableLifecycleDeclaration(
          "Ticket",
          "TicketStatus",
          valName,
          UnreadableLifecycleReason.ListedNotTransition,
          source.copy(line = 3)
        )
      )
    )
  }

  test("surface: unreadable declarations are ordered by file and line, not by traversal") {
    val result = LifecycleReader.surface(
      List(
        unreadableEdge("app.Ticket.purge", 9, UnreadableLifecycleReason.FromNotCase),
        unreadableStateMachine(
          "Ticket",
          true,
          3,
          UnreadableLifecycleReason.InitialNotCase,
          "app.Ticket.purge"
        )
      )
    )
    assertEquals(
      result.unreadableDeclarations.map(declaration =>
        (declaration.reason, declaration.source.line)
      ),
      List(
        (UnreadableLifecycleReason.InitialNotCase, 3),
        (UnreadableLifecycleReason.FromNotCase, 9)
      )
    )
  }

  test("surface: a symbol only a detached state machine lists is not reported") {
    val result = LifecycleReader.surface(
      List(
        edge("app.Ticket.archive", "archive", 1),
        stateMachine("Ticket", false, 2, "app.Ticket.alias"),
        stateMachine("Ticket", true, 3, "app.Ticket.archive")
      )
    )
    assertEquals(result.unreadableDeclarations, Nil)
  }
