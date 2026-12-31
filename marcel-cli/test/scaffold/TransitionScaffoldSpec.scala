package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.cli.compile.*
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.drift.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.file.Files
import scala.concurrent.duration.*

/** Covers owned and orphan transition scaffolding and test obligations. */
final class TransitionScaffoldSpec extends FunSuite:
  override val munitTimeout: Duration = 5.minutes

  // Both own custom transitions, so no extra door is needed.

  private val appointmentStatus = ContractEnum(
    "appointment-status",
    "Estado",
    "AppointmentStatus",
    "Estado do agendamento.",
    NonEmptyList.of(
      EnumValue("confirmed", "Confirmado", "Confirmed", "Confirmado."),
      EnumValue("cancelled", "Cancelado", "Cancelled", "Cancelado."),
      EnumValue("completed", "Concluído", "Completed", "Concluído."),
      EnumValue("no-show", "Não compareceu", "NoShow", "Cliente não veio.")
    )
  )

  private val appointment = Entity(
    "appointment",
    "Agendamento",
    "Appointment",
    "Uma reserva de horário.",
    List(Field("status", "Estado", ValueShape.EnumRef("appointment-status"))),
    lifecycle = Some(
      Lifecycle(
        "status",
        "appointment-status",
        "confirmed",
        List(
          Transition(
            "cancel",
            NonEmptyList.of("confirmed"),
            "cancelled",
            "AppointmentCancelCommand",
            Access.Custom("can-cancel-appointment"),
            rules = List("owner-can-cancel", "admin-can-cancel-anytime")
          ),
          Transition(
            "complete",
            NonEmptyList.of("confirmed"),
            "completed",
            "AppointmentCompleteCommand",
            Access.Scoped(NonEmptyList.of("admin"))
          ),
          Transition(
            "mark-no-show",
            NonEmptyList.of("confirmed"),
            "no-show",
            "AppointmentMarkNoShowCommand",
            Access.Scoped(NonEmptyList.of("admin"))
          )
        )
      )
    ),
    recordKind = RecordKind.LifecycleRecord,
    visibility = Visibility.Authenticated
  )

  private val cancelAppointment = UseCase.Command(
    "cancel-appointment",
    "Cancelar agendamento",
    "CancelAppointmentCommand",
    description = Some("O dono cancela um agendamento."),
    args = List(Field("appointmentId", "Agendamento", ValueShape.Reference("appointment"))),
    access = Access.Authenticated,
    effects = NonEmptyList.of(Effect.Transition("appointment", "cancel")),
    rules = List("owner-can-cancel")
  )

  private val adminCancel = UseCase.Command(
    "admin-cancel-appointment",
    "Cancelar (admin)",
    "AdminCancelAppointmentCommand",
    description = Some("Admin cancela qualquer agendamento."),
    args = List(Field("appointmentId", "Agendamento", ValueShape.Reference("appointment"))),
    access = Access.Scoped(NonEmptyList.of("admin")),
    effects = NonEmptyList.of(Effect.Transition("appointment", "cancel")),
    rules = List("admin-can-cancel-anytime")
  )

  private val completeAppointment = UseCase.Command(
    "complete-appointment",
    "Concluir",
    "CompleteAppointmentCommand",
    description = Some("Marca o agendamento como concluído."),
    args = List(Field("appointmentId", "Agendamento", ValueShape.Reference("appointment"))),
    access = Access.Scoped(NonEmptyList.of("admin")),
    effects = NonEmptyList.of(Effect.Transition("appointment", "complete"))
  )

  private val markNoShow = UseCase.Command(
    "mark-no-show-appointment",
    "Não compareceu",
    "MarkNoShowAppointmentCommand",
    description = Some("Marca não comparecimento."),
    args = List(Field("appointmentId", "Agendamento", ValueShape.Reference("appointment"))),
    access = Access.Scoped(NonEmptyList.of("admin")),
    effects = NonEmptyList.of(Effect.Transition("appointment", "mark-no-show"))
  )

  private def rule(
      id: String,
      title: String,
      enforcement: Enforcement,
      appliesTo: List[String]
  ): Rule =
    Rule(id, title, None, appliesTo, RuleSeverity.Blocking, enforcement)

  private val agendamento = ContractFixtures
    .initializedWithIdentity(IdentityMode.Mixed)
    .copy(
      model = ContractModel(
        List(appointment),
        List(appointmentStatus),
        List(Role("admin", "Admin", "admin", "Administra a agenda."))
      ),
      domains = List(
        Domain(
          "main",
          None,
          None,
          List(cancelAppointment, adminCancel, completeAppointment, markNoShow),
          List(
            rule(
              "can-cancel-appointment",
              "Pode cancelar",
              Enforcement.AccessRule("can-cancel-appointment", "CANNOT_CANCEL_APPOINTMENT"),
              appliesTo = List("cancel-appointment", "admin-cancel-appointment")
            ),
            rule(
              "owner-can-cancel",
              "Dono pode cancelar",
              Enforcement.Validation("OWNER_CANCELLATION_ALLOWED"),
              appliesTo = List("cancel-appointment")
            ),
            rule(
              "admin-can-cancel-anytime",
              "Admin cancela a qualquer momento",
              Enforcement.Validation("ADMIN_CANCELLATION_ALLOWED"),
              appliesTo = List("admin-cancel-appointment")
            )
          ),
          Nil
        )
      )
    )

  private def appointmentActual(
      transitions: List[ActualTransition],
      operations: List[ActualOperation] = Nil
  ): AppContractSnapshot =
    val source = SourceLocation("shared/Entities.scala", 1)
    AppContractSnapshot(
      entities = List(
        ActualEntity(
          "Appointment",
          List(ActualField("status", "AppointmentStatus", "AppointmentStatus")),
          source
        )
      ),
      enums = List(
        ActualEnum(
          "AppointmentStatus",
          List("Confirmed", "Cancelled", "Completed", "NoShow"),
          source
        )
      ),
      operations = operations,
      schemaLabels = List(ActualSchemaLabel("Appointment", "appointments")),
      lifecycles = List(
        ActualLifecycle(
          "Appointment",
          "status",
          "AppointmentStatus",
          "Confirmed",
          transitions,
          List("Cancelled", "Completed", "NoShow"),
          source
        )
      )
    )

  private val declaredTransitions = List(
    ActualTransition(
      "cancel",
      List("Confirmed"),
      "Cancelled",
      "AppointmentCancelCommand",
      ActualAccess.Authenticated
    ),
    ActualTransition(
      "complete",
      List("Confirmed"),
      "Completed",
      "AppointmentCompleteCommand",
      ActualAccess.Authenticated
    ),
    ActualTransition(
      "mark-no-show",
      List("Confirmed"),
      "NoShow",
      "AppointmentMarkNoShowCommand",
      ActualAccess.Authenticated
    )
  )

  test("agendamento regression: owned custom/scoped edges validate clean and scaffold no doors") {
    val errors =
      ContractFixtures.issuesOf(agendamento).filter(_.severity == Severity.Error)
    assertEquals(errors, Nil)

    val root = WorkspaceLayout(Files.createTempDirectory("marcel-owned-edges-test"))
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        root,
        ContractFixtures.loadedContract(agendamento),
        appointmentActual(declaredTransitions)
      )
    ): Unit
    val shared = root.resolve("shared/MarcelContractPending.scala")
    val sharedSource = if Files.isRegularFile(shared) then Files.readString(shared) else ""
    List("AppointmentCancelCommand", "AppointmentCompleteCommand", "AppointmentMarkNoShowCommand")
      .foreach { door =>
        assert(!sharedSource.contains(s"case class $door"), door)
      }
    assert(!Files.isRegularFile(root.resolve("shared/MarcelContractPendingLifecycle.scala")))

    // Owned-edge access comes from its command, not the state machine.
    val lifecycleIssues = ContractDiff
      .compare(
        ContractFixtures.loadedContract(agendamento),
        appointmentActual(declaredTransitions)
      )
      .filter(issue =>
        Set(
          DriftCode.LifecycleAccessMismatch,
          DriftCode.UninspectableLifecycleAccess,
          DriftCode.DuplicateTransitionDoor
        )(issue.code)
      )
    assertEquals(lifecycleIssues, Nil)
  }

  test("a hand-written command claiming an owned edge's reserved name is a duplicate door") {
    val door = ActualOperation(
      "AppointmentCancelCommand",
      OperationKind.Command,
      List(ActualField("id", "RefTo[Appointment]", "RefTo[Appointment]")),
      None,
      SpecAccess.Declared(ActualAccess.Public),
      handler = None,
      specSource = SourceLocation("shared/Commands.scala", 10),
      argumentSource = SourceLocation("shared/Commands.scala", 10)
    )
    val issues = ContractDiff
      .compare(
        ContractFixtures.loadedContract(agendamento),
        appointmentActual(declaredTransitions, operations = List(door))
      )
      .filter(_.code == DriftCode.DuplicateTransitionDoor)
    assertEquals(issues.map(_.severity), List(Severity.Error))
    val message = issues.head.message
    assert(message.contains("CancelAppointmentCommand"))
    assert(message.contains("AdminCancelAppointmentCommand"))
    assert(message.contains("owner-can-cancel"))

    // TASTy inventory catches non-operation declarations occupying a door name.
    val compiledIssues = TransitionDoorDrift.diagnostics(
      ContractFixtures.loadedContract(agendamento),
      appointmentActual(declaredTransitions).copy(
        declarations = List(
          ActualDeclaration(
            "AppointmentCancelCommand",
            "app.AppointmentCancelCommand$",
            DeclarationKind.Object,
            SourceLocation("shared/Commands.scala", 10),
            isTopLevel = true
          )
        )
      )
    )
    assertEquals(
      compiledIssues.map(issue => (issue.code, issue.path, issue.source)),
      List(
        (
          DriftCode.DuplicateTransitionDoor,
          "model.entities.appointment.lifecycle.transitions.cancel",
          Some(SourceLocation("shared/Commands.scala", 10))
        )
      )
    )
  }

  test("an owned edge must declare neither access nor guard — both are decorative") {
    val decorated = declaredTransitions.map {
      case transition if transition.id == "cancel" =>
        transition.copy(declaresAccess = true, declaresGuard = true)
      case transition => transition
    }
    val issues = ContractDiff
      .compare(ContractFixtures.loadedContract(agendamento), appointmentActual(decorated))
      .filter(_.code == DriftCode.DecorativePolicyOnOwnedTransition)
    assertEquals(issues.map(_.severity), List(Severity.Error))
    assert(issues.head.message.contains("an access literal"))
    assert(issues.head.message.contains("a guard"))
    assert(issues.head.message.contains("CancelAppointmentCommand"))

    // Owned-edge guards matter by presence; noGuard is not a declared guard.
    val extracted = AppWorkspace
      .inspect("marcel-owned-guard-test", Platform.Jvm)(
        "shared/access.scala" -> AppWorkspace.accessStub,
        "shared/workflow.scala" -> AppWorkspace.workflowStub,
        "shared/Entities.scala" ->
          """package app

import java.time.Instant
import marcel.core.*
import marcel.entity.*
import marcel.rules.*

enum AppointmentStatus:
  case Confirmed, Cancelled, Completed

case class Appointment(id: String, createdAt: Instant, updatedAt: Instant, status: AppointmentStatus)
    extends Entity[Appointment]

object Appointment extends MarcelEntityCompanion[Appointment]:
  val cancel = transition[Appointment, AppointmentStatus](
    "cancel",
    from = AppointmentStatus.Confirmed,
    to = AppointmentStatus.Cancelled,
    guard = Transitions.noGuard[Appointment]
  )
  val complete = transition[Appointment, AppointmentStatus](
    "complete",
    from = AppointmentStatus.Confirmed,
    to = AppointmentStatus.Completed,
    guard = (row, _) => row != null
  )
  given workflow: Transitions[Appointment, AppointmentStatus] =
    Transitions[Appointment, AppointmentStatus](_.status)(
      initial = AppointmentStatus.Confirmed,
      cancel,
      complete
    )(terminal = Set(AppointmentStatus.Cancelled, AppointmentStatus.Completed))
"""
      )
      .lifecycles
      .head
    assertEquals(
      extracted.transitions.map(value => value.id -> value.declaresGuard).toMap,
      Map("cancel" -> false, "complete" -> true)
    )
    val fromSource = ContractDiff
      .compare(
        ContractFixtures.loadedContract(agendamento),
        appointmentActual(extracted.transitions)
      )
      .filter(_.code == DriftCode.DecorativePolicyOnOwnedTransition)
    assertEquals(fromSource.map(_.path), List("model.entities[0].lifecycle.transitions[1]"))
  }

  // Parallel edges carry one named transition per authorization.

  private val parallelCancelAppointment = appointment.copy(
    lifecycle = appointment.lifecycle.map(lifecycle =>
      lifecycle.copy(transitions =
        Transition(
          "customer-cancel",
          NonEmptyList.of("confirmed"),
          "cancelled",
          "AppointmentCustomerCancelCommand",
          Access.Custom("can-cancel-appointment"),
          rules = List("owner-can-cancel")
        ) ::
          Transition(
            "admin-cancel",
            NonEmptyList.of("confirmed"),
            "cancelled",
            "AppointmentAdminCancelCommand",
            Access.Scoped(NonEmptyList.of("admin")),
            rules = List("admin-can-cancel-anytime")
          ) ::
          lifecycle.transitions.filterNot(_.id == "cancel")
      )
    )
  )

  private val parallelCancelContract = agendamento.copy(
    model = agendamento.model.copy(entities = List(parallelCancelAppointment)),
    domains = agendamento.domains.map(domain =>
      domain.copy(cases = domain.cases.map {
        case command: UseCase.Command if command.id == "cancel-appointment" =>
          command.copy(effects =
            NonEmptyList.of(Effect.Transition("appointment", "customer-cancel"))
          )
        case command: UseCase.Command if command.id == "admin-cancel-appointment" =>
          command.copy(effects = NonEmptyList.of(Effect.Transition("appointment", "admin-cancel")))
        case useCase => useCase
      })
    )
  )

  private val parallelDeclaredTransitions =
    ActualTransition(
      "customer-cancel",
      List("Confirmed"),
      "Cancelled",
      "AppointmentCustomerCancelCommand",
      ActualAccess.Authenticated
    ) ::
      ActualTransition(
        "admin-cancel",
        List("Confirmed"),
        "Cancelled",
        "AppointmentAdminCancelCommand",
        ActualAccess.Authenticated
      ) ::
      declaredTransitions.filterNot(_.id == "cancel")

  test("parallel edges: two named transitions on one move validate, diff and scaffold clean") {
    val errors =
      ContractFixtures
        .issuesOf(parallelCancelContract)
        .filter(_.severity == Severity.Error)
    assertEquals(errors, Nil)

    // Apps write use-case doors; this checks state-machine declarations.
    val issues = ContractDiff
      .compare(
        ContractFixtures.loadedContract(parallelCancelContract),
        appointmentActual(parallelDeclaredTransitions)
      )
      .filter(issue =>
        issue.code.wireName.startsWith("LIFECYCLE") || issue.code.wireName.contains("TRANSITION")
      )
    assertEquals(issues, Nil)

    // Each owned edge uses its own command door.
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-parallel-edges-test"))
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        root,
        ContractFixtures.loadedContract(parallelCancelContract),
        appointmentActual(Nil)
      )
    ): Unit
    val lifecycleDoors = root.resolve("shared/MarcelContractPendingLifecycle.scala")
    val scaffolded =
      if Files.isRegularFile(lifecycleDoors) then Files.readString(lifecycleDoors) else ""
    assert(!scaffolded.contains("AppointmentCustomerCancelCommand"), scaffolded)
    assert(!scaffolded.contains("AppointmentAdminCancelCommand"), scaffolded)
  }

  test("TASTy extraction keeps both edges of a parallel move, each with its own guard") {
    val extracted = AppWorkspace
      .inspect("marcel-parallel-edges-tasty", Platform.Jvm)(
        "shared/access.scala" -> AppWorkspace.accessStub,
        "shared/workflow.scala" -> AppWorkspace.workflowStub,
        "shared/Entities.scala" ->
          """package app

import java.time.Instant
import marcel.core.*
import marcel.entity.*
import marcel.rules.*

enum AppointmentStatus:
  case Confirmed, Cancelled

case class Appointment(id: String, createdAt: Instant, updatedAt: Instant, status: AppointmentStatus)
    extends Entity[Appointment]

object Appointment extends MarcelEntityCompanion[Appointment]:
  val customerCancel = transition[Appointment, AppointmentStatus](
    "customer-cancel",
    from = AppointmentStatus.Confirmed,
    to = AppointmentStatus.Cancelled,
    guard = (row, _) => row != null
  )
  val adminCancel = transition[Appointment, AppointmentStatus](
    "admin-cancel",
    from = AppointmentStatus.Confirmed,
    to = AppointmentStatus.Cancelled,
    guard = Transitions.noGuard[Appointment]
  )
  given workflow: Transitions[Appointment, AppointmentStatus] =
    Transitions[Appointment, AppointmentStatus](_.status)(
      initial = AppointmentStatus.Confirmed,
      customerCancel,
      adminCancel
    )(terminal = Set(AppointmentStatus.Cancelled))
"""
      )
      .lifecycles
      .head

    assertEquals(
      extracted.transitions.map(value => (value.id, value.from, value.to)),
      List(
        ("customer-cancel", List("Confirmed"), "Cancelled"),
        ("admin-cancel", List("Confirmed"), "Cancelled")
      )
    )
    assertEquals(
      extracted.transitions.map(value => value.id -> value.declaresGuard).toMap,
      Map("customer-cancel" -> true, "admin-cancel" -> false)
    )
  }

  private def ticketDocument(transitions: List[Transition]): ContractDocument =
    val status = ContractEnum(
      "ticket-status",
      "Estado",
      "TicketStatus",
      "Estado do chamado.",
      NonEmptyList.of(
        EnumValue("draft", "Rascunho", "Draft", "Em aberto."),
        EnumValue("done", "Concluído", "Done", "Concluído."),
        EnumValue("archived", "Arquivado", "Archived", "Arquivado.")
      )
    )
    val ticket = Entity(
      "ticket",
      "Chamado",
      "Ticket",
      "Um chamado.",
      List(Field("status", "Estado", ValueShape.EnumRef("ticket-status"))),
      lifecycle = Some(Lifecycle("status", "ticket-status", "draft", transitions)),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )
    ContractFixtures.initializedDocument.copy(
      model = ContractModel(
        List(ticket),
        List(status),
        List(Role("admin", "Admin", "admin", "Administra."))
      ),
      domains = List(Domain("main", None, None, Nil, Nil, Nil))
    )

  test("orphan edges scaffold an explicit door: spec with real optimisticHint plus handler") {
    val document = ticketDocument(
      List(
        Transition("finish", NonEmptyList.of("draft"), "done", "TicketFinishCommand"),
        Transition(
          "archive",
          NonEmptyList.of("done"),
          "archived",
          "TicketArchiveCommand",
          Access.Scoped(NonEmptyList.of("admin"))
        )
      )
    )
    assertEquals(
      ContractFixtures.issuesOf(document).filter(_.severity == Severity.Error),
      Nil
    )

    val root = WorkspaceLayout(Files.createTempDirectory("marcel-orphan-door-test"))
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        root,
        ContractFixtures.loadedContract(document),
        AppContractSnapshot()
      )
    )
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        root,
        ContractFixtures.loadedContract(document),
        AppContractSnapshot()
      )
    )
    val shared = Files.readString(root.resolve("shared/MarcelContractPending.scala"))
    val handlers = Files.readString(root.resolve("jvm/MarcelContractPendingHandlers.scala"))

    assertEquals("case class TicketFinishCommand".r.findAllMatchIn(shared).length, 1)
    assert(shared.contains("object TicketFinishCommand extends Authed[TicketFinishCommand]:"))
    assert(shared.contains("def access = AccessRule.authenticated[Schema, TicketFinishCommand]"))
    assert(shared.contains("List(Ticket.finish.draft(args.id))"))
    assert(
      shared.contains(
        "def access = AccessRule.requireScope[Schema, TicketArchiveCommand](AppAccess.AppScope.Admin)"
      )
    )
    assert(handlers.contains("object TicketFinishHandler extends Handler(TicketFinishCommand):"))
    assert(handlers.contains("object TicketArchiveHandler extends Handler(TicketArchiveCommand):"))

    val tests = Files.readString(root.resolve("test/MarcelContractPendingSpec.scala"))
    assert(tests.contains("final class TicketFinishLifecycleContractTest extends FunSuite:"))
    assert(tests.contains("test(\"PENDING ticket.lifecycle.finish\"):"))
    assert(tests.contains("fail(\"checklist above not implemented\")"))
    assert(tests.contains("// - allows finish from draft to done"))
    assert(tests.contains("// - rejects finish from done, archived"))
  }

  test("a lifecycle the inspector could not read gets no transition test stubs") {
    val document =
      ticketDocument(
        List(Transition("finish", NonEmptyList.of("draft"), "done", "TicketFinishCommand"))
      )
    val unreadable = UnreadableLifecycleDeclaration(
      "Ticket",
      "TicketStatus",
      "archive",
      UnreadableLifecycleReason.ToNotCase,
      SourceLocation("shared/Ticket.scala", 3)
    )
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-unreadable-lifecycle-test"))
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        root,
        ContractFixtures.loadedContract(document),
        AppContractSnapshot(unreadableLifecycleDeclarations = List(unreadable))
      )
    )
    val testsFile = root.resolve("test/MarcelContractPendingSpec.scala")
    val tests = if Files.exists(testsFile) then Files.readString(testsFile) else ""
    assert(!tests.contains("ticket.lifecycle.finish"), tests)
  }

  test("contract-test checklist is emitted as warnings when no test claims the obligation") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-checklist-test"))
    val unproven =
      ContractTestChecklist.diagnostics(
        WorkspaceSourceSnapshot.read(root),
        ContractFixtures.loadedContract(agendamento)
      )
    val checklist = unproven.filter(_.code == DriftCode.ContractTestChecklist)
    assert(checklist.nonEmpty)
    assert(checklist.forall(_.severity == Severity.Warning))
    assert(checklist.exists(_.path == "useCases.cancel-appointment"))
    assert(
      checklist.exists(
        _.path == "model.entities.appointment.lifecycle.transitions.cancel"
      )
    )
    assert(checklist.forall(_.message.contains("unproven")))
  }

  test(
    "active lifecycle scaffold: owned edges get an owner note, orphan scoped edges requireScope"
  ) {
    val root = ContractFixtures.skeletonWorkspace("marcel-active-lifecycle-test")
    val close = UseCase.Command(
      "close-ticket",
      "Concluir chamado",
      "CloseTicketCommand",
      description = Some("Conclui o chamado."),
      args = List(Field("ticketId", "Chamado", ValueShape.Reference("ticket"))),
      effects = NonEmptyList.of(Effect.Transition("ticket", "finish"))
    )
    val base = ticketDocument(
      List(
        Transition(
          "finish",
          NonEmptyList.of("draft"),
          "done",
          "TicketFinishCommand",
          Access.Public
        ),
        Transition(
          "archive",
          NonEmptyList.of("done"),
          "archived",
          "TicketArchiveCommand",
          Access.Scoped(NonEmptyList.of("admin"))
        )
      )
    )
    val document =
      base.copy(domains = base.domains.map(domain => domain.copy(cases = domain.cases :+ close)))
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        root,
        ContractFixtures.loadedContract(document),
        AppContractSnapshot()
      )
    )
    val entities = Files.readString(root.resolve("shared/Entities.scala"))
    assert(entities.contains("// finish <- CloseTicketCommand"))
    assert(!entities.contains("access = AccessRule.public"))
    assert(
      entities.contains(
        "access = AccessRule.requireScope[Any, Ticket](AppAccess.AppScope.Admin)"
      )
    )
  }

  test(
    "lifecycle scaffold and extraction preserve multi-source edges, access and terminal states"
  ) {
    val root = ContractFixtures.skeletonWorkspace("marcel-lifecycle-scaffold-test")
    val status = ContractEnum(
      "ticket-status",
      "Estado",
      "TicketStatus",
      "Estado do chamado.",
      NonEmptyList.of(
        EnumValue("draft", "Rascunho", "Draft", "Ainda em rascunho."),
        EnumValue("rejected", "Rejeitado", "Rejected", "Foi rejeitado."),
        EnumValue("approved", "Aprovado", "Approved", "Foi aprovado.")
      )
    )
    val finish = Transition(
      "finish",
      NonEmptyList.of("draft", "rejected"),
      "approved",
      "TicketFinishCommand",
      Access.Public
    )
    val ticket = Entity(
      "ticket",
      "Chamado",
      "Ticket",
      "Um chamado.",
      List(Field("status", "Estado", ValueShape.EnumRef("ticket-status"))),
      lifecycle = Some(Lifecycle("status", "ticket-status", "draft", List(finish))),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )
    // Public transitions require an owning use case.
    val close = UseCase.Command(
      "close-ticket",
      "Concluir chamado",
      "CloseTicketCommand",
      description = Some("Conclui o chamado."),
      args = List(Field("ticketId", "Chamado", ValueShape.Reference("ticket"))),
      effects = NonEmptyList.of(Effect.Transition("ticket", "finish"))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      header =
        Some(ContractFixtures.appHeader("Chamados", "Gerencia chamados.", IdentityMode.LoggedIn)),
      model = ContractModel(List(ticket), List(status)),
      domains = List(Domain("main", None, None, List(close), Nil, Nil))
    )
    assertEquals(ContractFixtures.issuesOf(contract), Nil)

    val first = ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        root,
        ContractFixtures.loadedContract(contract),
        AppContractSnapshot()
      )
    )
    assert(first.nonEmpty)
    val source = Files.readString(root.resolve("shared/Entities.scala"))
    assert(source.contains("from = List(TicketStatus.Draft, TicketStatus.Rejected)"))
    // Owned edges take access policy from their owning command.
    assert(source.contains("// finish <- CloseTicketCommand"))
    assert(!source.contains("access = AccessRule.public"))
    assert(source.contains("terminal = Set(TicketStatus.Approved)"))

    val actualEntity = ActualEntity(
      "Ticket",
      List(ActualField("status", "TicketStatus", "TicketStatus")),
      SourceLocation(
        "shared/Entities.scala",
        source.linesIterator.indexWhere(_.startsWith("case class Ticket(")) + 1
      )
    )

    // Reinspect the generated companion's TASTy surface.
    def extracted(scaffolded: String): List[ActualLifecycle] =
      val start = scaffolded.indexOf("object Ticket extends MarcelEntityCompanion")
      val end = scaffolded.indexOf("case class NewTicket")
      assert(start >= 0 && end > start, "scaffolded companion not found")
      AppWorkspace
        .inspect("marcel-lifecycle-scaffold-extract", Platform.Jvm)(
          "shared/access.scala" -> AppWorkspace.accessStub,
          "shared/workflow.scala" -> AppWorkspace.workflowStub,
          "shared/Entities.scala" -> s"""package app

import java.time.Instant
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.rules.*

enum TicketStatus:
  case Draft, Rejected, Approved

case class Ticket(id: String, createdAt: Instant, updatedAt: Instant, status: TicketStatus)
    extends Entity[Ticket]

${scaffolded.substring(start, end)}"""
        )
        .lifecycles

    val lifecycles = extracted(source)
    assertEquals(
      lifecycles.map(value => (value.field, value.initial, value.transitions, value.terminal)),
      List(
        (
          "status",
          "Draft",
          List(
            ActualTransition(
              "finish",
              List("Draft", "Rejected"),
              "Approved",
              "TicketFinishCommand",
              ActualAccess.Authenticated
            )
          ),
          List("Approved")
        )
      )
    )
    val actual = AppContractSnapshot(
      entities = List(actualEntity),
      enums = List(
        ActualEnum("TicketStatus", List("Draft", "Rejected", "Approved"), actualEntity.source)
      ),
      operations = List(
        ActualOperation(
          "CloseTicketCommand",
          OperationKind.Command,
          List(ActualField("ticketId", "RefTo[Ticket]", "RefTo[Ticket]")),
          None,
          SpecAccess.Declared(ActualAccess.Authenticated),
          handler = Some(SourceLocation("jvm/Handlers.scala", 1)),
          specSource = SourceLocation("shared/Commands.scala", 1),
          argumentSource = SourceLocation("shared/Commands.scala", 1)
        )
      ),
      registrations = List(
        ActualRegistration("CloseTicketCommand", SourceLocation("jvm/AppMain.scala", 1))
      ),
      schemaLabels = List(ActualSchemaLabel("Ticket", "tickets")),
      lifecycles = lifecycles
    )
    assertEquals(ContractDiff.compare(ContractFixtures.loadedContract(contract), actual), Nil)

    val mismatch = actual.copy(lifecycles =
      extracted(source.replace("to = TicketStatus.Approved", "to = TicketStatus.Rejected"))
    )
    val issue = ContractDiff
      .compare(ContractFixtures.loadedContract(contract), mismatch)
      .find(_.code == DriftCode.LifecycleTransitionsMismatch)
      .getOrElse(fail("expected lifecycle mismatch"))
    assertEquals(issue.source.map(_.file), Some("shared/Entities.scala"))

    val unexpected = actual.copy(
      lifecycles = lifecycles.map(value =>
        value.copy(
          transitions = value.transitions :+ ActualTransition(
            "reopen",
            List("Approved"),
            "Rejected",
            "TicketReopenCommand",
            ActualAccess.Authenticated
          )
        )
      )
    )
    assert(
      ContractDiff
        .compare(ContractFixtures.loadedContract(contract), unexpected)
        .exists(_.code == DriftCode.LifecycleTransitionsMismatch)
    )
  }
