package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.forms.IntervalEndpoint
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

final class RuleValidationSpec extends FunSuite:
  import ContractFixtures.findingsOf

  test("public operations cannot claim a blocking access rule without enforcing it") {
    val query = UseCase.ExternalQuery(
      "lookup-appointment",
      "Consultar agendamento",
      "LookupAppointmentQuery",
      description = Some("Consulta pública."),
      result = ValueShape.Bool,
      access = Access.Public
    )
    val page = UseCase.Navigation(
      "appointment-page",
      "Página do agendamento",
      "AppointmentPage",
      route = "/",
      description = Some("Mostra o agendamento."),
      uses = List(query.id)
    )
    val rule = Rule(
      "owner-required",
      "Exige dono",
      None,
      List(query.id),
      RuleSeverity.Blocking,
      Enforcement.AccessRule("owner-required", "OWNER_REQUIRED")
    )
    val contract = ContractFixtures
      .initializedWithIdentity(IdentityMode.Mixed)
      .copy(domains = List(Domain("appointments", None, None, List(query, page), List(rule), Nil)))
    assertEquals(
      findingsOf(contract),
      List(ContractCode.PublicAccessRuleNotEnforced -> "domains[0].rules[0].appliesTo")
    )
  }

  test("a domain rule must target at least one use case") {
    val command = UseCase.Command(
      "create-order",
      "Criar pedido",
      "CreateOrderCommand",
      description = Some("Cria um pedido."),
      effects = NonEmptyList.of(Effect.EmitEvent("OrderCreated"))
    )
    def withTargets(appliesTo: List[String]): ContractDocument =
      val rule =
        Rule(
          "check-order",
          "Confere pedido",
          None,
          appliesTo,
          RuleSeverity.Warning,
          Enforcement.Advisory
        )
      ContractFixtures.initializedDocument.copy(domains =
        List(Domain("orders", None, None, List(command), List(rule), Nil))
      )
    assertEquals(
      findingsOf(withTargets(Nil)),
      List(ContractCode.RuleTargetRequired -> "domains[0].rules[0].appliesTo")
    )
    assertEquals(ContractFixtures.issuesOf(withTargets(List("create-order"))), Nil)
  }

  test("a blocking rule enforced only by advice is reported") {
    val command = UseCase.Command(
      "create-order",
      "Criar pedido",
      "CreateOrderCommand",
      description = Some("Cria um pedido."),
      effects = NonEmptyList.of(Effect.Create("order")),
      rules = List("order-valid")
    )
    val rule = Rule(
      "order-valid",
      "Pedido válido",
      None,
      List("create-order"),
      RuleSeverity.Blocking,
      Enforcement.Advisory
    )
    val order =
      Entity("order", "Pedido", "Order", "Um pedido.", visibility = Visibility.Authenticated)
    val declared = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(order)),
      domains = List(Domain("main", None, None, List(command), List(rule), Nil))
    )
    assertEquals(
      findingsOf(declared),
      List(ContractCode.BlockingRuleNeedsEnforcement -> "domains[0].rules[0].enforcement")
    )
  }

  test("a notice window is anchored on a datetime field or one end of an interval") {
    val entity = Entity(
      "appointment",
      "Agendamento",
      "Appointment",
      "Uma reserva.",
      List(
        Field("startAt", "Início", ValueShape.DateTime),
        Field("slot", "Horário", ValueShape.DateTimeInterval),
        Field("customerName", "Cliente", ValueShape.Text(minLength = Some(1)))
      ),
      visibility = Visibility.Authenticated
    )
    val cancel = UseCase.Command(
      "cancel-appointment",
      "Cancelar agendamento",
      "CancelAppointmentCommand",
      description = Some("Cancela uma reserva."),
      effects = NonEmptyList.one(Effect.EmitEvent("AppointmentCancelled"))
    )
    def issuesFor(enforcement: Enforcement): List[(DiagnosticCode, String)] =
      val rule = Rule(
        "customer-cancel-window",
        "Cancelamento com antecedência",
        None,
        List(cancel.id),
        RuleSeverity.Blocking,
        enforcement
      )
      val contract = ContractFixtures.initializedDocument.copy(
        header = Some(ContractFixtures.appHeader("Agenda", "Reservas.", IdentityMode.Mixed)),
        model = ContractModel(entities = List(entity)),
        domains = List(Domain("bookings", None, None, List(cancel), List(rule), Nil))
      )
      ContractFixtures
        .issuesOf(contract)
        .filter(_.severity == Severity.Error)
        .map(issue => issue.code -> issue.path)

    val path = "domains[0].rules[0].enforcement"
    assertEquals(
      issuesFor(
        Enforcement.MinTimeBefore(
          "CANCEL_WINDOW_CLOSED",
          "appointment",
          TemporalAnchor("startAt"),
          TimeAmount(3, TimeUnit.Hours)
        )
      ),
      Nil
    )
    assertEquals(
      issuesFor(
        Enforcement.MinTimeBefore(
          "CANCEL_WINDOW_CLOSED",
          "appointment",
          TemporalAnchor("customerName"),
          TimeAmount(3, TimeUnit.Hours)
        )
      ),
      List(ContractCode.MinTimeBeforeAnchorTypeMismatch -> s"$path.anchor")
    )
    def windowAt(anchor: TemporalAnchor): List[(DiagnosticCode, String)] =
      issuesFor(
        Enforcement.MinTimeBefore(
          "CANCEL_WINDOW_CLOSED",
          "appointment",
          anchor,
          TimeAmount(3, TimeUnit.Hours)
        )
      )
    assertEquals(windowAt(TemporalAnchor("slot", Some(IntervalEndpoint.Start))), Nil)
    assertEquals(
      List(TemporalAnchor("slot"), TemporalAnchor("startAt", Some(IntervalEndpoint.Start)))
        .flatMap(windowAt),
      List.fill(2)(ContractCode.MinTimeBeforeAnchorTypeMismatch -> s"$path.anchor")
    )
    assertEquals(
      issuesFor(
        Enforcement.MinTimeBefore(
          "cancel_window_closed",
          "appointment",
          TemporalAnchor("startAt"),
          TimeAmount(3, TimeUnit.Hours)
        )
      ),
      List(ContractCode.InvalidErrorCode -> s"$path.code")
    )
  }

  test("a declared notice window says out loud that no framework value carries it") {
    val entity = Entity(
      "appointment",
      "Agendamento",
      "Appointment",
      "Uma reserva.",
      List(Field("startAt", "Início", ValueShape.DateTime)),
      visibility = Visibility.Authenticated
    )
    val cancel = UseCase.Command(
      "cancel-appointment",
      "Cancelar agendamento",
      "CancelAppointmentCommand",
      description = Some("Cancela o agendamento."),
      args = List(Field("appointmentId", "Agendamento", ValueShape.Reference("appointment"))),
      effects = NonEmptyList.of(Effect.EmitEvent("AppointmentCancelled"))
    )
    val rule = Rule(
      "customer-cancel-window",
      "Cancelamento com antecedência",
      None,
      List(cancel.id),
      RuleSeverity.Blocking,
      Enforcement.MinTimeBefore(
        "CANCEL_WINDOW_CLOSED",
        "appointment",
        TemporalAnchor("startAt"),
        TimeAmount(3, TimeUnit.Hours)
      )
    )
    val contract = ContractFixtures.initializedDocument.copy(
      header = Some(ContractFixtures.appHeader("Agenda", "Reservas.", IdentityMode.Mixed)),
      model = ContractModel(entities = List(entity)),
      domains = List(Domain("bookings", None, None, List(cancel), List(rule), Nil))
    )
    assertEquals(
      ContractFixtures
        .issuesOf(contract)
        .map(issue => (issue.code, issue.path, issue.severity, issue.message)),
      List(
        (
          ContractCode.UnsupportedFacet,
          "domains[0].rules[0].enforcement.atLeast",
          Severity.Warning,
          "a lead time of 3 hours is declared but no framework value carries it; nothing " +
            "compares the handler's own comparison against this number"
        )
      )
    )
  }
