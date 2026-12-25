package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

final class UseCaseValidationSpec extends FunSuite:
  import ContractFixtures.findingsOf

  test("a query no navigation uses warns that it has no page edge") {
    val listQuery = UseCase.ExternalQuery(
      "list-slots",
      "Listar horários",
      "ListSlotsQuery",
      description = Some("Lista os horários."),
      result = ValueShape.Text()
    )
    val book = UseCase.Command(
      "book-slot",
      "Reservar horário",
      "BookSlotCommand",
      description = Some("Reserva um horário."),
      effects = NonEmptyList.of(Effect.Create("slot"))
    )
    def navigation(triggers: List[String], uses: List[String]): UseCase.Navigation =
      UseCase.Navigation(
        "booking",
        "Página de reserva",
        "BookingPage",
        route = "/",
        description = Some("Reserva horários."),
        triggers = triggers,
        uses = uses
      )
    def validate(navigationCase: UseCase): List[(DiagnosticCode, String)] =
      val contract = ContractFixtures.initializedDocument.copy(
        model = ContractModel(entities =
          List(
            Entity("slot", "Horário", "Slot", "Um horário.", visibility = Visibility.Authenticated)
          )
        ),
        domains = List(Domain("main", None, None, List(listQuery, book, navigationCase), Nil, Nil))
      )
      findingsOf(contract)

    assertEquals(validate(navigation(List("book-slot"), List("list-slots"))), Nil)
    assertEquals(
      validate(navigation(List("book-slot"), Nil)),
      List(ContractCode.QueryWithoutPageEdge -> "domains[0].cases[0]")
    )
  }

  test("a live query is valid on a page's uses and an error without one") {
    val openSlots = UseCase.LiveQuery(
      "open-slots",
      "Horários livres",
      "OpenSlotsQuery",
      description = Some("Conta os horários livres."),
      result = ValueShape.Integer()
    )
    def validate(uses: List[String]): List[Diagnostic] =
      val page = UseCase.Navigation(
        "booking",
        "Página de reserva",
        "BookingPage",
        route = "/",
        description = Some("Reserva horários."),
        uses = uses
      )
      ContractFixtures.issuesOf(
        ContractFixtures.initializedDocument.copy(domains =
          List(Domain("main", None, None, List(openSlots, page), Nil, Nil))
        )
      )

    assertEquals(validate(List("open-slots")), Nil)
    val withoutPage = validate(Nil)
    assertEquals(
      withoutPage.map(issue => (issue.code, issue.path, issue.severity)),
      List((ContractCode.LiveQueryWithoutPageEdge, "domains[0].cases[0]", Severity.Error))
    )
  }

  test("page-less queries report in declaration order, whatever their type") {
    val openSlots = UseCase.LiveQuery(
      "open-slots",
      "Horários livres",
      "OpenSlotsQuery",
      description = Some("Conta os horários livres."),
      result = ValueShape.Integer()
    )
    val addressLookup = UseCase.ExternalQuery(
      "address-lookup",
      "Busca de endereço",
      "AddressLookupQuery",
      description = Some("Busca o endereço de um CEP."),
      result = ValueShape.Text()
    )
    assertEquals(
      ContractFixtures.findingsOf(
        ContractFixtures.initializedDocument.copy(domains =
          List(Domain("main", None, None, List(openSlots, addressLookup), Nil, Nil))
        )
      ),
      List(
        ContractCode.LiveQueryWithoutPageEdge -> "domains[0].cases[0]",
        ContractCode.QueryWithoutPageEdge -> "domains[0].cases[1]"
      )
    )
  }

  test("a case's title comes first, its subcases' findings next, its description last") {
    def command(id: String, subcases: List[UseCase] = Nil): UseCase.Command =
      UseCase.Command(
        id,
        id.capitalize,
        s"${id.capitalize}Command",
        description = Some(s"Runs $id."),
        subcases = subcases,
        effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
      )
    val parent = command("parent", List(command("child", List(command("grandchild")))))
      .copy(title = " ", description = None)
    val document = ContractFixtures.initializedDocument.copy(domains =
      List(Domain("main", None, None, List(parent), Nil, Nil))
    )
    assertEquals(
      findingsOf(document),
      List(
        ContractCode.TitleRequired -> "domains[0].cases[0].title",
        ContractCode.SubcaseDepthExceeded -> "domains[0].cases[0].subcases[0].subcases",
        ContractCode.UseCaseDescriptionRecommended -> "domains[0].cases[0].description"
      )
    )
  }

  test("record kinds constrain update and delete effects") {
    val receipt = Entity(
      "receipt",
      "Recibo",
      "Receipt",
      "Uma transação concluída.",
      fields = List(Field("total", "Total", ValueShape.Integer())),
      recordKind = RecordKind.ImmutableRecord,
      visibility = Visibility.Authenticated
    )
    val update = UseCase.Command(
      "rewrite-receipt",
      "Reescrever recibo",
      "RewriteReceiptCommand",
      description = Some("Reescreve o recibo."),
      effects = NonEmptyList.of(Effect.Update("receipt"))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(receipt)),
      domains = List(Domain("main", None, None, List(update), Nil, Nil))
    )
    assertEquals(
      findingsOf(contract),
      List(ContractCode.RecordUpdateForbidden -> "domains[0].cases[0].effects[0].entity")
    )

    val booking = Entity(
      "booking",
      "Agendamento",
      "Booking",
      "Compromisso aceito.",
      fields = List(Field("status", "Status", ValueShape.EnumRef("booking-status"))),
      lifecycle = Some(Lifecycle("status", "booking-status", "confirmed", Nil)),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )
    val delete = UseCase.Command(
      "delete-booking",
      "Excluir agendamento",
      "DeleteBookingCommand",
      description = Some("Exclui o agendamento."),
      effects = NonEmptyList.of(Effect.Delete("booking"))
    )
    val deleteContract = ContractFixtures.initializedDocument.copy(
      model = ContractModel(
        entities = List(booking),
        enums = List(
          ContractEnum(
            "booking-status",
            "Status",
            "BookingStatus",
            "Estado do agendamento.",
            NonEmptyList.of(EnumValue("confirmed", "Confirmado", "Confirmed", "Foi confirmado."))
          )
        )
      ),
      domains = List(Domain("main", None, None, List(delete), Nil, Nil))
    )
    assertEquals(
      findingsOf(deleteContract),
      List(ContractCode.LifecycleDeleteStateRequired -> "domains[0].cases[0].effects[0].entity")
    )
  }

  test("a durable immutable record cannot be deleted") {
    val receipt = Entity(
      "receipt",
      "Recibo",
      "Receipt",
      "Uma transação concluída.",
      recordKind = RecordKind.ImmutableRecord,
      visibility = Visibility.Authenticated
    )
    def deleting(durability: Durability): ContractDocument =
      ContractFixtures.initializedDocument.copy(
        model = ContractModel(entities = List(receipt.copy(durability = durability))),
        domains = List(
          Domain(
            "main",
            None,
            None,
            List(
              UseCase.Command(
                "discard-receipt",
                "Descartar recibo",
                "DiscardReceiptCommand",
                description = Some("Descarta o recibo."),
                effects = NonEmptyList.of(Effect.Delete("receipt"))
              )
            ),
            Nil,
            Nil
          )
        )
      )
    assertEquals(
      findingsOf(deleting(Durability.Durable)),
      List(ContractCode.DurableRecordDeleteForbidden -> "domains[0].cases[0].effects[0].entity")
    )
    assertEquals(ContractFixtures.issuesOf(deleting(Durability.Ephemeral)), Nil)
  }

  test("a transition effect needs a lifecycle record, which only skipping the schema reaches") {
    val status = ContractEnum(
      "ticket-status",
      "Estado",
      "TicketStatus",
      "Estado do chamado.",
      NonEmptyList.of(
        EnumValue("open", "Aberto", "Open", "Aberto."),
        EnumValue("closed", "Fechado", "Closed", "Fechado.")
      )
    )
    val ticket = Entity(
      "ticket",
      "Chamado",
      "Ticket",
      "Um chamado.",
      List(Field("status", "Estado", ValueShape.EnumRef("ticket-status"))),
      lifecycle = Some(
        Lifecycle(
          "status",
          "ticket-status",
          "open",
          List(Transition("close", NonEmptyList.of("open"), "closed", "TicketCloseCommand"))
        )
      ),
      visibility = Visibility.Authenticated
    )
    val close = UseCase.Command(
      "close-ticket",
      "Fechar chamado",
      "CloseTicketCommand",
      description = Some("Fecha o chamado."),
      effects = NonEmptyList.of(Effect.Transition("ticket", "close"))
    )
    def withRecordKind(recordKind: RecordKind): ContractDocument =
      ContractFixtures.initializedDocument.copy(
        model = ContractModel(List(ticket.copy(recordKind = recordKind)), List(status)),
        domains = List(Domain("main", None, None, List(close), Nil, Nil))
      )
    val currentState = ContractFixtures.resolvedReferences(withRecordKind(RecordKind.CurrentState))
    assertEquals(
      ContractValidator.validate(currentState).map(issue => issue.code -> issue.path),
      List(
        ContractCode.TransitionRequiresLifecycleRecord -> "domains[0].cases[0].effects[0].entity"
      )
    )
    assertEquals(ContractFixtures.issuesOf(withRecordKind(RecordKind.LifecycleRecord)), Nil)
  }

  test("a command with temporal language must choose a scheduling mechanism") {
    val command = UseCase.Command(
      "schedule-order",
      "Agendar pedido",
      "ScheduleOrderCommand",
      description = Some("Agenda um pedido futuro usando token."),
      access = Access.Public,
      effects = NonEmptyList.of(Effect.EmitEvent("OrderScheduled"))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      domains = List(Domain("main", None, None, List(command), Nil, Nil))
    )
    assertEquals(
      findingsOf(contract),
      List(ContractCode.ScheduleRequired -> "domains[0].cases[0].schedule")
    )

    val complete = ContractFixtures.initializedDocument.copy(domains =
      List(
        Domain(
          "main",
          None,
          None,
          List(command.copy(schedule = Some(ScheduleMechanism.Delayed))),
          Nil,
          Nil
        )
      )
    )
    assertEquals(findingsOf(complete), Nil)
  }

  test("owner access names an argument that references its entity") {
    val entity = Entity(
      "order",
      "Pedido",
      "Order",
      "Pedido do cliente.",
      List(Field("number", "Número", ValueShape.Text())),
      visibility = Visibility.Authenticated
    )
    val command = UseCase.Command(
      "open-order",
      "Abrir pedido",
      "OpenOrderCommand",
      description = Some("Abre o pedido."),
      args = List(Field("order", "Pedido", ValueShape.Text())),
      access = Access.Owner("order", "order"),
      effects = NonEmptyList.of(Effect.Update("order"))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(entity)),
      domains = List(Domain("main", None, None, List(command), Nil, Nil))
    )
    assertEquals(
      findingsOf(contract),
      List(ContractCode.OwnerArgumentTypeMismatch -> "domains[0].cases[0].access.argument")
    )
  }

  test("every repeat of an argument name is reported as one block, never the first declaration") {
    def withArgumentFields(arguments: List[Field]): ContractDocument =
      val command = UseCase.Command(
        "register",
        "Registrar",
        "RegisterCommand",
        description = Some("Registra."),
        args = arguments,
        effects = NonEmptyList.of(Effect.EmitEvent("Registered"))
      )
      ContractFixtures.initializedDocument.copy(domains =
        List(Domain("main", None, None, List(command), Nil, Nil))
      )
    def withArguments(names: String*): ContractDocument =
      withArgumentFields(
        names.toList.zipWithIndex.map((name, index) =>
          Field(name, s"Argumento $index", ValueShape.Text())
        )
      )
    assertEquals(
      findingsOf(withArguments("note", "code", "note", "note")),
      List(
        ContractCode.DuplicateArgument -> "domains[0].cases[0].args[2].name",
        ContractCode.DuplicateArgument -> "domains[0].cases[0].args[3].name"
      )
    )
    val blankLabelledFirst = withArgumentFields(
      List(
        Field("note", " ", ValueShape.Text()),
        Field("code", "Código", ValueShape.Text()),
        Field("note", "Nota", ValueShape.Text())
      )
    )
    assertEquals(
      findingsOf(blankLabelledFirst),
      List(
        ContractCode.DuplicateArgument -> "domains[0].cases[0].args[2].name",
        ContractCode.LabelRequired -> "domains[0].cases[0].args[0].label"
      )
    )
    assertEquals(ContractFixtures.issuesOf(withArguments("note", "code")), Nil)
  }

  test("an effect's cardinality max cannot be below its min") {
    def withCardinality(cardinality: Cardinality): ContractDocument =
      val command = UseCase.Command(
        "register",
        "Registrar",
        "RegisterCommand",
        description = Some("Registra."),
        effects = NonEmptyList.of(Effect.EmitEvent("Registered", cardinality))
      )
      ContractFixtures.initializedDocument.copy(domains =
        List(Domain("main", None, None, List(command), Nil, Nil))
      )
    assertEquals(
      findingsOf(withCardinality(Cardinality(3, Some(1)))),
      List(ContractCode.InvalidCardinality -> "domains[0].cases[0].effects[0].cardinality")
    )
    assertEquals(ContractFixtures.issuesOf(withCardinality(Cardinality(1, Some(3)))), Nil)
  }
