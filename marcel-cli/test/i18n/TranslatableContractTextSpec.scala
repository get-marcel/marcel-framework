package marcel.cli.i18n

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.load.*
import marcel.cli.contract.model.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.file.{Files, Path}

/** Covers extraction of translatable contract entries. */
class TranslatableContractTextSpec extends FunSuite:

  /** Validate the fixture with its adjacent schema. */
  private lazy val contract: Contract =
    val repository = Path.of(".").toAbsolutePath.normalize
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-contractEntries"))
    val studio = workspace.resolve(WorkspaceLayout.StudioDirectory)
    Files.createDirectories(studio)
    Files.copy(
      repository.resolve("marcel-cli/test/fixtures/pending-scaffold/reference.use-cases.json"),
      workspace.appContract
    )
    Files.copy(
      repository.resolve("framework/contract/app-contract.schema.json"),
      studio.resolve("app-contract.schema.json")
    )
    ContractLoader.load(workspace) match
      case Left(rejected) => fail(rejected.report.issues.mkString("\n"))
      case Right(loaded) => loaded.contract

  private lazy val contractEntries: List[ContractEntry] = TranslatableContractText.entries(contract)

  private def keys: List[String] = contractEntries.map(_.path.render)

  test("transition action titles use the entity and transition stable IDs") {
    val document = ContractFixtures.valid
    val appointment =
      document.model.entities.find(_.id == "appointment").getOrElse(fail("appointment missing"))
    val lifecycle = appointment.lifecycle.getOrElse(fail("lifecycle missing"))
    val titled =
      appointment.copy(lifecycle = Some(lifecycle.copy(transitions = lifecycle.transitions.map {
        case transition if transition.id == "cancel" =>
          transition.copy(title = Some(NonBlankText.unsafe("Cancel booking")))
        case transition => transition
      })))
    val updated = document.copy(model =
      document.model.copy(entities = titled :: document.model.entities.filterNot(_.id == titled.id))
    )
    assertEquals(
      rendered(updated).filter(_._1.contains(".transitions.")),
      List(("entities.appointment.transitions.cancel.title", "Cancel booking", true))
    )
  }

  test("every contractEntries field is addressed by its STABLE id, never by position") {
    assert(keys.contains("app"), clues(keys.take(10)))
    assert(keys.contains("entities.service.title"))
    assert(keys.contains("entities.service.fields.name.label"))
    assert(keys.exists(_.startsWith("useCases.")), clues(keys.filter(_.startsWith("useCases."))))
  }

  /** IDs, refs, and enforcement codes are machine fields, not translations. */
  test("machine fields are absent") {
    val machine = List(".id", ".ref", ".name", ".scope", ".key", "enforcement.code")
    machine.foreach(field =>
      assert(!keys.exists(_.endsWith(field)), clues(field, keys.filter(_.endsWith(field))))
    )
  }

  private val optionalProseKeys = List(
    "domains.booking.title",
    "domains.booking.description",
    "useCases.cancel-flow.description",
    "rules.cancel-window.description"
  )

  private def entriesWithOptionalProse(prose: String): List[ContractEntry] =
    val valid = ContractFixtures.valid
    val document = valid.copy(domains = valid.domains.map {
      case booking if booking.id == "booking" =>
        booking.copy(
          title = Some(prose),
          description = Some(prose),
          cases = booking.cases.map {
            case command: UseCase.Command => command.copy(description = Some(prose))
            case useCase => useCase
          },
          rules = booking.rules.map(_.copy(description = Some(prose)))
        )
      case domain => domain
    })
    TranslatableContractText.entries(ContractFixtures.resolvedOnlyContract(document))

  test("a blank English value in optional prose contributes no entry") {
    ContractFixtures.blankProse.foreach { blank =>
      val entries = entriesWithOptionalProse(blank)
      val clue = blank.map(_.toInt)
      assertEquals(entries.filter(entry => NonBlankText.isBlank(entry.english)), Nil, clue)
      assertEquals(
        optionalProseKeys.filter(entries.map(_.path.render).contains),
        Nil,
        clue
      )
    }
    ContractFixtures.nonBlankProse.foreach { prose =>
      val renderedKeys = entriesWithOptionalProse(prose).map(_.path.render)
      assertEquals(optionalProseKeys.filterNot(renderedKeys.contains), Nil, prose)
    }
  }

  test("keys are unique") {
    assertEquals(keys.distinct.size, keys.size, clues(keys.diff(keys.distinct)))
  }

  /** Mermaid is optional and falls back to its English source. */
  test("only a diagram's mermaid is optional") {
    val optional = contractEntries.filterNot(_.isRequired).map(_.path.render)
    assert(optional.forall(_.endsWith(".mermaid")), clues(optional))
    assertEquals(
      rendered(document).filterNot(_._3).map(_._1),
      List("diagrams.ticket-flow.mermaid", "diagrams.ticket-sketch.mermaid")
    )
  }

  private def rendered(document: ContractDocument): List[(String, String, Boolean)] =
    TranslatableContractText
      .entries(ContractFixtures.resolvedOnlyContract(document))
      .map(entry => (entry.path.render, entry.english, entry.isRequired))

  private val dueAt = Field("dueAt", "Prazo", ValueShape.DateTime)

  private val ticket = Entity(
    "ticket",
    "Ticket",
    "Ticket",
    "Um ticket.",
    List(
      dueAt,
      Field(
        "notes",
        "Notas",
        ValueShape.ObjectOf(
          List(Field("body", "Corpo", ValueShape.Text(), description = Some("O corpo.")))
        ),
        description = Some("Notas do ticket.")
      ),
      Field(
        "tags",
        "Etiquetas",
        ValueShape.ListOf(ValueShape.ObjectOf(List(Field("text", "Texto", ValueShape.Text()))))
      ),
      Field("payload", "Dados", ValueShape.JsonValue(Some("Dados livres.")))
    ),
    visibility = Visibility.Authenticated
  )

  private val remind = UseCase.Command(
    "remind",
    "Lembrar",
    "RemindCommand",
    NonEmptyList.of(Effect.Create("ticket")),
    args = List(Field("note", "Nota", ValueShape.Text()))
  )

  private val listTickets = UseCase.ExternalQuery(
    "list-tickets",
    "Listar tickets",
    "ListTicketsQuery",
    ValueShape.ListOf(ValueShape.ObjectOf(List(Field("title", "Título", ValueShape.Text())))),
    description = Some("Lista os tickets."),
    precondition = Some("Há tickets."),
    postcondition = Some(" "),
    args = List(Field("limit", "Limite", ValueShape.Integer()))
  )

  private val ticketsPage = UseCase.Navigation(
    "tickets-page",
    "Página de tickets",
    "TicketsPage",
    "/tickets",
    description = Some("Mostra os tickets."),
    precondition = Some("Há um agente."),
    postcondition = Some("Os tickets aparecem.")
  )

  private val priority = ContractEnum(
    "priority",
    "Prioridade",
    "Priority",
    "A prioridade.",
    NonEmptyList.of(
      EnumValue("low", "Baixa", "Low", "Pode esperar."),
      EnumValue("high", "Alta", "High", "")
    )
  )

  private def temporalRule(id: String, action: TemporalAction): ContractTemporalRule =
    ContractTemporalRule(
      id,
      s"Regra $id",
      s"Descreve $id.",
      NonEmptyList.of("remind"),
      "ticket",
      id,
      TemporalAnchor("dueAt"),
      AlreadyPast.Skip,
      action = action
    )

  private val escalate = TemporalAction.Escalate(
    NonEmptyList.of(
      ContractTemporalStep(
        "first",
        "Primeiro aviso",
        Some("Avisa uma vez."),
        TemporalOffset.At,
        NonEmptyList.of(TemporalEmission("TicketDue", Some("O ticket venceu.")))
      ),
      ContractTemporalStep(
        "second",
        "Segundo aviso",
        None,
        TemporalOffset
          .Shifted(TemporalDirection.After, ContractFixtures.span(1, TemporalUnit.Hours)),
        NonEmptyList.of(TemporalEmission("TicketLate"))
      )
    )
  )

  private val document = ContractFixtures.initializedDocument.copy(
    model = ContractModel(
      List(ticket),
      List(priority),
      List(Role("agent", "Agente", "agent", "Atende tickets."))
    ),
    domains = List(
      Domain(
        "support",
        Some("Suporte"),
        Some("Atendimento."),
        List(listTickets, remind, ticketsPage),
        List(
          Rule(
            "on-time",
            "No prazo",
            Some("Lembra antes do prazo."),
            List("remind"),
            RuleSeverity.Blocking,
            Enforcement.Validation("TOO_LATE")
          )
        ),
        List(
          Diagram(
            "ticket-flow",
            DiagramType.Flow,
            "Fluxo do ticket",
            Some("Como um ticket anda."),
            mermaid = "flowchart LR\n  open --> closed"
          ),
          Diagram("ticket-sketch", DiagramType.Flow, "Esboço", None, mermaid = " ")
        )
      )
    ),
    temporalRules = List(
      temporalRule("escalation", escalate),
      temporalRule(
        "emission",
        TemporalAction.Emit(NonEmptyList.of(TemporalEmission("TicketDue", Some("Venceu."))))
      )
    )
  )

  test("entries follow contract order through shapes, navigation, temporal actions and diagrams") {
    assertEquals(
      rendered(document),
      List(
        ("app", "Test app", true),
        ("description", "A contract under test.", true),
        ("entities.ticket.title", "Ticket", true),
        ("entities.ticket.description", "Um ticket.", true),
        ("entities.ticket.fields.dueAt.label", "Prazo", true),
        ("entities.ticket.fields.notes.label", "Notas", true),
        ("entities.ticket.fields.notes.description", "Notas do ticket.", true),
        ("entities.ticket.fields.notes.type.fields.body.label", "Corpo", true),
        ("entities.ticket.fields.notes.type.fields.body.description", "O corpo.", true),
        ("entities.ticket.fields.tags.label", "Etiquetas", true),
        ("entities.ticket.fields.tags.type.items.fields.text.label", "Texto", true),
        ("entities.ticket.fields.payload.label", "Dados", true),
        ("entities.ticket.fields.payload.type.description", "Dados livres.", true),
        ("enums.priority.title", "Prioridade", true),
        ("enums.priority.description", "A prioridade.", true),
        ("enums.priority.values.low.title", "Baixa", true),
        ("enums.priority.values.low.description", "Pode esperar.", true),
        ("enums.priority.values.high.title", "Alta", true),
        ("roles.agent.title", "Agente", true),
        ("roles.agent.description", "Atende tickets.", true),
        ("useCases.list-tickets.title", "Listar tickets", true),
        ("useCases.list-tickets.description", "Lista os tickets.", true),
        ("useCases.list-tickets.precondition", "Há tickets.", true),
        ("useCases.list-tickets.args.limit.label", "Limite", true),
        ("useCases.list-tickets.result.items.fields.title.label", "Título", true),
        ("useCases.remind.title", "Lembrar", true),
        ("useCases.remind.args.note.label", "Nota", true),
        ("useCases.tickets-page.title", "Página de tickets", true),
        ("useCases.tickets-page.description", "Mostra os tickets.", true),
        ("useCases.tickets-page.precondition", "Há um agente.", true),
        ("useCases.tickets-page.postcondition", "Os tickets aparecem.", true),
        ("rules.on-time.title", "No prazo", true),
        ("rules.on-time.description", "Lembra antes do prazo.", true),
        ("temporalRules.escalation.title", "Regra escalation", true),
        ("temporalRules.escalation.description", "Descreve escalation.", true),
        ("temporalRules.escalation.steps.first.title", "Primeiro aviso", true),
        ("temporalRules.escalation.steps.first.description", "Avisa uma vez.", true),
        (
          "temporalRules.escalation.steps.first.emissions.TicketDue.description",
          "O ticket venceu.",
          true
        ),
        ("temporalRules.escalation.steps.second.title", "Segundo aviso", true),
        ("temporalRules.emission.title", "Regra emission", true),
        ("temporalRules.emission.description", "Descreve emission.", true),
        ("temporalRules.emission.emissions.TicketDue.description", "Venceu.", true),
        ("domains.support.title", "Suporte", true),
        ("domains.support.description", "Atendimento.", true),
        ("diagrams.ticket-flow.title", "Fluxo do ticket", true),
        ("diagrams.ticket-flow.description", "Como um ticket anda.", true),
        ("diagrams.ticket-flow.mermaid", "flowchart LR\n  open --> closed", false),
        ("diagrams.ticket-sketch.title", "Esboço", true),
        ("diagrams.ticket-sketch.mermaid", " ", false)
      )
    )
  }

  test("a live query yields its title, description, argument labels and result labels") {
    val openTickets = UseCase.LiveQuery(
      "count-open-tickets",
      "Contar tickets abertos",
      "CountOpenTicketsQuery",
      ValueShape.ObjectOf(List(Field("total", "Total", ValueShape.Integer()))),
      description = Some("Conta os tickets abertos."),
      args = List(Field("since", "Desde", ValueShape.Date))
    )
    val live = ContractFixtures.initializedDocument.copy(
      domains = List(Domain("support", None, None, List(openTickets), Nil, Nil))
    )
    assertEquals(
      rendered(live),
      List(
        ("app", "Test app", true),
        ("description", "A contract under test.", true),
        ("useCases.count-open-tickets.title", "Contar tickets abertos", true),
        ("useCases.count-open-tickets.description", "Conta os tickets abertos.", true),
        ("useCases.count-open-tickets.args.since.label", "Desde", true),
        ("useCases.count-open-tickets.result.fields.total.label", "Total", true)
      )
    )
  }
