package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

final class LifecycleValidationSpec extends FunSuite:
  import ContractFixtures.findingsOf

  private val status = ContractEnum(
    "ticket-status",
    "Estado",
    "TicketStatus",
    "Estado do chamado.",
    NonEmptyList.of(
      EnumValue("open", "Aberto", "Open", "Aberto."),
      EnumValue("closed", "Fechado", "Closed", "Fechado.")
    )
  )

  private val closure = Entity(
    "ticket-closure",
    "Fechamento",
    "TicketClosure",
    "Um fechamento registrado.",
    List(
      Field(
        "ticketId",
        "Chamado",
        ValueShape.Reference("ticket"),
        referenceSemantics = Some(ReferenceSemantics.Identity())
      ),
      Field("fromStatus", "De", ValueShape.EnumRef("ticket-status")),
      Field("toStatus", "Para", ValueShape.EnumRef("ticket-status"))
    ),
    recordKind = RecordKind.ImmutableRecord,
    visibility = Visibility.Authenticated
  )

  private val fact =
    TransitionFact("ticket-closure", "ticketId", Some("fromStatus"), Some("toStatus"))

  private val close = Transition(
    "close",
    NonEmptyList.of("open"),
    "closed",
    "TicketCloseCommand",
    facts = List(fact)
  )

  private val ticket = Entity(
    "ticket",
    "Chamado",
    "Ticket",
    "Um chamado.",
    List(
      Field("status", "Estado", ValueShape.EnumRef("ticket-status")),
      Field(
        "ownerId",
        "Dono",
        ValueShape.Reference("user"),
        referenceSemantics = Some(ReferenceSemantics.Identity())
      )
    ),
    lifecycle = Some(Lifecycle("status", "ticket-status", "open", List(close))),
    recordKind = RecordKind.LifecycleRecord,
    visibility = Visibility.Authenticated
  )

  private val closeTicket = UseCase.Command(
    "close-ticket",
    "Fechar chamado",
    "CloseTicketCommand",
    description = Some("Fecha o chamado."),
    args = List(Field("ticketId", "Chamado", ValueShape.Reference("ticket"))),
    effects = NonEmptyList.of(Effect.Transition("ticket", "close"))
  )

  private def document(
      ticketEntity: Entity = ticket,
      closureEntity: Entity = closure,
      cases: List[UseCase] = List(closeTicket)
  ): ContractDocument =
    ContractFixtures.initializedDocument.copy(
      model = ContractModel(List(ticketEntity, closureEntity), List(status)),
      domains = List(Domain("tickets", None, None, cases, Nil, Nil))
    )

  private def withTransition(transition: Transition): Entity =
    ticket.copy(lifecycle = ticket.lifecycle.map(_.copy(transitions = List(transition))))

  private val transitionPath = "model.entities[0].lifecycle.transitions[0]"

  test("a lifecycle whose state field, edges and facts line up raises nothing") {
    assertEquals(findingsOf(document()), Nil)
  }

  test("the state field must use the lifecycle's enum") {
    val textStatus = ticket.copy(fields =
      ticket.fields.map(field =>
        if field.name == "status" then field.copy(`type` = ValueShape.Text()) else field
      )
    )
    assertEquals(
      findingsOf(document(ticketEntity = textStatus)),
      List(ContractCode.LifecycleFieldTypeMismatch -> "model.entities[0].lifecycle.field")
    )
  }

  test("a transition ref must be the one derived from its entity and id") {
    assertEquals(
      findingsOf(document(ticketEntity = withTransition(close.copy(ref = "CloseItCommand")))),
      List(ContractCode.TransitionRefMismatch -> s"$transitionPath.ref")
    )
  }

  test("owner access on a transition must name the lifecycle's own entity") {
    val ownerElsewhere = close.copy(access = Access.Owner("ownerId", "ticket-closure"))
    assertEquals(
      findingsOf(document(ticketEntity = withTransition(ownerElsewhere))),
      List(ContractCode.OwnerEntityMismatch -> s"$transitionPath.access.entity")
    )
    val ownerHere = close.copy(access = Access.Owner("ownerId", "ticket"))
    assertEquals(findingsOf(document(ticketEntity = withTransition(ownerHere))), Nil)
  }

  test("a transition fact must target an immutable record") {
    assertEquals(
      findingsOf(document(closureEntity = closure.copy(recordKind = RecordKind.CurrentState))),
      List(ContractCode.TransitionFactNotImmutable -> s"$transitionPath.facts[0].entity")
    )
  }

  test("a transition fact's subject must reference the lifecycle's entity") {
    val wrongSubject = close.copy(facts = List(fact.copy(subjectField = "fromStatus")))
    assertEquals(
      findingsOf(document(ticketEntity = withTransition(wrongSubject))),
      List(ContractCode.TransitionFactSubjectMismatch -> s"$transitionPath.facts[0].subjectField")
    )
  }

  test("a transition fact's edge fields must use the lifecycle's enum") {
    List("fromStatus", "toStatus").foreach { edgeField =>
      val textEdge = closure.copy(fields =
        closure.fields.map(field =>
          if field.name == edgeField then field.copy(`type` = ValueShape.Text()) else field
        )
      )
      assertEquals(
        ContractFixtures
          .issuesOf(document(closureEntity = textEdge))
          .map(issue => (issue.code, issue.path, issue.message)),
        List(
          (
            ContractCode.TransitionFactEdgeTypeMismatch,
            s"$transitionPath.facts[0]",
            s"edge field '$edgeField' must use lifecycle enum 'ticket-status'"
          )
        )
      )
    }
  }

  test("an edge no use case drives may only be a plain door") {
    val publicDoor = withTransition(close.copy(access = Access.Public))
    assertEquals(
      findingsOf(document(ticketEntity = publicDoor, cases = Nil)),
      List(ContractCode.TransitionWithoutOwner -> transitionPath)
    )
    assertEquals(findingsOf(document(cases = Nil)), Nil)
  }

  test("an orphan edge names every rich access or rule it declares") {
    val noteTicket = UseCase.Command(
      "note-ticket",
      "Anotar chamado",
      "NoteTicketCommand",
      description = Some("Anota o chamado."),
      args = List(Field("ticketId", "Chamado", ValueShape.Reference("ticket"))),
      effects = NonEmptyList.of(Effect.EmitEvent("TicketNoted"))
    )
    val mayClose = Rule(
      "may-close",
      "Pode fechar",
      None,
      List(noteTicket.id),
      RuleSeverity.Warning,
      Enforcement.Advisory
    )
    val mayReopen = mayClose.copy(id = "may-reopen", title = "Pode reabrir")
    def orphanFindings(transition: Transition): List[Diagnostic] =
      val orphan = document(ticketEntity = withTransition(transition), cases = Nil)
      val withRule =
        orphan.copy(domains =
          List(Domain("tickets", None, None, List(noteTicket), List(mayClose, mayReopen), Nil))
        )
      ContractFixtures.issuesOf(withRule)
    val problemsByTransition = List(
      close.copy(access = Access.Public) -> "anonymously reachable 'public' access",
      close.copy(access = Access.Custom("may-close")) -> "'custom' access",
      close.copy(access = Access.Owner("ownerId", "ticket")) -> "'owner' access",
      close.copy(rules = List("may-close")) -> "rule(s) 'may-close'",
      close.copy(rules = List("may-close", "may-reopen")) -> "rule(s) 'may-close', 'may-reopen'",
      close.copy(access = Access.Public, rules = List("may-close")) ->
        "anonymously reachable 'public' access and rule(s) 'may-close'"
    )
    val ownerHint = "Declare effect {kind: transition, entity: ticket, transition: close}"
    problemsByTransition.foreach { (transition, problems) =>
      val reported = orphanFindings(transition)
      assertEquals(
        reported.map(issue => issue.path -> issue.message),
        List(
          transitionPath -> s"transition 'close' declares $problems but no use case owns the edge"
        )
      )
      assert(reported.forall(_.hint.exists(_.startsWith(ownerHint))), reported)
    }
  }
