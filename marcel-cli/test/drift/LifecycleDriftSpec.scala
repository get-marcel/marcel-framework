package marcel.cli.drift

import cats.data.{NonEmptyList, NonEmptySet}
import io.circe.Json
import io.circe.syntax.*
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

final class LifecycleDriftSpec extends FunSuite:
  private val source = SourceLocation("shared/Entities.scala", 10)

  private val archive =
    Transition("archive", NonEmptyList.of("draft"), "archived", "TicketArchiveCommand")

  private def documentWithLifecycle(
      transition: Transition,
      roles: List[Role] = Nil
  ): ContractDocument =
    val status = ContractEnum(
      "status",
      "Estado",
      "TicketStatus",
      "Estado do ticket.",
      NonEmptyList.of(
        EnumValue("draft", "Rascunho", "Draft", "Rascunho."),
        EnumValue("archived", "Arquivado", "Archived", "Arquivado.")
      )
    )
    val entity = Entity(
      "ticket",
      "Ticket",
      "Ticket",
      "Um ticket.",
      List(Field("status", "Estado", ValueShape.EnumRef("status"))),
      lifecycle = Some(Lifecycle("status", "status", "draft", List(transition))),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )
    ContractFixtures.initializedDocument.copy(model =
      ContractModel(List(entity), List(status), roles)
    )

  private val inspectedTicket = AppContractSnapshot(
    entities = List(
      ActualEntity("Ticket", List(ActualField("status", "TicketStatus", "TicketStatus")), source)
    ),
    enums = List(ActualEnum("TicketStatus", List("Draft", "Archived"), source)),
    schemaLabels = List(ActualSchemaLabel("Ticket", "tickets"))
  )

  private def missingLifecycleHints(contract: Contract): List[Option[String]] =
    ContractDiff
      .compare(contract, inspectedTicket)
      .filter(_.code == DriftCode.MissingLifecycleDeclaration)
      .map(_.hint)

  test("a lifecycle issue blocks the diff and replaces the misleading missing-declaration hint") {
    val snapshot = inspectedTicket.copy(lifecycleIssues =
      List(
        ActualLifecycleIssue(
          "Ticket",
          DriftCode.AmbiguousLifecycleDeclaration,
          "two state machines",
          source
        )
      )
    )
    val found = ContractDiff.compare(
      ContractFixtures.loadedContract(documentWithLifecycle(archive)),
      snapshot
    )
    val ambiguous = found
      .find(_.code == DriftCode.AmbiguousLifecycleDeclaration)
      .getOrElse(fail("ambiguity not reported"))
    assertEquals(ambiguous.severity, Severity.Error)
    assertEquals(ambiguous.path, "model.entities[0].lifecycle")
    assertEquals(ambiguous.source, Some(source))
    assert(!found.map(_.code).contains(DriftCode.MissingLifecycleDeclaration))
  }

  test("a missing lifecycle with only literal edges points at scaffold") {
    assertEquals(
      missingLifecycleHints(ContractFixtures.loadedContract(documentWithLifecycle(archive))),
      List(Some("Run marcel app scaffold to add the literal lifecycle declaration."))
    )
  }

  test("a missing lifecycle with an undriven custom edge must be written by hand") {
    val canArchive =
      Rule("can-archive", "Quem arquiva", None, Nil, RuleSeverity.Blocking, Enforcement.Advisory)
    val document = documentWithLifecycle(archive.copy(access = Access.Custom(canArchive.id)))
      .copy(domains = List(Domain("tickets", None, None, Nil, List(canArchive), Nil)))
    assertEquals(
      missingLifecycleHints(ContractFixtures.resolvedOnlyContract(document)),
      List(
        Some(
          "Implement the literal lifecycle declaration manually; marcel app scaffold cannot " +
            "generate owner/custom transition access."
        )
      )
    )
  }

  test("the given state machine is still compared when a facade sits next to it (the M7 shape)") {
    // The contract has archive; the registered state machine does not.
    val snapshot = inspectedTicket.copy(
      lifecycles = List(
        ActualLifecycle("Ticket", "status", "TicketStatus", "Draft", Nil, List("Archived"), source)
      ),
      lifecycleIssues = List(
        ActualLifecycleIssue("Ticket", DriftCode.UnregisteredLifecycleDeclaration, "facade", source)
      )
    )
    val codes =
      ContractDiff
        .compare(ContractFixtures.loadedContract(documentWithLifecycle(archive)), snapshot)
        .map(_.code)
    assert(clue(codes).contains(DriftCode.UnregisteredLifecycleDeclaration))
    assert(clue(codes).contains(DriftCode.LifecycleTransitionsMismatch))
  }

  test("a transitions mismatch reports each edge's structure, never its access or guard") {
    val declared = ActualTransition(
      "archive",
      List("Draft"),
      "Draft",
      "TicketArchiveCommand",
      ActualAccess.Custom,
      declaresAccess = true,
      declaresGuard = true
    )
    val snapshot = inspectedTicket.copy(lifecycles =
      List(
        ActualLifecycle(
          "Ticket",
          "status",
          "TicketStatus",
          "Draft",
          List(declared),
          List("Archived"),
          source
        )
      )
    )
    val mismatch = ContractDiff
      .compare(ContractFixtures.loadedContract(documentWithLifecycle(archive)), snapshot)
      .find(_.code == DriftCode.LifecycleTransitionsMismatch)
      .getOrElse(fail("expected LIFECYCLE_TRANSITIONS_MISMATCH"))
    def edge(to: String): Json =
      Json.obj(
        "id" -> "archive".asJson,
        "from" -> List("Draft").asJson,
        "to" -> to.asJson,
        "ref" -> "TicketArchiveCommand".asJson
      )
    assertEquals(mismatch.path, "model.entities[0].lifecycle.transitions")
    assertEquals(mismatch.expected, Some(Json.arr(edge("Archived"))))
    assertEquals(mismatch.actual, Some(Json.arr(edge("Draft"))))
  }

  test("lifecycle findings follow every model finding") {
    val actual = AppContractSnapshot(
      entities = List(ActualEntity("Ghost", Nil, source)),
      enums = List(ActualEnum("TicketStatus", List("Draft", "Archived"), source)),
      schemaLabels = List(ActualSchemaLabel("Ticket", "tickets"))
    )
    assertEquals(
      ContractDiff
        .compare(ContractFixtures.loadedContract(documentWithLifecycle(archive)), actual)
        .map(_.code),
      List(
        DriftCode.MissingEntityDeclaration,
        DriftCode.UnownedEntityDeclaration,
        DriftCode.MissingLifecycleDeclaration
      )
    )
  }

  test("two roles sharing one transition scope expect it once; a mismatch has kind facts") {
    val roles = List(
      Role("staff", "Equipe", "staff", "Atende tickets."),
      Role("lead", "Líder", "staff", "Lidera a equipe.")
    )
    val contract = documentWithLifecycle(
      archive.copy(access = Access.Scoped(NonEmptyList.of("staff", "lead"), ScopeMode.Any)),
      roles
    )
    def withAccess(access: ActualAccess): AppContractSnapshot = inspectedTicket.copy(lifecycles =
      List(
        ActualLifecycle(
          "Ticket",
          "status",
          "TicketStatus",
          "Draft",
          List(
            ActualTransition("archive", List("Draft"), "Archived", "TicketArchiveCommand", access)
          ),
          List("Archived"),
          source
        )
      )
    )
    val oneScope = withAccess(ActualAccess.Scoped(NonEmptySet.of("staff"), ScopeMode.All))
    assertEquals(ContractDiff.compare(ContractFixtures.loadedContract(contract), oneScope), Nil)
    assertEquals(
      ContractDiff
        .compare(ContractFixtures.loadedContract(contract), withAccess(ActualAccess.Custom))
        .map(issue => (issue.code, issue.expected, issue.actual)),
      List(
        (
          DriftCode.LifecycleAccessMismatch,
          Some(
            Json.obj(
              "kind" -> "scoped".asJson,
              "scopes" -> List("staff").asJson,
              "mode" -> "all".asJson
            )
          ),
          Some(Json.obj("kind" -> "custom".asJson))
        )
      )
    )
  }

  private def documentWithReview: ContractDocument =
    val states = NonEmptyList
      .of("draft" -> "Draft", "sent" -> "Sent", "approved" -> "Approved")
      .map((id, ref) => EnumValue(id, ref, ref, s"$ref."))
    val status = ContractEnum("status", "Estado", "TicketStatus", "Estado.", states)
    val transitions = List(
      Transition("send", NonEmptyList.of("draft"), "sent", "TicketSendCommand"),
      Transition("approve", NonEmptyList.of("sent"), "approved", "TicketApproveCommand"),
      Transition("archive", NonEmptyList.of("approved"), "draft", "TicketArchiveCommand")
    )
    val entity = Entity(
      "ticket",
      "Ticket",
      "Ticket",
      "Um ticket.",
      List(Field("status", "Estado", ValueShape.EnumRef("status"))),
      lifecycle = Some(Lifecycle("status", "status", "draft", transitions)),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )
    ContractFixtures.initializedDocument.copy(model = ContractModel(List(entity), List(status)))

  private def partlyReadCodes(foundIds: String*): List[DiagnosticCode] =
    val byId = Map(
      "send" -> ActualTransition(
        "send",
        List("Draft"),
        "Sent",
        "TicketSendCommand",
        ActualAccess.Authenticated
      ),
      "approve" -> ActualTransition(
        "approve",
        List("Sent"),
        "Approved",
        "TicketApproveCommand",
        ActualAccess.Authenticated
      )
    )
    val snapshot = AppContractSnapshot(
      entities = List(
        ActualEntity("Ticket", List(ActualField("status", "TicketStatus", "TicketStatus")), source)
      ),
      enums = List(ActualEnum("TicketStatus", List("Draft", "Sent", "Approved"), source)),
      lifecycles = List(
        ActualLifecycle(
          "Ticket",
          "status",
          "TicketStatus",
          "Draft",
          foundIds.toList.map(byId),
          Nil,
          source
        )
      ),
      unreadableLifecycleDeclarations = List(
        UnreadableLifecycleDeclaration(
          "Ticket",
          "TicketStatus",
          "archive",
          UnreadableLifecycleReason.ToNotCase,
          source
        )
      ),
      schemaLabels = List(ActualSchemaLabel("Ticket", "tickets"))
    )
    ContractDiff.compare(ContractFixtures.loadedContract(documentWithReview), snapshot).map(_.code)

  test("a partly read lifecycle keeps the contract's order among the transitions it read") {
    assert(
      !clue(partlyReadCodes("send", "approve")).contains(DriftCode.LifecycleTransitionsMismatch)
    )
    assert(
      clue(partlyReadCodes("approve", "send")).contains(DriftCode.LifecycleTransitionsMismatch)
    )
  }

  test("an unreadable lifecycle is reported with its reason's message and hint, not as missing") {
    val snapshot = AppContractSnapshot(
      entities = List(
        ActualEntity("Ticket", List(ActualField("status", "TicketStatus", "TicketStatus")), source)
      ),
      enums = List(ActualEnum("TicketStatus", List("Draft", "Archived"), source)),
      unreadableLifecycleDeclarations = List(
        UnreadableLifecycleDeclaration(
          "Ticket",
          "TicketStatus",
          "archive",
          UnreadableLifecycleReason.NameNotLiteral,
          source
        ),
        UnreadableLifecycleDeclaration(
          "Ticket",
          "TicketStatus",
          "workflow",
          UnreadableLifecycleReason.InitialNotCase,
          source
        )
      ),
      schemaLabels = List(ActualSchemaLabel("Ticket", "tickets"))
    )
    val found =
      ContractDiff.compare(
        ContractFixtures.loadedContract(documentWithLifecycle(archive)),
        snapshot
      )
    val unreadable = found
      .filter(_.code == DriftCode.UninspectableLifecycleDeclaration)
      .map(issue => (issue.path, issue.message, issue.hint, issue.source))
    assertEquals(
      unreadable,
      List(
        (
          "model.entities[0].lifecycle",
          "transition name must be a string literal for the contract to read it",
          Some(
            "Write the transition name as a string literal: " +
              "transition[<Entity>, <Status>](\"approve\", ...)."
          ),
          Some(source)
        ),
        (
          "model.entities[0].lifecycle",
          "`initial` must name a TicketStatus case directly",
          Some(
            "Name the enum case itself, e.g. `initial = <Status>.Draft`, " +
              "not a val or expression holding it."
          ),
          Some(source)
        )
      )
    )
    assert(!found.map(_.code).contains(DriftCode.MissingLifecycleDeclaration))
  }

  test("an unreadable from or to gets a hint naming that argument") {
    val snapshot = AppContractSnapshot(
      entities = List(
        ActualEntity("Ticket", List(ActualField("status", "TicketStatus", "TicketStatus")), source)
      ),
      enums = List(ActualEnum("TicketStatus", List("Draft", "Archived"), source)),
      unreadableLifecycleDeclarations = List(
        UnreadableLifecycleReason.FromNotCase,
        UnreadableLifecycleReason.ToNotCase
      ).map(UnreadableLifecycleDeclaration("Ticket", "TicketStatus", "archive", _, source)),
      schemaLabels = List(ActualSchemaLabel("Ticket", "tickets"))
    )
    val hints = ContractDiff
      .compare(ContractFixtures.loadedContract(documentWithLifecycle(archive)), snapshot)
      .filter(_.code == DriftCode.UninspectableLifecycleDeclaration)
      .flatMap(_.hint)
    assertEquals(
      hints,
      List(
        "Name the source cases themselves: `from = <Status>.Draft` or " +
          "`from = List(<Status>.Draft, <Status>.Sent)`, not a val or expression holding them.",
        "Name the target case itself, e.g. `to = <Status>.Approved`, " +
          "not a val or expression holding it."
      )
    )
  }

  test("a listed val that is no transition call is named, with the alias and helper shapes") {
    val snapshot = AppContractSnapshot(
      entities = List(
        ActualEntity("Ticket", List(ActualField("status", "TicketStatus", "TicketStatus")), source)
      ),
      enums = List(ActualEnum("TicketStatus", List("Draft", "Archived"), source)),
      unreadableLifecycleDeclarations = List(
        UnreadableLifecycleDeclaration(
          "Ticket",
          "TicketStatus",
          "archival",
          UnreadableLifecycleReason.ListedNotTransition,
          source
        )
      ),
      schemaLabels = List(ActualSchemaLabel("Ticket", "tickets"))
    )
    val unreadable = ContractDiff
      .compare(ContractFixtures.loadedContract(documentWithLifecycle(archive)), snapshot)
      .filter(_.code == DriftCode.UninspectableLifecycleDeclaration)
      .map(issue => (issue.message, issue.hint))
    assertEquals(
      unreadable,
      List(
        (
          "the Ticket state machine lists `archival`, which is not a transition(...) call",
          Some(
            "Declare each listed val as a direct transition[<Entity>, <Status>](\"approve\", ...) " +
              "call, not an alias or a helper's result."
          )
        )
      )
    )
  }

  test("an empty transition name gets a hint asking for a name, not a literal") {
    val snapshot = AppContractSnapshot(
      entities = List(
        ActualEntity("Ticket", List(ActualField("status", "TicketStatus", "TicketStatus")), source)
      ),
      enums = List(ActualEnum("TicketStatus", List("Draft", "Archived"), source)),
      unreadableLifecycleDeclarations = List(
        UnreadableLifecycleDeclaration(
          "Ticket",
          "TicketStatus",
          "archive",
          UnreadableLifecycleReason.NameEmpty,
          source
        )
      ),
      schemaLabels = List(ActualSchemaLabel("Ticket", "tickets"))
    )
    val hints = ContractDiff
      .compare(ContractFixtures.loadedContract(documentWithLifecycle(archive)), snapshot)
      .filter(_.code == DriftCode.UninspectableLifecycleDeclaration)
      .flatMap(_.hint)
    assertEquals(hints, List("Give the transition a non-empty name such as \"approve\"."))
  }

  test("an unreadable edge still lets a readable edge's wrong states be reported") {
    val reversed = ActualTransition(
      "archive",
      List("Archived"),
      "Draft",
      "TicketArchiveCommand",
      ActualAccess.Authenticated
    )
    val snapshot = AppContractSnapshot(
      entities = List(
        ActualEntity("Ticket", List(ActualField("status", "TicketStatus", "TicketStatus")), source)
      ),
      enums = List(ActualEnum("TicketStatus", List("Draft", "Archived"), source)),
      lifecycles = List(
        ActualLifecycle(
          "Ticket",
          "status",
          "TicketStatus",
          "Draft",
          List(reversed),
          List("Archived"),
          source
        )
      ),
      unreadableLifecycleDeclarations = List(
        UnreadableLifecycleDeclaration(
          "Ticket",
          "TicketStatus",
          "archive",
          UnreadableLifecycleReason.ToNotCase,
          source
        )
      ),
      schemaLabels = List(ActualSchemaLabel("Ticket", "tickets"))
    )
    val codes =
      ContractDiff
        .compare(ContractFixtures.loadedContract(documentWithLifecycle(archive)), snapshot)
        .map(_.code)
    assert(clue(codes).contains(DriftCode.UninspectableLifecycleDeclaration))
    assert(clue(codes).contains(DriftCode.LifecycleTransitionsMismatch))
  }

  test("an unreadable edge does not also report the lifecycle's transitions as different") {
    val snapshot = AppContractSnapshot(
      entities = List(
        ActualEntity("Ticket", List(ActualField("status", "TicketStatus", "TicketStatus")), source)
      ),
      enums = List(ActualEnum("TicketStatus", List("Draft", "Archived"), source)),
      lifecycles = List(
        ActualLifecycle("Ticket", "status", "TicketStatus", "Draft", Nil, List("Archived"), source)
      ),
      unreadableLifecycleDeclarations = List(
        UnreadableLifecycleDeclaration(
          "Ticket",
          "TicketStatus",
          "archive",
          UnreadableLifecycleReason.FromNotCase,
          source
        )
      ),
      schemaLabels = List(ActualSchemaLabel("Ticket", "tickets"))
    )
    val codes =
      ContractDiff
        .compare(ContractFixtures.loadedContract(documentWithLifecycle(archive)), snapshot)
        .map(_.code)
    assert(clue(codes).contains(DriftCode.UninspectableLifecycleDeclaration))
    assert(!clue(codes).contains(DriftCode.LifecycleTransitionsMismatch))
  }
