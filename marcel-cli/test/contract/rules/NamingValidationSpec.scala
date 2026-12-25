package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

final class NamingValidationSpec extends FunSuite:

  private def command(id: String, ref: String): UseCase.Command =
    UseCase.Command(
      id,
      id,
      ref,
      description = Some("Registra."),
      effects = NonEmptyList.of(Effect.EmitEvent("Done"))
    )

  private def entity(id: String, ref: String, fields: List[Field] = Nil): Entity =
    Entity(id, id, ref, s"Um $id.", fields, visibility = Visibility.Authenticated)

  private def contractEnum(id: String, ref: String, values: NonEmptyList[EnumValue]): ContractEnum =
    ContractEnum(id, id, ref, s"Um $id.", values)

  private def value(id: String, ref: String): EnumValue = EnumValue(id, id, ref, s"$id.")

  private def domain(id: String, cases: List[UseCase] = Nil, diagrams: List[Diagram] = Nil) =
    Domain(id, None, None, cases, Nil, diagrams)

  private def diagram(id: String): Diagram =
    Diagram(id, DiagramType.Flow, "Fluxo", None, Nil, "graph TD; a-->b")

  private val decision = ContractDecision.Resolution(
    "invite-length",
    Nil,
    NonBlankText.unsafe("How long is the invite code?"),
    NonBlankText.unsafe("Ten characters.")
  )

  private def reminder(key: String): ContractTemporalRule =
    ContractTemporalRule(
      "remind",
      "Lembrar",
      "Lembra no prazo.",
      NonEmptyList.of("set-deadline"),
      "task",
      key,
      TemporalAnchor("dueAt"),
      AlreadyPast.FireNow,
      action = TemporalAction.Emit(NonEmptyList.of(TemporalEmission("TaskDue", None)))
    )

  private val reminders = ContractFixtures.initializedDocument.copy(
    model = ContractModel(entities =
      List(entity("task", "Task", List(Field("dueAt", "Prazo", ValueShape.DateTime))))
    ),
    domains = List(
      domain(
        "tasks",
        List(
          command("set-deadline", "SetDeadlineCommand").copy(
            effects = NonEmptyList.of(Effect.Update("task", fields = List("dueAt"))),
            schedule = Some(ScheduleMechanism.TemporalRule)
          )
        )
      )
    )
  )

  test("each id namespace reports every repeat of an id, never its first declaration") {
    val document = ContractFixtures.initializedDocument
    val cases = List(
      (
        document.copy(decisions = List(decision, decision)),
        ContractCode.DuplicateDecisionId,
        "decisions[1].id"
      ),
      (
        document.copy(model =
          ContractModel(entities = List(entity("first", "Thing"), entity("second", "Thing")))
        ),
        ContractCode.DuplicateEntityRef,
        "model.entities[1].ref"
      ),
      (
        document.copy(model =
          ContractModel(enums =
            List(
              contractEnum("first", "Kind", NonEmptyList.of(value("a", "A"))),
              contractEnum("second", "Kind", NonEmptyList.of(value("a", "A")))
            )
          )
        ),
        ContractCode.DuplicateEnumRef,
        "model.enums[1].ref"
      ),
      (
        document.copy(model =
          ContractModel(enums =
            List(
              contractEnum("kind", "Kind", NonEmptyList.of(value("a", "Same"), value("b", "Same")))
            )
          )
        ),
        ContractCode.DuplicateEnumValueRef,
        "model.enums[0].values[1].ref"
      ),
      (
        document.copy(domains = List(domain("main"), domain("main"))),
        ContractCode.DuplicateDomainId,
        "domains[1].id"
      ),
      (
        document.copy(domains =
          List(
            domain("main", diagrams = List(diagram("flow"))),
            domain("admin", diagrams = List(diagram("flow")))
          )
        ),
        ContractCode.DuplicateDiagramId,
        "domains[1].diagrams[0].id"
      ),
      (
        document.copy(domains =
          List(
            domain("main", List(command("first", "SameCommand"), command("second", "SameCommand")))
          )
        ),
        ContractCode.DuplicateUseCaseRef,
        "domains[0].cases[1].ref"
      ),
      (
        reminders.copy(temporalRules = List(reminder("first"), reminder("second"))),
        ContractCode.DuplicateTemporalRuleId,
        "temporalRules[1].id"
      )
    )
    cases.foreach { (repeated, code, path) =>
      assertEquals(ContractFixtures.findingsOf(repeated), List(code -> path))
    }
    val thrice = document.copy(domains = List(domain("main"), domain("main"), domain("main")))
    assertEquals(
      ContractFixtures.findingsOf(thrice),
      List(
        ContractCode.DuplicateDomainId -> "domains[1].id",
        ContractCode.DuplicateDomainId -> "domains[2].id"
      )
    )
  }

  test("diagram ids that differ across domains, and value refs shared by two enums, are fine") {
    val document = ContractFixtures.initializedDocument
    val distinctDiagrams = document.copy(domains =
      List(
        domain("main", diagrams = List(diagram("flow"))),
        domain("admin", diagrams = List(diagram("admin-flow")))
      )
    )
    assertEquals(ContractFixtures.issuesOf(distinctDiagrams), Nil)
    val sharedValueRef = document.copy(model =
      ContractModel(enums =
        List(
          contractEnum("first", "First", NonEmptyList.of(value("a", "Same"))),
          contractEnum("second", "Second", NonEmptyList.of(value("a", "Same")))
        )
      )
    )
    assertEquals(ContractFixtures.issuesOf(sharedValueRef), Nil)
  }

  test("two blocking codes that render one RuleErrors name are both reported") {
    def rule(id: String, code: String): Rule =
      Rule(id, id, None, List("first"), RuleSeverity.Blocking, Enforcement.Validation(code))
    val document = ContractFixtures.initializedDocument.copy(domains =
      List(
        Domain(
          "main",
          None,
          None,
          List(command("first", "FirstCommand")),
          List(rule("a", "FOO_BAR"), rule("b", "FOO__BAR")),
          Nil
        )
      )
    )
    assertEquals(
      ContractFixtures.issuesOf(document).map(issue => (issue.code, issue.path, issue.message)),
      List(
        (
          ContractCode.RuleErrorNameCollision,
          "domains[0].rules[0].enforcement.code",
          "rule 'a' declares 'FOO_BAR', which renders RuleErrors.FooBar — and so does 'FOO__BAR'"
        ),
        (
          ContractCode.RuleErrorNameCollision,
          "domains[0].rules[1].enforcement.code",
          "rule 'b' declares 'FOO__BAR', which renders RuleErrors.FooBar — and so does 'FOO_BAR'"
        )
      )
    )
  }

  test("an object shape whose derived name another declaration holds is reported") {
    val order = entity(
      "order",
      "Order",
      List(
        Field("line", "Linha", ValueShape.ObjectOf(List(Field("sku", "SKU", ValueShape.Text()))))
      )
    )
    val document = ContractFixtures.initializedDocument.copy(model =
      ContractModel(entities = List(order, entity("order-line", "OrderLine")))
    )
    val issues = ContractFixtures.issuesOf(document)
    assertEquals(
      issues.map(issue => (issue.code, issue.path, issue.message)),
      List(
        (
          ContractCode.DerivedDtoNameCollision,
          "model.entities[0].fields",
          "object shape names its Scala type 'OrderLine', which already belongs to entity order-line"
        )
      )
    )
    assert(issues.forall(_.hint.exists(_.contains("<Entity|Command><Field>"))), issues)
  }

  test("two object shapes deriving one name with different fields are reported") {
    val order = entity(
      "order",
      "Order",
      List(
        Field(
          "address",
          "Endereço",
          ValueShape.ObjectOf(
            List(
              Field(
                "city",
                "Cidade",
                ValueShape.ObjectOf(List(Field("name", "Nome", ValueShape.Text())))
              )
            )
          )
        ),
        Field(
          "addressCity",
          "Cidade do endereço",
          ValueShape.ObjectOf(List(Field("code", "Código", ValueShape.Text())))
        )
      )
    )
    val document =
      ContractFixtures.initializedDocument.copy(model = ContractModel(entities = List(order)))
    assertEquals(
      ContractFixtures.issuesOf(document).map(issue => (issue.code, issue.path, issue.message)),
      List(
        (
          ContractCode.DerivedDtoNameCollision,
          "model.entities[0].fields",
          "object shape names its Scala type 'OrderAddressCity', which another object shape at " +
            "'model.entities[0].fields' names too with different fields"
        )
      )
    )
  }
