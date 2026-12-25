package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.forms.IntervalEndpoint
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.{FunSuite, Location}

final class TemporalRuleValidationSpec extends FunSuite:

  test("a command choosing temporal-rule that no rule targets is reported at its own depth") {
    val remind = UseCase.Command(
      "remind",
      "Remind",
      "RemindCommand",
      description = Some("Sends the note."),
      effects = NonEmptyList.of(Effect.EmitEvent("Reminded")),
      schedule = Some(ScheduleMechanism.TemporalRule)
    )
    val plan = UseCase.Command(
      "plan",
      "Plan",
      "PlanCommand",
      description = Some("Writes the plan."),
      effects = NonEmptyList.of(Effect.EmitEvent("Planned")),
      subcases = List(remind.copy(id = "remind-again", ref = "RemindAgainCommand"))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      domains = List(Domain("plans", None, None, List(plan, remind), Nil, Nil))
    )

    assertEquals(
      ContractFixtures.findingsOf(contract),
      List(
        ContractCode.TemporalRuleDeclarationRequired -> "domains[0].cases[0].subcases[0].schedule",
        ContractCode.TemporalRuleDeclarationRequired -> "domains[0].cases[1].schedule"
      )
    )
  }

  test("temporal rule contract validates strict references and schedule coherence") {
    val status = ContractEnum(
      "task-status",
      "Estado da tarefa",
      "TaskStatus",
      "Estado atual.",
      NonEmptyList.of(
        EnumValue("open", "Aberta", "Open", "Ainda aberta."),
        EnumValue("closed", "Fechada", "Closed", "Já fechada.")
      )
    )
    val task = Entity(
      "task",
      "Tarefa",
      "Task",
      "Uma tarefa com prazo.",
      List(
        Field("dueAt", "Prazo", ValueShape.DateTime),
        Field("status", "Estado", ValueShape.EnumRef("task-status"))
      ),
      visibility = Visibility.Authenticated
    )
    val command = UseCase.Command(
      "set-task-deadline",
      "Definir prazo",
      "SetTaskDeadlineCommand",
      description = Some("Define ou altera o prazo da tarefa."),
      effects = NonEmptyList.of(Effect.Update("task", fields = List("dueAt"))),
      schedule = Some(ScheduleMechanism.TemporalRule)
    )
    val rule = ContractTemporalRule(
      "task-due-reminder",
      "Lembrar tarefa",
      "Lembra antes do prazo enquanto a tarefa estiver aberta.",
      NonEmptyList.of("set-task-deadline"),
      "task",
      "due-reminder",
      TemporalAnchor("dueAt"),
      AlreadyPast.FireNow,
      TemporalOffset
        .Shifted(TemporalDirection.Before, ContractFixtures.span(24, TemporalUnit.Hours)),
      List(TemporalCondition("status", TemporalConditionOperator.Equals, "open")),
      TemporalAction.Emit(
        NonEmptyList.of(TemporalEmission("TaskDueSoon", Some("A tarefa vence em breve.")))
      )
    )
    val contract = ContractFixtures.initializedDocument.copy(
      header = Some(
        ContractFixtures
          .appHeader("Tarefas", "Gerencia tarefas e seus prazos.", IdentityMode.LoggedIn)
      ),
      model = ContractModel(List(task), List(status)),
      domains = List(Domain("tasks", None, None, List(command), Nil, Nil)),
      temporalRules = List(rule)
    )
    assertEquals(ContractFixtures.issuesOf(contract), Nil)

    val invalid = contract.copy(
      temporalRules = List(
        rule.copy(
          anchor = TemporalAnchor("status"),
          conditions = List(
            TemporalCondition("dueAt", TemporalConditionOperator.Equals, "missing")
          )
        )
      )
    )
    assertEquals(
      ContractFixtures.findingsOf(invalid),
      List(
        ContractCode.TemporalAnchorTypeMismatch -> "temporalRules[0].anchor",
        ContractCode.TemporalConditionNotEnum -> "temporalRules[0].conditions[0].field"
      )
    )

    val delayedCommand = command.copy(schedule = Some(ScheduleMechanism.Delayed))
    val mismatched =
      contract.copy(domains = List(Domain("tasks", None, None, List(delayedCommand), Nil, Nil)))
    assertEquals(
      ContractFixtures.findingsOf(mismatched),
      List(ContractCode.TemporalRuleScheduleMismatch -> "temporalRules[0].appliesTo")
    )
  }

  private val reminderTarget = ContractFixtures.initializedDocument.copy(
    model = ContractModel(entities =
      List(
        Entity(
          "task",
          "Tarefa",
          "Task",
          "Uma tarefa com prazo.",
          List(Field("dueAt", "Prazo", ValueShape.DateTime)),
          visibility = Visibility.Authenticated
        )
      )
    ),
    domains = List(
      Domain(
        "tasks",
        None,
        None,
        List(
          UseCase.Command(
            "set-deadline",
            "Definir prazo",
            "SetDeadlineCommand",
            description = Some("Define o prazo."),
            effects = NonEmptyList.of(Effect.Update("task", fields = List("dueAt"))),
            schedule = Some(ScheduleMechanism.TemporalRule)
          )
        ),
        Nil,
        Nil
      )
    )
  )

  private def reminder(id: String, key: String, action: TemporalAction): ContractTemporalRule =
    ContractTemporalRule(
      id,
      "Lembrar",
      "Lembra no prazo.",
      NonEmptyList.of("set-deadline"),
      "task",
      key,
      TemporalAnchor("dueAt"),
      AlreadyPast.FireNow,
      action = action
    )

  private val emit = TemporalAction.Emit(NonEmptyList.of(TemporalEmission("TaskDue", None)))

  private def step(key: String, hours: Long): ContractTemporalStep =
    ContractTemporalStep(
      key,
      s"Passo $key",
      offset = TemporalOffset
        .Shifted(TemporalDirection.After, ContractFixtures.span(hours, TemporalUnit.Hours)),
      emits = NonEmptyList.of(TemporalEmission("TaskOverdue", None))
    )

  private def findings(
      rules: ContractTemporalRule*
  )(using Location): List[(DiagnosticCode, String)] =
    ContractFixtures.findingsOf(reminderTarget.copy(temporalRules = rules.toList))

  test("a temporal rule's blank title, description and step title are each reported") {
    assertEquals(
      findings(reminder("blank", "due", emit).copy(title = " ", description = " ")),
      List(
        ContractCode.TemporalRuleTitleRequired -> "temporalRules[0].title",
        ContractCode.TemporalRuleDescriptionRequired -> "temporalRules[0].description"
      )
    )
    val untitledStep = TemporalAction.Escalate(NonEmptyList.of(step("late", 1).copy(title = " ")))
    assertEquals(
      findings(reminder("escalate", "overdue", untitledStep)),
      List(ContractCode.TemporalStepTitleRequired -> "temporalRules[0].action.steps[0].title")
    )
  }

  test("a temporal rule may only target commands") {
    val page = UseCase.Navigation(
      "tasks-page",
      "Tarefas",
      "TasksPage",
      route = "/tarefas",
      description = Some("Lista as tarefas.")
    )
    val withPage = reminderTarget.copy(domains =
      reminderTarget.domains.map(domain => domain.copy(cases = domain.cases :+ page))
    )
    val targetingPage = reminder("page", "due", emit)
      .copy(appliesTo = NonEmptyList.of("set-deadline", "tasks-page"))
    assertEquals(
      ContractFixtures.findingsOf(withPage.copy(temporalRules = List(targetingPage))),
      List(ContractCode.TemporalRuleTargetNotCommand -> "temporalRules[0].appliesTo")
    )
  }

  test("every repeat of an entity's runtime key is reported, never its first declaration") {
    assertEquals(
      findings(
        reminder("first", "due", emit),
        reminder("second", "due", emit),
        reminder("third", "due", emit)
      ),
      List(
        ContractCode.DuplicateTemporalRuntimeKey -> "temporalRules[1].key",
        ContractCode.DuplicateTemporalRuntimeKey -> "temporalRules[2].key"
      )
    )
    val escalation = TemporalAction.Escalate(NonEmptyList.of(step("late", 1)))
    assertEquals(
      findings(reminder("first", "overdue", escalation), reminder("second", "overdue", escalation)),
      List(ContractCode.DuplicateTemporalRuntimeKey -> "temporalRules[1].action.steps[0].key")
    )
    assertEquals(findings(reminder("first", "due", emit), reminder("second", "soon", emit)), Nil)
  }

  test("a step key repeated in one escalation is both a repeated step key and runtime key") {
    val repeated = TemporalAction.Escalate(NonEmptyList.of(step("late", 1), step("late", 2)))
    assertEquals(
      findings(reminder("overdue", "overdue", repeated)),
      List(
        ContractCode.DuplicateTemporalStepKey -> "temporalRules[0].action.steps[1].key",
        ContractCode.DuplicateTemporalRuntimeKey -> "temporalRules[0].action.steps[1].key"
      )
    )
    val distinct = TemporalAction.Escalate(NonEmptyList.of(step("late", 1), step("later", 2)))
    assertEquals(findings(reminder("overdue", "overdue", distinct)), Nil)
  }

  test("an interval anchor names its endpoint, and an instant anchor names none") {
    val withPeriod = reminderTarget.copy(model =
      reminderTarget.model.copy(entities =
        reminderTarget.model.entities.map(entity =>
          entity.copy(fields =
            entity.fields :+ Field("period", "Período", ValueShape.DateTimeInterval)
          )
        )
      )
    )
    def anchoredAt(anchor: TemporalAnchor): List[(String, String)] =
      ContractFixtures
        .issuesOf(
          withPeriod.copy(temporalRules = List(reminder("due", "due", emit).copy(anchor = anchor)))
        )
        .map(issue => issue.path -> issue.message)
    assertEquals(anchoredAt(TemporalAnchor("period", Some(IntervalEndpoint.Start))), Nil)
    assertEquals(anchoredAt(TemporalAnchor("period", Some(IntervalEndpoint.End))), Nil)
    assertEquals(
      anchoredAt(TemporalAnchor("period")),
      List(
        "temporalRules[0].anchor" ->
          "temporal anchor 'period' is a datetime-interval field; name its endpoint, start or end"
      )
    )
    assertEquals(
      anchoredAt(TemporalAnchor("dueAt", Some(IntervalEndpoint.End))),
      List(
        "temporalRules[0].anchor" ->
          "temporal anchor 'dueAt' is a datetime field; drop endpoint 'end'"
      )
    )
  }
