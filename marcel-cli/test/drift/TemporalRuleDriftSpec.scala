package marcel.cli.drift

import cats.data.NonEmptyList
import marcel.forms.IntervalEndpoint
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

final class TemporalRuleDriftSpec extends FunSuite:

  private val entity = Entity(
    "task",
    "Tarefa",
    "Task",
    "Uma tarefa.",
    List(
      Field("dueAt", "Prazo", ValueShape.DateTime),
      Field("period", "Período", ValueShape.DateTimeInterval)
    ),
    visibility = Visibility.Authenticated
  )
  private val remind = UseCase.Command(
    "remind-task",
    "Lembrar tarefa",
    "RemindTaskCommand",
    effects = NonEmptyList.of(Effect.EmitEvent("TaskReminded")),
    schedule = Some(ScheduleMechanism.TemporalRule)
  )
  private val rule = ContractTemporalRule(
    "task-due",
    "Prazo",
    "Emite um lembrete.",
    NonEmptyList.of(remind.id),
    "task",
    "due",
    TemporalAnchor("dueAt"),
    AlreadyPast.FireNow,
    TemporalOffset.Shifted(TemporalDirection.After, ContractFixtures.span(2, TemporalUnit.Hours)),
    action = TemporalAction.Emit(NonEmptyList.of(TemporalEmission("AnythingDeclared")))
  )
  private val contract = ContractFixtures.initializedDocument.copy(
    model = ContractModel(entities = List(entity)),
    domains = List(Domain("tasks", None, None, List(remind), Nil, Nil)),
    temporalRules = List(rule)
  )
  private val source = SourceLocation("shared/TemporalRules.scala", 4)
  private val actual = AppContractSnapshot(
    entities = List(
      ActualEntity(
        "Task",
        List(
          ActualField("dueAt", "Instant", "Instant"),
          ActualField("period", "marcel.DateTimeInterval", "marcel.DateTimeInterval")
        ),
        source
      )
    ),
    schemaLabels = List(ActualSchemaLabel("Task", "tasks")),
    temporalRules = List(
      ActualTemporalRule(
        "Task",
        "due",
        TemporalAnchor("dueAt"),
        7_200_000L,
        AlreadyPast.FireNow,
        true,
        source
      )
    ),
    operations = List(
      ActualOperation(
        "RemindTaskCommand",
        OperationKind.Command,
        Nil,
        None,
        SpecAccess.Declared(ActualAccess.Authenticated),
        Some(source),
        source,
        source
      )
    ),
    registrations = List(ActualRegistration("RemindTaskCommand", source))
  )

  test("temporal diff compares stable structure but not conditions or emitted effects") {
    assertEquals(ContractDiff.compare(ContractFixtures.loadedContract(contract), actual), Nil)

    val registrationCodes = ContractDiff
      .compare(
        ContractFixtures.loadedContract(contract),
        actual.copy(temporalRules = actual.temporalRules.map(_.copy(registered = false)))
      )
      .map(_.code)
    assert(registrationCodes.contains(DriftCode.MissingTemporalRuleRegistration))
    val offsetCodes = ContractDiff
      .compare(
        ContractFixtures.loadedContract(contract),
        actual.copy(temporalRules = actual.temporalRules.map(_.copy(offsetMillis = 0)))
      )
      .map(_.code)
    assert(offsetCodes.contains(DriftCode.TemporalRuleOffsetMismatch))
    // Contract and runtime must agree on already-past timer behavior.
    val policyIssues = ContractDiff.compare(
      ContractFixtures.loadedContract(contract),
      actual.copy(temporalRules =
        actual.temporalRules.map(_.copy(whenAlreadyPast = AlreadyPast.Skip))
      )
    )
    assertEquals(
      policyIssues.map(issue => issue.code -> issue.path),
      List(DriftCode.TemporalRuleWhenAlreadyPastMismatch -> "temporalRules[0].whenAlreadyPast")
    )
    assertEquals(policyIssues.head.expected.map(_.noSpaces), Some("\"fire-now\""))
    assertEquals(policyIssues.head.actual.map(_.noSpaces), Some("\"skip\""))
  }

  test("an interval anchor on the other endpoint is an anchor mismatch") {
    def anchoredAt(endpoint: IntervalEndpoint) = TemporalAnchor("period", Some(endpoint))
    val issues = ContractDiff.compare(
      ContractFixtures.loadedContract(
        contract.copy(temporalRules = List(rule.copy(anchor = anchoredAt(IntervalEndpoint.Start))))
      ),
      actual.copy(temporalRules =
        actual.temporalRules.map(_.copy(anchor = anchoredAt(IntervalEndpoint.End)))
      )
    )
    assertEquals(
      issues.map(issue =>
        (issue.code, issue.path, issue.expected.map(_.noSpaces), issue.actual.map(_.noSpaces))
      ),
      List(
        (
          DriftCode.TemporalRuleAnchorMismatch,
          "temporalRules[0].anchor",
          Some("\"period.start\""),
          Some("\"period.end\"")
        )
      )
    )
  }
