package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object TemporalRuleValidation:
  import ContractCode.*

  /** One scheduled job: an emit rule, or one escalation step. */
  private final case class RuntimeKey(entity: String, key: String, path: String)

  def diagnostics(references: ContractReferences): List[Diagnostic] =
    val document = references.document
    val ruleDiagnostics = document.positionedTemporalRules.flatMap((rule, path) =>
      metadataDiagnostics(rule, path) ++
        references.governedUseCases(rule).flatMap(targetDiagnostic(_, path)) ++
        anchorAndConditionDiagnostics(rule, path, references) ++
        stepDiagnostics(rule, path)
    )
    ruleDiagnostics ++
      duplicateRuntimeKeys(document.positionedTemporalRules.flatMap(runtimeKeys)) ++
      undeclaredCommandRules(references)

  private def metadataDiagnostics(rule: ContractTemporalRule, path: String): List[Diagnostic] =
    List(
      BlankProse.diagnostic(
        rule.title,
        TemporalRuleTitleRequired,
        s"$path.title",
        "temporal rule title"
      ),
      BlankProse.diagnostic(
        rule.description,
        TemporalRuleDescriptionRequired,
        s"$path.description",
        "temporal rule description"
      )
    ).flatten

  private def targetDiagnostic(useCase: UseCase, path: String): Option[Diagnostic] =
    useCase match
      case command: UseCase.Command =>
        Option.when(!command.schedule.contains(ScheduleMechanism.TemporalRule))(
          Diagnostic(
            TemporalRuleScheduleMismatch,
            s"$path.appliesTo",
            s"command '${command.id}' must declare schedule 'temporal-rule'"
          )
        )
      case _: UseCase.Query | _: UseCase.Navigation =>
        Some(
          Diagnostic(
            TemporalRuleTargetNotCommand,
            s"$path.appliesTo",
            s"temporal rule target '${useCase.id}' is not a command"
          )
        )

  private def anchorAndConditionDiagnostics(
      rule: ContractTemporalRule,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    val anchorFinding = anchorDiagnostic(
      rule.anchor,
      references.anchorField(rule),
      TemporalAnchorTypeMismatch,
      path,
      "temporal anchor"
    )
    val conditionFindings = references.conditionFields(rule).zipWithIndex.flatMap {
      case (ResolvedCondition(condition, conditionField), index) =>
        conditionField.`type` match
          case _: ValueShape.EnumRef => None
          case _ =>
            Some(
              Diagnostic(
                TemporalConditionNotEnum,
                s"$path.conditions[$index].field",
                s"temporal condition field '${condition.field}' must be an enum"
              )
            )
    }
    anchorFinding.toList ++ conditionFindings

  private[rules] def anchorDiagnostic(
      anchor: TemporalAnchor,
      field: Field,
      code: ContractCode,
      path: String,
      noun: String
  ): Option[Diagnostic] =
    val anchored = s"$noun '${anchor.field}'"
    val message = (field.`type`, anchor.endpoint) match
      case (ValueShape.DateTime, None) | (ValueShape.DateTimeInterval, Some(_)) => None
      case (ValueShape.DateTime, Some(endpoint)) =>
        Some(
          s"$anchored is a datetime field; drop endpoint '${TemporalAnchor.endpointName(endpoint)}'"
        )
      case (ValueShape.DateTimeInterval, None) =>
        Some(s"$anchored is a datetime-interval field; name its endpoint, start or end")
      case _ => Some(s"$anchored must be a datetime or datetime-interval field")
    message.map(Diagnostic(code, s"$path.anchor", _))

  private def stepDiagnostics(rule: ContractTemporalRule, path: String): List[Diagnostic] =
    rule.action match
      case _: TemporalAction.Emit => Nil
      case TemporalAction.Escalate(steps) =>
        val stepsWithPaths = positionedSteps(steps, path)
        DeclaredId.duplicates(
          stepsWithPaths.map((step, stepPath) => DeclaredId(step.key, s"$stepPath.key")),
          DuplicateTemporalStepKey
        ) ++ stepsWithPaths.flatMap((step, stepPath) =>
          BlankProse.diagnostic(
            step.title,
            TemporalStepTitleRequired,
            s"$stepPath.title",
            "temporal step title"
          )
        )

  private def runtimeKeys(rule: ContractTemporalRule, path: String): List[RuntimeKey] =
    rule.action match
      case _: TemporalAction.Emit => List(RuntimeKey(rule.entity, rule.key, s"$path.key"))
      case TemporalAction.Escalate(steps) =>
        positionedSteps(steps, path).map((step, stepPath) =>
          RuntimeKey(rule.entity, s"${rule.key}/${step.key}", s"$stepPath.key")
        )

  private def positionedSteps(
      steps: NonEmptyList[ContractTemporalStep],
      path: String
  ): List[(ContractTemporalStep, String)] =
    steps.toList.zipWithIndex.map((step, index) => step -> s"$path.action.steps[$index]")

  private def duplicateRuntimeKeys(runtimeKeys: List[RuntimeKey]): List[Diagnostic] =
    Repeats
      .of(runtimeKeys)(runtime => (runtime.entity, runtime.key))
      .map(runtime =>
        Diagnostic(
          DuplicateTemporalRuntimeKey,
          runtime.path,
          s"duplicate temporal rule entity/key '${runtime.entity}/${runtime.key}'"
        )
      )

  private def undeclaredCommandRules(references: ContractReferences): List[Diagnostic] =
    references.document.positionedCases.collect {
      case (command: UseCase.Command, path)
          if command.schedule.contains(ScheduleMechanism.TemporalRule) &&
            references.attachedTemporalRules(command).isEmpty =>
        Diagnostic(
          TemporalRuleDeclarationRequired,
          s"$path.schedule",
          s"command '${command.id}' chooses temporal-rule but no temporal rule targets it"
        )
    }
