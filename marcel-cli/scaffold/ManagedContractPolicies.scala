package marcel.cli.scaffold

import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import ScaffoldRendering.stringLiteral

object ManagedContractPolicies:
  private[cli] val file: ScaffolderOwnedFile = new ScaffolderOwnedFile(
    SourceRoot.Shared.path("ContractPolicies.scala"),
    FileChangeKind.ContractPolicies,
    DriftCode.ContractPoliciesOutOfSync,
    "generated entity record policies are stale",
    renderBody,
    _.document.model.entities.map(_.ref),
    RefreshTiming.BeforeCompile
  )

  private[cli] def renderBody(contract: Contract): String =
    val entities = contract.document.model.entities
    val policies = entities.map(renderEntity(_, contract)).mkString(",\n")
    val pendingNames = ActiveSourceScaffolder
      .pendingEntities(contract)
      .map(entityName)
      .sorted
      .map(name => s"EntityName(${stringLiteral(name)})")
    // Only entity policies spell `EntityName`, from `marcel.core`.
    val imports =
      FrameworkNames.EntityPolicyRegistry.packageName ::
        Option.when(entities.nonEmpty)(FrameworkNames.EntityName.packageName).toList
    val registry =
      if policies.isEmpty then "EntityPolicyRegistry.of()"
      else s"""EntityPolicyRegistry.of(
$policies
  )"""
    val renderedRegistry =
      if pendingNames.isEmpty then registry
      else s"$registry.withPending(${pendingNames.mkString("Set(", ", ", ")")})"
    s"""package app

${imports.sorted.map(scope => s"import $scope.*").mkString("\n")}

object ContractPolicies:
  val registry: EntityPolicyRegistry = $renderedRegistry

given EntityPolicyRegistry = ContractPolicies.registry
"""

  private def entityName(entity: Entity): String = ScalaIdentifier.lowercaseFirst(entity.ref)

  private def renderEntity(entity: Entity, contract: Contract): String =
    val references = entity.fields.flatMap { field =>
      field.referenceSemantics.map(value => renderReference(field.name, value))
    }
    val facts = entity.lifecycle.toList.flatMap(_.transitions).flatMap { transition =>
      transition.facts.map(fact => renderFact(transition.id, fact, contract.entity(fact)))
    }
    s"""    EntityRecordPolicy(
      entity = EntityName(${stringLiteral(entityName(entity))}),
      kind = ${renderKind(entity.recordKind)},
      durable = ${entity.durability == Durability.Durable},
      lifecycleField = ${renderOption(entity.lifecycle.map(_.field))},
      deletableFrom = ${renderSet(
        entity.lifecycle.toList.flatMap(_.deletableStates)
      )},
      references = ${renderList(references, 8)},
      transitionFacts = ${renderList(facts, 8)}
    )"""

  private def renderReference(field: String, semantics: ReferenceSemantics): String =
    val (mode, capturedFields) = semantics match
      case _: ReferenceSemantics.Identity => ("RecordReferenceMode.Identity", Nil)
      case capture: ReferenceSemantics.Capture =>
        ("RecordReferenceMode.Capture", capture.capturedFields.toList)
    val renderedCaptures = capturedFields.map { capturedField =>
      s"CapturedField(${stringLiteral(capturedField.source)}, " +
        s"${stringLiteral(capturedField.target)})"
    }
    s"""RecordReferencePolicy(
  field = ${stringLiteral(field)},
  mode = $mode,
  capturedFields = ${renderList(renderedCaptures, 4)},
  onDelete = ${renderOnDelete(semantics.onDelete)}
)"""

  private def renderFact(
      transition: String,
      fact: TransitionFact,
      factEntity: Entity
  ): String =
    s"""TransitionFactPolicy(
  transition = ${stringLiteral(transition)},
  entity = EntityName(${stringLiteral(entityName(factEntity))}),
  subjectField = ${stringLiteral(fact.subjectField)},
  fromField = ${renderOption(fact.fromField)},
  toField = ${renderOption(fact.toField)}
)"""

  private def renderKind(value: RecordKind): String = value match
    case RecordKind.CurrentState => "RecordKind.CurrentState"
    case RecordKind.ImmutableRecord => "RecordKind.ImmutableRecord"
    case RecordKind.LifecycleRecord => "RecordKind.LifecycleRecord"

  private def renderOnDelete(value: ContractOnDelete): String = value match
    case ContractOnDelete.Restrict => "OnDeleteRule.Restrict"
    case ContractOnDelete.Cascade => "OnDeleteRule.Cascade"
    case ContractOnDelete.Nullify => "OnDeleteRule.Nullify"

  private def renderList(values: List[String], indent: Int): String =
    if values.isEmpty then "Nil"
    else
      val padding = " " * indent
      s"List(\n${values.map(value => padding + value.replace("\n", "\n" + padding)).mkString(",\n")}\n${" " * (indent - 2)})"

  private def renderOption(value: Option[String]): String =
    value.fold("None")(item => s"Some(${stringLiteral(item)})")

  private def renderSet(values: List[String]): String =
    if values.isEmpty then "Set.empty"
    else values.map(stringLiteral).mkString("Set(", ", ", ")")
