package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object LifecycleValidation:
  import ContractCode.*

  private final case class PositionedLifecycle(entity: Entity, lifecycle: Lifecycle, path: String)

  private final case class PositionedTransition(
      positionedLifecycle: PositionedLifecycle,
      transition: Transition,
      path: String
  ):
    def entity: Entity = positionedLifecycle.entity

  def diagnostics(references: ContractReferences): List[Diagnostic] =
    references.document.positionedEntities.flatMap((entity, entityPath) =>
      entity.lifecycle.toList.flatMap(lifecycle =>
        lifecycleDiagnostics(
          PositionedLifecycle(entity, lifecycle, s"$entityPath.lifecycle"),
          references
        )
      )
    )

  private def lifecycleDiagnostics(
      positionedLifecycle: PositionedLifecycle,
      references: ContractReferences
  ): List[Diagnostic] =
    val stateField =
      references.stateField(positionedLifecycle.entity, positionedLifecycle.lifecycle)
    stateFieldDiagnostic(stateField, positionedLifecycle).toList ++
      positionedLifecycle.lifecycle.transitions.zipWithIndex.flatMap((transition, index) =>
        transitionDiagnostics(
          PositionedTransition(
            positionedLifecycle,
            transition,
            s"${positionedLifecycle.path}.transitions[$index]"
          ),
          references
        )
      )

  private def stateFieldDiagnostic(
      field: Field,
      positionedLifecycle: PositionedLifecycle
  ): Option[Diagnostic] =
    val lifecycle = positionedLifecycle.lifecycle
    field.`type` match
      case ValueShape.EnumRef(enumId) if enumId == lifecycle.`enum` => None
      case _ =>
        Some(
          Diagnostic(
            LifecycleFieldTypeMismatch,
            s"${positionedLifecycle.path}.field",
            s"lifecycle field '${lifecycle.field}' must use enum '${lifecycle.`enum`}'"
          )
        )

  private def transitionDiagnostics(
      positionedTransition: PositionedTransition,
      references: ContractReferences
  ): List[Diagnostic] =
    refDiagnostic(positionedTransition).toList ++
      positionedTransition.transition.facts.zipWithIndex.flatMap((fact, index) =>
        factDiagnostics(
          fact,
          s"${positionedTransition.path}.facts[$index]",
          positionedTransition.positionedLifecycle,
          references
        )
      ) ++
      accessDiagnostic(positionedTransition).toList ++
      orphanDiagnostic(positionedTransition, references).toList

  private def refDiagnostic(positionedTransition: PositionedTransition): Option[Diagnostic] =
    val transition = positionedTransition.transition
    val expectedRef = positionedTransition.entity.ref +
      transition.id.split('-').map(_.capitalize).mkString + "Command"
    Option.when(transition.ref != expectedRef)(
      Diagnostic(
        TransitionRefMismatch,
        s"${positionedTransition.path}.ref",
        s"derived lifecycle command ref must be '$expectedRef'"
      )
    )

  private def accessDiagnostic(positionedTransition: PositionedTransition): Option[Diagnostic] =
    val lifecycleEntityId = positionedTransition.entity.id
    positionedTransition.transition.access match
      case Access.Owner(_, ownerEntity) if ownerEntity != lifecycleEntityId =>
        Some(
          Diagnostic(
            OwnerEntityMismatch,
            s"${positionedTransition.path}.access.entity",
            s"transition owner entity must be '$lifecycleEntityId'"
          )
        )
      case _ => None

  private def orphanDiagnostic(
      positionedTransition: PositionedTransition,
      references: ContractReferences
  ): Option[Diagnostic] =
    val transition = positionedTransition.transition
    val lifecycleEntityId = positionedTransition.entity.id
    if references.document.isDriven(lifecycleEntityId, transition.id) then None
    else
      val attachedRules = references.attachedRules(transition).map(_.id)
      val ruleProblem = Option.when(attachedRules.nonEmpty)(
        s"rule(s) ${attachedRules.mkString("'", "', '", "'")}"
      )
      val problems = orphanAccessProblem(transition.access).toList ++ ruleProblem.toList
      Option.when(problems.nonEmpty)(
        Diagnostic(
          TransitionWithoutOwner,
          positionedTransition.path,
          s"transition '${transition.id}' declares ${problems.mkString(" and ")} but no " +
            "use case owns the edge",
          Some(
            s"Declare effect {kind: transition, entity: $lifecycleEntityId, transition: " +
              s"${transition.id}} on the use case that moves this state — its command is " +
              "the real door and carries the access and rules. An orphan edge may only be " +
              "a plain door: default authenticated or scoped access, no rules."
          )
        )
      )

  private def orphanAccessProblem(access: Access): Option[String] = access match
    case Access.Public => Some("anonymously reachable 'public' access")
    case _: Access.Custom => Some("'custom' access")
    case _: Access.Owner => Some("'owner' access")
    case _ => None

  private def factDiagnostics(
      fact: TransitionFact,
      path: String,
      positionedLifecycle: PositionedLifecycle,
      references: ContractReferences
  ): List[Diagnostic] =
    val lifecycleEntityId = positionedLifecycle.entity.id
    val lifecycleEnum = positionedLifecycle.lifecycle.`enum`
    val target = references.entity(fact)
    def fieldType(name: String): Option[ValueShape] =
      target.fields.find(_.name == name).map(_.`type`)
    val recordKindFinding = Option.when(target.recordKind != RecordKind.ImmutableRecord)(
      Diagnostic(
        TransitionFactNotImmutable,
        s"$path.entity",
        "a lifecycle transition fact must target an immutable-record entity"
      )
    )
    val subjectFinding = fieldType(fact.subjectField) match
      case Some(ValueShape.Reference(entityId)) if entityId == lifecycleEntityId => None
      case _ =>
        Some(
          Diagnostic(
            TransitionFactSubjectMismatch,
            s"$path.subjectField",
            s"subject field must reference '$lifecycleEntityId'"
          )
        )
    val edgeFindings = List(fact.fromField, fact.toField).flatten.flatMap { fieldName =>
      fieldType(fieldName) match
        case Some(ValueShape.EnumRef(enumId)) if enumId == lifecycleEnum => None
        case _ =>
          Some(
            Diagnostic(
              TransitionFactEdgeTypeMismatch,
              path,
              s"edge field '$fieldName' must use lifecycle enum '$lifecycleEnum'"
            )
          )
    }
    recordKindFinding.toList ++ subjectFinding.toList ++ edgeFindings
