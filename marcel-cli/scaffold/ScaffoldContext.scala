package marcel.cli.scaffold

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.workspace.*

/** The contract and what the compiled app declares, for the scaffolders. */
private[cli] final case class ScaffoldContext private (
    contract: Contract,
    snapshot: AppContractSnapshot,
    operationsByRef: Map[String, ActualOperation],
    handlersByOperation: Map[String, ActualHandler],
    backReferencesByTarget: Map[String, List[ScaffoldContext.BackReference]]
):
  import ScaffoldContext.*

  val declaredRefs: Set[String] = snapshot.topLevelDeclarationsByRef.keySet
  val existingEntityRefs: Set[String] = snapshot.entities.map(_.ref).toSet
  val existingSchemaEntityRefs: Set[String] = snapshot.schemaEntities.toSet
  val existingEnumRefs: Set[String] = snapshot.enums.map(_.ref).toSet
  val existingOperationRefs: Set[String] = snapshot.operations.map(_.ref).toSet
  val existingNavigationRefs: Set[String] = snapshot.navigations.map(_.ref).toSet
  private val existingTransitions: Set[(String, String)] = snapshot.lifecycles
    .flatMap(lifecycle =>
      lifecycle.transitions.map(transition => lifecycle.entityRef -> transition.id)
    )
    .toSet
  private val entitiesWithUnreadableLifecycle: Set[String] =
    snapshot.unreadableLifecycleDeclarations.map(_.entityRef).toSet

  /** Read, or possibly among the declarations the inspector could not read. */
  def isTransitionPossiblyDeclared(entityRef: String, transitionId: String): Boolean =
    existingTransitions((entityRef, transitionId)) || entitiesWithUnreadableLifecycle(entityRef)
  val existingTemporalRules: Set[(String, String)] =
    snapshot.temporalRules.map(rule => rule.entityRef -> rule.key).toSet

  val missingEntityRefs: Set[String] =
    contract.document.model.entities.map(_.ref).toSet -- existingEntityRefs
  val missingEnumRefs: Set[String] =
    contract.document.model.enums.map(_.ref).toSet -- existingEnumRefs

  def isDeclared(ref: String): Boolean = declaredRefs(ref)

  def declaration(ref: String): Option[ActualDeclaration] =
    snapshot.topLevelDeclarationsByRef.get(ref)

  /** Whether `Patch[<shape>]` may be spelled: the name is free or holds this patch's shape. */
  def canSpellPatch(patch: PatchOf): Boolean =
    snapshot.declarationTakingPatchShape(patch, contract.entity(patch).ref).isEmpty

  /** A derived name a non-product holds blocks its owner. */
  lazy val derivedNamesTaken: Map[String, ActualDeclaration] =
    snapshot.nonProductsTakingDerivedNames(contract.document)

  def renderField(field: Field, ownerName: String): String =
    val base = renderShape(field.`type`, DerivedProducts.nested(ownerName, field.name))
    if field.required then base else s"Option[$base]"

  def renderFieldDeclaration(field: Field, ownerName: String): String =
    s"${ScalaIdentifier.render(field.name)}: ${renderField(field, ownerName)}"

  def renderDeclaredFieldDeclaration(entity: Entity, field: Field): String =
    snapshot.entities
      .find(_.ref == entity.ref)
      .flatMap(_.fields.find(_.name == field.name)) match
      case Some(declared) =>
        s"${ScalaIdentifier.render(field.name)}: ${declared.sourceType}"
      case None => renderFieldDeclaration(field, entity.ref)

  def renderShape(shape: ValueShape, productName: String): String = shape match
    case _: ValueShape.ObjectOf => productName
    case ValueShape.ListOf(items, _, _) => s"List[${renderShape(items, productName)}]"
    case other => SemanticTypes.source(other, contract)

  def renderResult(query: UseCase.Query): String =
    renderShape(query.result, DerivedProducts.resultRoot(query))

  def forwardAccessors(entity: Entity): List[GeneratedMethod] =
    entity.fields.flatMap { field =>
      field.`type` match
        case reference: ValueShape.Reference if field.name.endsWith("Id") =>
          val name = field.name.stripSuffix("Id")
          Some(
            GeneratedMethod(
              name,
              s"def ${ScalaIdentifier.render(name)}(using db: Db): " +
                s"Option[${contract.targetRef(reference)}] = " +
                s"${ScalaIdentifier.render(field.name)}.resolve"
            )
          )
        case ValueShape.ListOf(reference: ValueShape.Reference, _, _)
            if field.name.endsWith("Ids") =>
          val name = field.name.stripSuffix("Ids") + "s"
          Some(
            GeneratedMethod(
              name,
              s"def ${ScalaIdentifier.render(name)}(using db: Db): " +
                s"List[${contract.targetRef(reference)}] = " +
                s"${ScalaIdentifier.render(field.name)}.resolve"
            )
          )
        case _ => None
    }

  def backReferences(targetRef: String): List[BackReference] =
    backReferencesByTarget.getOrElse(targetRef, Nil)

  def scopeCases: List[String] =
    contract.document.model.roles.map(_.scope).distinct.flatMap(ScalaIdentifier.scopeCase)

  def appScopeDeclaration: Option[ActualDeclaration] =
    snapshot.declarations
      .filter(declaration =>
        declaration.ref == "AppScope" && declaration.kind == DeclarationKind.Enum
      )
      .minByOption(_.source)(using SourceRoot.namePrecedence)

  def appMainDeclaration: Option[ActualDeclaration] = declaration("AppMain")

private[cli] object ScaffoldContext:
  final case class GeneratedMethod(name: String, source: String)

  final case class BackReference(
      targetRef: String,
      childRef: String,
      fieldName: String,
      name: String,
      source: String
  )

  def apply(contract: Contract, snapshot: AppContractSnapshot): ScaffoldContext =
    val operationsByRef = snapshot.operations.map(operation => operation.ref -> operation).toMap
    val handlersByOperation = snapshot.handlers
      .flatMap(handler => handler.operationRefs.map(_ -> handler))
      .groupBy(_._1)
      .view
      .mapValues(_.head._2)
      .toMap
    val incoming = contract.document.model.entities.flatMap { child =>
      child.fields.flatMap { field =>
        directReference(field.`type`)
          .map(contract.target)
          .collect { case ReferenceTarget.App(target) => (target, child, field) }
      }
    }
    val backReferences = incoming
      .groupBy { case (target, _, _) => target.ref }
      .view
      .mapValues { targetIncoming =>
        targetIncoming
          .groupBy { case (_, child, _) => child.ref }
          .toList
          .sortBy(_._1)
          .flatMap { case (_, childIncoming) =>
            val child = childIncoming.head._2
            val label = ScalaIdentifier.schemaLabel(child, snapshot)
            childIncoming.sortBy(_._3.name).map { case (target, _, field) =>
              val name =
                if childIncoming.size == 1 then label
                else s"${field.name.stripSuffix("Id").stripSuffix("Ids")}${child.ref}s"
              BackReference(
                target.ref,
                child.ref,
                field.name,
                name,
                s"def ${ScalaIdentifier.render(name)}(using db: Db): List[${child.ref}] =\n    " +
                  s"db.${ScalaIdentifier.render(label)}" +
                  s".referencing(_.${ScalaIdentifier.render(field.name)}, this.id)"
              )
            }
          }
      }
      .toMap
    new ScaffoldContext(
      contract,
      snapshot,
      operationsByRef,
      handlersByOperation,
      backReferences
    )

  private def directReference(shape: ValueShape): Option[ValueShape.Reference] = shape match
    case reference: ValueShape.Reference => Some(reference)
    case ValueShape.ListOf(reference: ValueShape.Reference, _, _) => Some(reference)
    case _ => None
