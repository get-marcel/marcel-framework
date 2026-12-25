package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object NamingValidation:
  import ContractCode.*

  def diagnostics(references: ContractReferences): List[Diagnostic] =
    duplicateIds(references.document) ++
      derivedProductNameCollisions(references) ++
      patchShapeNameCollisions(references.document) ++
      ruleErrorNameCollisions(references.document)

  private final case class IdNamespace(code: ContractCode, declaredIds: List[DeclaredId])

  private def namespaces(document: ContractDocument): List[IdNamespace] =
    val model = document.model
    val decisionIds = IdNamespace(
      DuplicateDecisionId,
      document.decisions.zipWithIndex.map((decision, index) =>
        DeclaredId(decision.id, s"decisions[$index].id")
      )
    )
    val entityRefs = IdNamespace(
      DuplicateEntityRef,
      document.positionedEntities.map((entity, path) => DeclaredId(entity.ref, s"$path.ref"))
    )
    val enumRefs = IdNamespace(
      DuplicateEnumRef,
      model.enums.zipWithIndex.map((contractEnum, index) =>
        DeclaredId(contractEnum.ref, s"model.enums[$index].ref")
      )
    )
    val enumValueRefs = model.enums.zipWithIndex.map((contractEnum, enumIndex) =>
      IdNamespace(
        DuplicateEnumValueRef,
        contractEnum.values.toList.zipWithIndex.map((value, index) =>
          DeclaredId(value.ref, s"model.enums[$enumIndex].values[$index].ref")
        )
      )
    )
    val domainIds = IdNamespace(
      DuplicateDomainId,
      document.domains.zipWithIndex.map((domain, index) =>
        DeclaredId(domain.id, s"domains[$index].id")
      )
    )
    // Diagram ids are contract-wide: translation keys omit the domain id.
    val diagramIds = IdNamespace(
      DuplicateDiagramId,
      document.positionedDiagrams.map((diagram, path) => DeclaredId(diagram.id, s"$path.id"))
    )
    val useCaseRefs = IdNamespace(
      DuplicateUseCaseRef,
      document.positionedCases.map((useCase, path) => DeclaredId(useCase.ref, s"$path.ref"))
    )
    val temporalRuleIds = IdNamespace(
      DuplicateTemporalRuleId,
      document.positionedTemporalRules.map((rule, path) => DeclaredId(rule.id, s"$path.id"))
    )
    decisionIds :: entityRefs :: enumRefs :: enumValueRefs :::
      domainIds :: diagramIds :: useCaseRefs :: temporalRuleIds :: Nil

  private def duplicateIds(document: ContractDocument): List[Diagnostic] =
    namespaces(document).flatMap(namespace =>
      DeclaredId.duplicates(namespace.declaredIds, namespace.code)
    )

  /** Position-derived object names must not collide in generated source. */
  private def derivedProductNameCollisions(references: ContractReferences): List[Diagnostic] =
    DerivedNameConflicts.conflicts(references).map { conflict =>
      val (path, message) = conflict match
        case DerivedNameConflict.Reserved(name, path, owner) =>
          (path, s"object shape names its Scala type '$name', which already belongs to $owner")
        case DerivedNameConflict.Divergent(name, path, otherPath) =>
          (
            path,
            s"object shape names its Scala type '$name', which another object shape at " +
              s"'$otherPath' names too with different fields"
          )
      Diagnostic(
        DerivedDtoNameCollision,
        path,
        message,
        Some(
          "Sync derives an object shape's Scala name from its position " +
            "(<Entity|Command><Field>, <Query>Result, <Query>Item). Rename the field or the " +
            "declaration so the derived name is unique."
        )
      )
    }

  private def patchShapeNameCollisions(document: ContractDocument): List[Diagnostic] =
    DerivedNameConflicts.patchShapeConflicts(document).map {
      case PatchShapeConflict.Reserved(name, path, owner) =>
        Diagnostic(PatchShapeNameCollision, path, s"patch shape '$name' already belongs to $owner")
      case PatchShapeConflict.Divergent(name, path, otherPath, difference) =>
        val differs = difference match
          case PatchDifference.Entity => "patches another entity than"
          case PatchDifference.Fields => "edits other fields than"
          case PatchDifference.FieldOrder => "lists its fields in another order than"
        Diagnostic(
          PatchShapeNameCollision,
          path,
          s"patch shape '$name' $differs the patch at '$otherPath'",
          Some("One shape name is one case class: give each entity and field list its own name.")
        )
    }

  /** Blocking codes must render to distinct generated RuleErrors names. */
  private def ruleErrorNameCollisions(document: ContractDocument): List[Diagnostic] =
    RuleErrorNames.nameCollisions(document).flatMap { (name, declarations) =>
      declarations.map { declaration =>
        val collidingCodes = declarations.map(_.code).distinct.filterNot(_ == declaration.code)
        Diagnostic(
          RuleErrorNameCollision,
          declaration.path,
          s"rule '${declaration.ruleId}' declares '${declaration.code}', which renders " +
            s"RuleErrors.$name — and so does ${collidingCodes.mkString("'", "', '", "'")}",
          Some("Rename one of the codes so each blocking code renders its own val.")
        )
      }
    }
