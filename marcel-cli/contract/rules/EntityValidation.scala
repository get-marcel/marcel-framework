package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object EntityValidation:
  import ContractCode.*

  def diagnostics(references: ContractReferences): List[Diagnostic] =
    references.document.positionedEntities.flatMap((entity, path) =>
      entityDiagnostics(entity, path, references)
    )

  private def entityDiagnostics(
      entity: Entity,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    metadataDiagnostics(entity, path) ++
      fieldDiagnostics(entity, path, references) ++
      ReferenceValidation.duplicateCaptureTargets(entity, path) ++
      ownershipDiagnostic(entity, path, references).toList ++
      visibilityDiagnostics(entity, path, references)

  private def metadataDiagnostics(entity: Entity, path: String): List[Diagnostic] =
    List(
      Option.when(SystemEntity.isSystemEntityId(entity.id))(
        Diagnostic(
          ReservedEntityId,
          s"$path.id",
          s"'${entity.id}' is a framework system entity and cannot be declared by the app",
          Some(
            s"reference it from a field with {\"kind\": \"reference\", \"entity\": \"${entity.id}\"}"
          )
        )
      ),
      Option.when(SystemEntity.isSystemEntityRef(entity.ref))(
        Diagnostic(
          ReservedEntityRef,
          s"$path.ref",
          s"'${entity.ref}' is the framework's system entity type and cannot name an app entity"
        )
      ),
      BlankProse.diagnostic(entity.title, TitleRequired, s"$path.title", "title"),
      BlankProse.diagnostic(
        entity.description,
        DescriptionRequired,
        s"$path.description",
        "description"
      )
    ).flatten

  private def fieldDiagnostics(
      entity: Entity,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    val duplicateNames = DeclaredId.duplicates(
      entity.fields.zipWithIndex.map((field, index) =>
        DeclaredId(field.name, s"$path.fields[$index].name")
      ),
      DuplicateField
    )
    duplicateNames ++ entity.fields.zipWithIndex.flatMap { (field, index) =>
      val fieldPath = s"$path.fields[$index]"
      FieldValidation.diagnostics(field, fieldPath, references) ++
        ReferenceValidation.fieldDiagnostics(field, fieldPath, entity, references) ++
        FilePlacementValidation.entityField(field, fieldPath, entity)
    }

  private def ownershipDiagnostic(
      entity: Entity,
      path: String,
      references: ContractReferences
  ): Option[Diagnostic] =
    references.ownerField(entity).filterNot(isRequiredUserReference).map { ownerField =>
      Diagnostic(
        OwnerFieldNotUserReference,
        s"$path.ownership.ownerField",
        s"owner field '${ownerField.name}' must be a required reference to '${SystemEntity.User.id}'",
        Some(
          "the runtime stamps the owner from the logged-in account, so the field is " +
            "RefTo[User]; a participant the caller chooses (assignee, opponent) is a plain " +
            s"'${SystemEntity.User.id}' reference without ownership"
        )
      )
    }

  private def isRequiredUserReference(field: Field): Boolean =
    field.required && field.`type` == ValueShape.Reference(SystemEntity.User.id)

  private def visibilityDiagnostics(
      entity: Entity,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    entity.visibility match
      case custom: Visibility.Custom =>
        visibilityRuleDiagnostics(references.rule(custom), s"$path.visibility.rule")
      case _ => Nil

  private def visibilityRuleDiagnostics(rule: Rule, path: String): List[Diagnostic] =
    val isAccessRule = rule.enforcement.exists(_.isInstanceOf[Enforcement.AccessRule])
    List(
      Option.when(!isAccessRule)(
        Diagnostic(
          VisibilityRuleNotAccess,
          path,
          s"visibility rule '${rule.id}' has no 'access' enforcement",
          Some(
            "A custom visibility references a rule that decides who may read the entity's rows; " +
              "give it an enforcement of kind 'access'."
          )
        )
      ),
      visibilityDescriptionDiagnostic(rule, path)
    ).flatten

  private val VisibilityDescriptionHint =
    "The rule's description must state who can read which rows of the entity: the coder " +
      "implements that sentence as the read rule and the reviewer checks the predicate " +
      "against it."

  private def visibilityDescriptionDiagnostic(rule: Rule, path: String): Option[Diagnostic] =
    rule.description match
      case None =>
        Some(
          Diagnostic(
            VisibilityRuleDescriptionRequired,
            path,
            s"visibility rule '${rule.id}' has no description",
            Some(VisibilityDescriptionHint)
          )
        )
      case Some(description) if NonBlankText.isBlank(description) =>
        Some(
          Diagnostic(
            VisibilityRuleDescriptionRequired,
            path,
            s"visibility rule '${rule.id}' description cannot be blank",
            Some(s"$VisibilityDescriptionHint ${BlankProse.Rule}")
          )
        )
      case Some(_) => None
