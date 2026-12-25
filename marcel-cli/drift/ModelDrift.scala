package marcel.cli.drift

import io.circe.syntax.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*

private[cli] object ModelDrift:
  import DriftDiagnostic.{missing, mismatch}

  def diagnostics(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    val shapes = ShapeLookup(contract, actual.productsByRef)
    schemaMembership(contract, actual).toList ++
      entities(contract, actual, shapes) ++
      unownedEntities(contract, actual) ++
      enums(contract, actual) ++
      unownedEnums(contract, actual)

  private def schemaMembership(
      contract: Contract,
      actual: AppContractSnapshot
  ): Option[Diagnostic] =
    val expected = contract.document.model.entities.map(_.ref).sorted
    val found = actual.schemaEntities.sorted
    Option.when(expected != found)(
      Diagnostic(
        DriftCode.SchemaMembershipMismatch,
        "model.entities",
        "Scala Schema membership differs from the contract",
        expected = Some(expected.asJson),
        actual = Some(found.asJson)
      )
    )

  private def entities(
      contract: Contract,
      actual: AppContractSnapshot,
      shapes: ShapeLookup
  ): List[Diagnostic] =
    val actualEntities = actual.entities.map(entity => entity.ref -> entity).toMap
    contract.document.positionedEntities.flatMap { (expected, path) =>
      actualEntities.get(expected.ref) match
        case None => List(missing(DriftCode.MissingEntityDeclaration, s"$path.ref", expected.ref))
        case Some(found) =>
          FieldDrift.diagnostics(
            expected.fields,
            found.fields,
            s"$path.fields",
            found.source,
            shapes
          ) ++ entityMetadata(expected, found, path)
    }

  private def entityMetadata(
      expected: Entity,
      found: ActualEntity,
      path: String
  ): List[Diagnostic] =
    val expectedUnique = expected.unique.map(value => value.fields.toList -> value.normalized)
    val actualUnique = found.unique.map(value => value.fields -> value.normalized)
    val expectedOwnership = expected.ownership.map(_.ownerField)
    val expectedVisibility = ActualVisibility.expectedFor(expected.visibility)
    List(
      Option.when(expectedUnique != actualUnique)(
        mismatch(
          DriftCode.EntityUniqueMismatch,
          s"$path.unique",
          s"${expected.ref} has different uniqueness metadata",
          Divergence.of(expected = expected.unique, actual = found.unique),
          found.source
        )
      ),
      Option.when(expectedOwnership != found.ownership)(
        mismatch(
          DriftCode.EntityOwnershipMismatch,
          s"$path.ownership",
          s"${expected.ref} has different ownership metadata",
          Divergence.of(expected = expectedOwnership, actual = found.ownership),
          found.source
        )
      ),
      Option.when(expected.boundedness != found.boundedness)(
        mismatch(
          DriftCode.EntityBoundednessMismatch,
          s"$path.boundedness",
          s"${expected.ref} has different boundedness metadata",
          Divergence.of(expected = expected.boundedness, actual = found.boundedness),
          found.source
        )
      ),
      Option.when(expectedVisibility != found.visibility)(
        mismatch(
          DriftCode.EntityVisibilityMismatch,
          s"$path.visibility",
          s"${expected.ref} has different read visibility metadata",
          Divergence.of(expected = expectedVisibility, actual = found.visibility),
          found.source
        )
      )
    ).flatten

  private def unownedEntities(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    val ownedEntityRefs = contract.document.model.entities.map(_.ref).toSet
    actual.entities.filterNot(entity => ownedEntityRefs(entity.ref)).map { entity =>
      Diagnostic(
        DriftCode.UnownedEntityDeclaration,
        "",
        s"Scala entity ${entity.ref} has no contract model declaration",
        source = Some(entity.source)
      )
    }

  private def enums(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    val actualEnums = actual.enums.map(value => value.ref -> value).toMap
    contract.document.positionedEnums.flatMap { (expected, path) =>
      val values = expected.values.toList.map(_.ref)
      actualEnums.get(expected.ref) match
        case None => Some(missing(DriftCode.MissingEnumDeclaration, s"$path.ref", expected.ref))
        case Some(found) =>
          Option.when(values != found.values)(
            mismatch(
              DriftCode.EnumValuesMismatch,
              s"$path.values",
              s"Scala enum ${expected.ref} has different ordered cases",
              Divergence.of(expected = values, actual = found.values),
              found.source
            )
          )
    }

  private def unownedEnums(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    val ownedEnumRefs = contract.document.model.enums.map(_.ref).toSet
    actual.enums.filterNot(value => ownedEnumRefs(value.ref)).map { value =>
      Diagnostic(
        DriftCode.UnownedEnumDeclaration,
        "",
        s"Scala enum ${value.ref} has no contract model declaration",
        source = Some(value.source)
      )
    }
