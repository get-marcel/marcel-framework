package marcel.cli.drift

import cats.data.NonEmptyList
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*

private[cli] object UseCaseDrift:
  import DriftDiagnostic.{missing, mismatch}

  private final case class ComparedOperation(
      expected: UseCase.Operation,
      found: ActualOperation,
      path: String,
      isRegistered: Boolean,
      contract: Contract,
      shapes: ShapeLookup
  ):
    def diagnostics: List[Diagnostic] =
      kindMismatch.toList ++ argumentDrift ++ accessDrift.toList ++ resultDrift.toList ++
        missingConflictDecision.toList ++ missingHandler.toList ++ missingRegistration.toList

    private def kindMismatch: Option[Diagnostic] =
      Option.when(found.kind != expected.kind)(
        mismatch(
          DriftCode.OperationKindMismatch,
          s"$path.type",
          s"${expected.ref} has use-case type '${found.kind.wireName}' in Scala",
          Divergence.of(expected = expected.useCaseType, actual = found.kind.useCaseType),
          found.specSource
        )
      )

    private def argumentDrift: List[Diagnostic] =
      FieldDrift.diagnostics(
        expected.args,
        found.arguments,
        s"$path.args",
        found.argumentSource,
        shapes
      )

    private def resultDrift: Option[Diagnostic] = expected match
      case query: UseCase.Query => queryResult(query)
      case _: UseCase.Command => None

    // The compiler already demands the decision of a command with a Patch.
    private def missingConflictDecision: Option[Diagnostic] = expected match
      case command: UseCase.Command if found.isConflictUndecided =>
        NonEmptyList.fromList(contract.argumentsUpdatingRows(command)).map { arguments =>
          val names = arguments.map(_.name).toList.mkString(", ")
          Diagnostic(
            DriftCode.MissingConflictDecision,
            s"$path.effects",
            s"${command.ref} writes $names to a row that may exist and does not say what happens " +
              "when someone else changed it after the person saw it",
            hint = Some(
              s"Add `override def whenDataChangedSinceSeen(conflict: Conflict[${command.ref}]) = " +
                "Reject(Copy.x)` when overwriting would lose another person's decision, or answer " +
                "`Overwrite` when the latest save is the right one. Read `conflict` to decide per " +
                "field or to put the current value in the message."
            ),
            source = Some(found.specSource)
          )
        }
      case _ => None

    private def missingHandler: Option[Diagnostic] =
      Option.when(found.handler.isEmpty)(
        missing(DriftCode.MissingHandler, s"$path.ref", s"handler for ${expected.ref}")
      )

    private def missingRegistration: Option[Diagnostic] =
      Option.when(!isRegistered)(
        Diagnostic(
          DriftCode.MissingRegistration,
          s"$path.ref",
          s"${DerivedProducts.handlerName(expected.ref)} exists or is required but is not registered in AppMain",
          hint = Some(
            "marcel app scaffold registers exact generated CRUD; complete other pending handlers and register them explicitly."
          )
        )
      )

    private def queryResult(query: UseCase.Query): Option[Diagnostic] =
      val shape = query.result
      found.resultType.map(_.contractSpelling) match
        case None =>
          Some(missing(DriftCode.MissingQueryResultType, s"$path.result", query.ref))
        case Some(scalaType) if ShapeConformance.isConformant(shape, scalaType, shapes) =>
          None
        case Some(scalaType) =>
          val difference = ShapeConformance.explainMismatch(shape, scalaType, shapes)
          Some(
            mismatch(
              DriftCode.QueryResultTypeMismatch,
              s"$path.result",
              s"${query.ref} has an incompatible result type" +
                difference.map(detail => s" — $detail").getOrElse(""),
              Divergence.of(
                expected = SemanticTypes.expected(shape, shapes.references),
                actual = scalaType
              ),
              found.specSource
            )
          )

    private def accessDrift: Option[Diagnostic] =
      found.access match
        case SpecAccess.Uninspectable =>
          Some(
            Diagnostic(
              DriftCode.UninspectableAccessDeclaration,
              s"$path.access",
              s"${expected.ref} does not expose a supported literal AccessRule",
              source = Some(found.specSource)
            )
          )
        case SpecAccess.Declared(foundAccess) =>
          DriftDiagnostic.accessMismatch(
            AccessSite.UseCase,
            s"$path.access",
            s"${expected.ref} has different access metadata",
            ActualAccess.expectedFor(expected.access, contract.scopes),
            foundAccess,
            found.specSource
          )

  def diagnostics(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    val shapes = ShapeLookup(contract, actual.productsByRef)
    val registeredRefs = actual.registrations.map(_.ref).toSet
    operations(contract, actual, registeredRefs, shapes) ++
      navigations(contract, actual) ++
      unownedNavigations(contract, actual) ++
      unownedOperations(contract, actual, registeredRefs)

  private def operations(
      contract: Contract,
      actual: AppContractSnapshot,
      registeredRefs: Set[String],
      shapes: ShapeLookup
  ): List[Diagnostic] =
    val actualOperations = actual.operations.map(operation => operation.ref -> operation).toMap
    contract.document.operations.flatMap { expected =>
      val path = contract.document.useCasePath(expected)
      actualOperations.get(expected.ref) match
        case None =>
          List(missing(DriftCode.MissingOperationDeclaration, s"$path.ref", expected.ref))
        case Some(found) =>
          val isRegistered = registeredRefs(expected.ref)
          ComparedOperation(expected, found, path, isRegistered, contract, shapes).diagnostics
    }

  private def navigations(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    val actualNavigations = actual.navigations.map(value => value.ref -> value).toMap
    contract.document.navigations.flatMap { expected =>
      val path = contract.document.useCasePath(expected)
      actualNavigations.get(expected.ref) match
        case None if actual.staticPageRoutes.contains(expected.route) => None
        case None =>
          Some(missing(DriftCode.MissingNavigationDeclaration, s"$path.ref", expected.ref))
        case Some(found) if expected.route != found.route =>
          Some(
            mismatch(
              DriftCode.RouteMismatch,
              s"$path.route",
              s"${expected.ref} has a different literal route",
              Divergence.of(expected = expected.route, actual = found.route),
              found.source
            )
          )
        case Some(_) => None
    }

  /** The skeleton's welcome route passes until the contract is initialized. */
  private def unownedNavigations(
      contract: Contract,
      actual: AppContractSnapshot
  ): List[Diagnostic] =
    if !contract.document.isInitialized then Nil
    else
      val ownedNavigationRefs = contract.document.navigations.map(_.ref).toSet
      actual.navigations.filterNot(value => ownedNavigationRefs(value.ref)).map { navigation =>
        Diagnostic(
          DriftCode.UnownedNavigationDeclaration,
          "",
          s"Scala navigation ${navigation.ref} has no contract use case",
          source = Some(navigation.source)
        )
      }

  private def unownedOperations(
      contract: Contract,
      actual: AppContractSnapshot,
      registeredRefs: Set[String]
  ): List[Diagnostic] =
    val ownedRefs = contract.document.operations.map(_.ref).toSet
    val transitionDoors = contract.document.transitions
      .map((entity, transition) => transition.ref -> (entity, transition))
      .toMap
    actual.operations.filterNot(operation => ownedRefs(operation.ref)).flatMap { operation =>
      transitionDoors.get(operation.ref) match
        case Some((doorEntity, doorTransition)) =>
          // A transition ref colliding with a command is a duplicate door.
          val owningCases = contract.document.drivers(doorEntity.id, doorTransition.id)
          Option.when(owningCases.nonEmpty)(
            TransitionDoorDrift.duplicateDoor(
              contract,
              doorEntity,
              doorTransition,
              owningCases,
              Some(operation.specSource)
            )
          )
        case None =>
          Some(
            Diagnostic(
              if registeredRefs(operation.ref) then DriftCode.UnownedExposedOperation
              else DriftCode.UnownedOperationDeclaration,
              "",
              s"Scala ${operation.kind.wireName} ${operation.ref} has no contract use case",
              source = Some(operation.specSource)
            )
          )
    }
