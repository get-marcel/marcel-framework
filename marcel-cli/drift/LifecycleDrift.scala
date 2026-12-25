package marcel.cli.drift

import io.circe.Encoder
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*

private[cli] object LifecycleDrift:
  import DriftDiagnostic.mismatch

  private final case class Edge(id: String, from: List[String], to: String, ref: String)
      derives Encoder.AsObject

  private object Edge:
    def of(transition: ActualTransition): Edge =
      Edge(transition.id, transition.from, transition.to, transition.ref)

    def of(edge: LifecycleEdge): Edge =
      Edge(edge.transition.id, edge.from.toList.map(_.ref), edge.to.ref, edge.transition.ref)

  /** How much of an entity's registered lifecycle the inspector read. */
  private enum LifecycleReading:
    case Complete(found: ActualLifecycle)
    case PartlyRead(found: ActualLifecycle)

    def found: ActualLifecycle

  private final case class ComparedLifecycle(
      entity: Entity,
      expected: Lifecycle,
      reading: LifecycleReading,
      path: String,
      contract: Contract
  ):
    private val found = reading.found
    private val expectedEnum = contract.enumeration(expected)

    def diagnostics: List[Diagnostic] =
      stateMachineMismatches ++ transitionPolicies ++ terminalMismatch.toList

    private def stateMachineMismatches: List[Diagnostic] =
      val expectedInitial = contract.initialState(expected).ref
      val expectedEdges = contract.edges(expected).map(Edge.of)
      val foundEdges = found.transitions.map(Edge.of)
      val isTransitionDrift = reading match
        // Unreadable edges are missing, never extra or reordered.
        case LifecycleReading.PartlyRead(_) => !isOrderedSubsequence(foundEdges, expectedEdges)
        case LifecycleReading.Complete(_) => expectedEdges != foundEdges
      List(
        Option.when(found.field != expected.field)(
          mismatch(
            DriftCode.LifecycleFieldMismatch,
            s"$path.field",
            s"${entity.ref} lifecycle uses a different state field",
            Divergence.of(expected = expected.field, actual = found.field),
            found.source
          )
        ),
        Option.when(found.enumRef != expectedEnum.ref)(
          mismatch(
            DriftCode.LifecycleEnumMismatch,
            s"$path.enum",
            s"${entity.ref} lifecycle uses a different enum",
            Divergence.of(expected = expectedEnum.ref, actual = found.enumRef),
            found.source
          )
        ),
        Option.when(found.initial != expectedInitial)(
          mismatch(
            DriftCode.LifecycleInitialMismatch,
            s"$path.initial",
            s"${entity.ref} lifecycle uses a different initial state",
            Divergence.of(expected = expectedInitial, actual = found.initial),
            found.source
          )
        ),
        Option.when(isTransitionDrift)(
          mismatch(
            DriftCode.LifecycleTransitionsMismatch,
            s"$path.transitions",
            s"${entity.ref} has different lifecycle transitions",
            Divergence.of(expected = expectedEdges, actual = foundEdges),
            found.source
          )
        )
      ).flatten

    private def terminalMismatch: Option[Diagnostic] =
      val outgoing = expected.transitions.flatMap(_.from.toList).toSet
      val expectedTerminal =
        expectedEnum.values.filterNot(value => outgoing(value.id)).map(_.ref)
      Option.when(found.terminal.toSet != expectedTerminal.toSet)(
        mismatch(
          DriftCode.LifecycleTerminalMismatch,
          s"$path.transitions",
          s"${entity.ref} derives different terminal states",
          Divergence.of(expected = expectedTerminal, actual = found.terminal),
          found.source
        )
      )

    private def transitionPolicies: List[Diagnostic] =
      val foundById = found.transitions.map(value => value.id -> value).toMap
      expected.transitions.zipWithIndex.flatMap { (transition, index) =>
        val transitionPath = s"$path.transitions[$index]"
        contract.document.drivers(entity.id, transition.id) match
          case owningCases @ (_ :: _) =>
            foundById
              .get(transition.id)
              .flatMap(decorativePolicy(transition, _, owningCases, transitionPath))
          case Nil if transition.access.isLiteral =>
            foundById
              .get(transition.id)
              .flatMap(accessMismatch(transition, _, transitionPath))
          case Nil =>
            Some(
              Diagnostic(
                DriftCode.UninspectableLifecycleAccess,
                s"$transitionPath.access",
                s"${transition.ref} uses lifecycle access that requires implementation review",
                source = Some(found.source)
              )
            )
      }

    /** Owned edges cannot declare runtime-ignored access or guards. */
    private def decorativePolicy(
        transition: Transition,
        foundTransition: ActualTransition,
        owningCases: List[UseCase.Command],
        transitionPath: String
    ): Option[Diagnostic] =
      val declaredPolicies = List(
        Option.when(foundTransition.declaresAccess)("an access literal"),
        Option.when(foundTransition.declaresGuard)("a guard")
      ).flatten
      Option.when(declaredPolicies.nonEmpty)(
        Diagnostic(
          DriftCode.DecorativePolicyOnOwnedTransition,
          transitionPath,
          s"${transition.ref} edge is owned by " +
            s"${owningCases.map(_.ref).mkString(", ")} but the Scala transition " +
            s"declares ${declaredPolicies.mkString(" and ")} that no command consumes",
          hint = Some(
            "The owning command's access and handler are the enforcement point; the state machine declares only the edge. Drop the access/guard from the transition declaration."
          ),
          source = Some(found.source)
        )
      )

    private def accessMismatch(
        transition: Transition,
        foundTransition: ActualTransition,
        transitionPath: String
    ): Option[Diagnostic] =
      DriftDiagnostic.accessMismatch(
        AccessSite.UnownedTransition,
        s"$transitionPath.access",
        s"${transition.ref} has different lifecycle transition access",
        ActualAccess.expectedFor(transition.access, contract.scopes),
        foundTransition.access,
        found.source
      )

  def diagnostics(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    val lifecyclePaths = contract.document.positionedEntities.map((entity, entityPath) =>
      entity -> s"$entityPath.lifecycle"
    )
    declarationIssues(lifecyclePaths, actual) ++
      lifecycles(lifecyclePaths, contract, actual) ++
      unownedLifecycles(contract, actual)

  private def declarationIssues(
      lifecyclePaths: List[(Entity, String)],
      actual: AppContractSnapshot
  ): List[Diagnostic] =
    val pathByEntityRef = lifecyclePaths.map((entity, path) => entity.ref -> path).toMap
    actual.lifecycleIssues.map { problem =>
      Diagnostic(
        problem.code,
        pathByEntityRef.getOrElse(problem.entityRef, "model.entities"),
        problem.message,
        source = Some(problem.source),
        hint = Some(
          "Declare exactly one lifecycle state machine per entity, as `given workflow: Transitions[<Entity>, <Status>]` on its companion; the runtime summons that one and ignores every other Transitions value."
        )
      )
    } ++ actual.unreadableLifecycleDeclarations.map { unreadable =>
      Diagnostic(
        DriftCode.UninspectableLifecycleDeclaration,
        pathByEntityRef.getOrElse(unreadable.entityRef, "model.entities"),
        unreadableLifecycleMessage(unreadable),
        source = Some(unreadable.source),
        hint = Some(unreadableLifecycleHint(unreadable.reason))
      )
    }

  private def unreadableLifecycleMessage(unreadable: UnreadableLifecycleDeclaration): String =
    val status = unreadable.enumRef
    unreadable.reason match
      case UnreadableLifecycleReason.NameNotLiteral =>
        "transition name must be a string literal for the contract to read it"
      case UnreadableLifecycleReason.NameEmpty => "transition name must not be empty"
      case UnreadableLifecycleReason.StateFieldNotSelector =>
        s"the ${unreadable.entityRef} state machine must select its $status field directly"
      case UnreadableLifecycleReason.InitialNotCase =>
        s"`initial` must name a $status case directly"
      case UnreadableLifecycleReason.FromNotCase => s"`from` must name $status cases directly"
      case UnreadableLifecycleReason.ToNotCase => s"`to` must name a $status case directly"
      case UnreadableLifecycleReason.TerminalNotCase =>
        s"`terminal` must list $status cases directly"
      case UnreadableLifecycleReason.TransitionNotReference =>
        s"the ${unreadable.entityRef} state machine must list each transition by its val"
      case UnreadableLifecycleReason.ListedNotTransition =>
        s"the ${unreadable.entityRef} state machine lists `${unreadable.valName}`, " +
          "which is not a transition(...) call"

  private def unreadableLifecycleHint(reason: UnreadableLifecycleReason): String = reason match
    case UnreadableLifecycleReason.NameNotLiteral =>
      "Write the transition name as a string literal: transition[<Entity>, <Status>](\"approve\", ...)."
    case UnreadableLifecycleReason.NameEmpty =>
      "Give the transition a non-empty name such as \"approve\"."
    case UnreadableLifecycleReason.StateFieldNotSelector =>
      "Pass the state field as a selector: Transitions[<Entity>, <Status>](_.status)(...)."
    case UnreadableLifecycleReason.InitialNotCase =>
      "Name the enum case itself, e.g. `initial = <Status>.Draft`, not a val or expression holding it."
    case UnreadableLifecycleReason.FromNotCase =>
      "Name the source cases themselves: `from = <Status>.Draft` or `from = List(<Status>.Draft, <Status>.Sent)`, not a val or expression holding them."
    case UnreadableLifecycleReason.ToNotCase =>
      "Name the target case itself, e.g. `to = <Status>.Approved`, not a val or expression holding it."
    case UnreadableLifecycleReason.TerminalNotCase =>
      "List the cases themselves: `terminal = Set(<Status>.Done)`, not a val or expression holding them."
    case UnreadableLifecycleReason.TransitionNotReference =>
      "Declare each transition as a val and list the vals: Transitions[<Entity>, <Status>](_.status)(initial = <Status>.Draft, approve, reject)."
    case UnreadableLifecycleReason.ListedNotTransition =>
      "Declare each listed val as a direct transition[<Entity>, <Status>](\"approve\", ...) call, not an alias or a helper's result."

  private def lifecycles(
      lifecyclePaths: List[(Entity, String)],
      contract: Contract,
      actual: AppContractSnapshot
  ): List[Diagnostic] =
    val actualLifecycles = actual.lifecycles.map(value => value.entityRef -> value).toMap
    val entitiesWithUnreadableDeclaration =
      actual.unreadableLifecycleDeclarations.map(_.entityRef).toSet
    val entitiesWithLifecycleIssue =
      actual.lifecycleIssues.map(_.entityRef).toSet ++ entitiesWithUnreadableDeclaration
    lifecyclePaths.flatMap { (entity, path) =>
      val reading = actualLifecycles
        .get(entity.ref)
        .map(found =>
          if entitiesWithUnreadableDeclaration(entity.ref) then LifecycleReading.PartlyRead(found)
          else LifecycleReading.Complete(found)
        )
      // Avoid duplicate missing-lifecycle errors after an extraction issue.
      val isAlreadyReported = reading.isEmpty && entitiesWithLifecycleIssue(entity.ref)
      if isAlreadyReported then Nil
      else
        entity.lifecycle.filter(_.transitions.nonEmpty).toList.flatMap { expected =>
          reading match
            case None => List(missingLifecycle(entity, expected, path, contract))
            case Some(found) =>
              ComparedLifecycle(entity, expected, found, path, contract).diagnostics
        }
    }

  private def isOrderedSubsequence[A](values: List[A], within: List[A]): Boolean =
    values
      .foldLeft(Option(within))((remaining, value) =>
        remaining.map(_.dropWhile(_ != value)).collect { case `value` :: rest => rest }
      )
      .isDefined

  private def missingLifecycle(
      entity: Entity,
      expected: Lifecycle,
      path: String,
      contract: Contract
  ): Diagnostic =
    // Owned edges use command access; literal edges are scaffolded.
    val needsManualLifecycle = expected.transitions.exists(transition =>
      !contract.document.isDriven(entity.id, transition.id) &&
        !transition.access.isLiteral
    )
    Diagnostic(
      DriftCode.MissingLifecycleDeclaration,
      path,
      s"missing Scala Transitions declaration for ${entity.ref}",
      hint = Some(
        if needsManualLifecycle then
          "Implement the literal lifecycle declaration manually; marcel app scaffold cannot generate owner/custom transition access."
        else "Run marcel app scaffold to add the literal lifecycle declaration."
      )
    )

  private def unownedLifecycles(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    val lifecycleEntityRefs =
      contract.document.model.entities.filter(_.lifecycle.nonEmpty).map(_.ref).toSet
    actual.lifecycles.filterNot(value => lifecycleEntityRefs(value.entityRef)).map { lifecycle =>
      Diagnostic(
        DriftCode.UnownedLifecycleDeclaration,
        "model.entities",
        s"Scala lifecycle for ${lifecycle.entityRef} has no contract lifecycle declaration",
        source = Some(lifecycle.source)
      )
    }
