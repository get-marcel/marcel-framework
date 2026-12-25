package marcel.cli.drift

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*

/** A lifecycle edge a use case drives has that use case as its only door. */
private[cli] object TransitionDoorDrift:

  /** Each declaration named for a driven transition is a second door to it. */
  def diagnostics(contract: Contract, snapshot: AppContractSnapshot): List[Diagnostic] =
    val useCaseRefs = contract.document.allCases.map(_.ref).toSet
    for
      (entity, transition) <- contract.document.transitions
      owning = contract.document.drivers(entity.id, transition.id)
      if owning.nonEmpty && !useCaseRefs(transition.ref)
      declaration <- snapshot.topLevelDeclarationsByRef.get(transition.ref).toList
    yield duplicateDoor(contract, entity, transition, owning, Some(declaration.source))

  def duplicateDoor(
      contract: Contract,
      entity: Entity,
      transition: Transition,
      owners: List[UseCase.Command],
      source: Option[SourceLocation]
  ): Diagnostic =
    val rules = contract.attachedRules(transition).map(_.id)
    val ruleClause =
      if rules.isEmpty then ""
      else s" and does not carry rule(s) ${rules.mkString("'", "', '", "'")}"
    Diagnostic(
      DriftCode.DuplicateTransitionDoor,
      s"model.entities.${entity.id}.lifecycle.transitions.${transition.id}",
      s"${transition.ref} is a second door for ${entity.id}.lifecycle.${transition.id} — " +
        s"the edge is owned by ${owners.map(_.ref).mkString(", ")}$ruleClause",
      hint = Some(
        "Delete the hand-written command; route this state change through the owning use case's command."
      ),
      source = source
    )
