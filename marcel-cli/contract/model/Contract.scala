package marcel.cli.contract.model

/** A validated document and the resolved lookups its consumers share. */
final class Contract private (references: ContractReferences) extends ShapeReferences:
  val document: ContractDocument = references.document

  export references.{
    anchorField,
    attachedRules,
    attachedTemporalRules,
    declaredAccess,
    edges,
    entity,
    enumeration,
    governedUseCases,
    initialState,
    ownRules,
    rule,
    scopes,
    shownEntities,
    target,
    targetRef,
    transition,
    triggeredCommands,
    usedQueries
  }

object Contract:
  private[cli] def apply(references: ContractReferences): Contract = new Contract(references)
