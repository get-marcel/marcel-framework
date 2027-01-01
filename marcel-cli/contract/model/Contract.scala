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

  /** The plain arguments of `command` that it writes to a row that already exists, read off the
    * names it shares with the fields of an entity it updates.
    */
  def argumentsUpdatingRows(command: UseCase.Command): List[Field] =
    val updated = command.effects.toList
      .collect { case effect: Effect.Update =>
        val fields = entity(effect).fields.map(_.name)
        if effect.fields.isEmpty then fields else fields.filter(effect.fields.contains)
      }
      .flatten
      .toSet
    command.args.collect { case argument: Field if updated(argument.name) => argument }

  /** Whether `command` can replace a value someone else changed after the person saw it. */
  def canOverwriteNewerData(command: UseCase.Command): Boolean =
    command.patchArguments.nonEmpty || argumentsUpdatingRows(command).nonEmpty

object Contract:
  private[cli] def apply(references: ContractReferences): Contract = new Contract(references)
