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

  // The log does not say who changed a field of an ephemeral entity.
  def argumentsUpdatingRows(command: UseCase.Command): List[Argument] =
    val updated = command.effects.toList
      .collect {
        case effect: Effect.Update if entity(effect).durability == Durability.Durable =>
          val fields = entity(effect).fields.map(_.name)
          if effect.fields.isEmpty then fields else fields.filter(effect.fields.contains)
      }
      .flatten
      .toSet
    command.args.filter {
      case _: PatchArgument => true
      case field: Field => updated(field.name)
    }

object Contract:
  private[cli] def apply(references: ContractReferences): Contract = new Contract(references)
