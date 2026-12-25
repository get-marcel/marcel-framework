package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object PatchValidation:
  import ContractCode.*

  def diagnostics(
      command: UseCase.Command,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    command.patchArguments.flatMap { (argument, index) =>
      val patchPath = s"$path.args[$index].type"
      lockedFieldDiagnostics(argument.patch, patchPath, references) ++
        updateDiagnostics(command, argument.patch, patchPath)
    }

  private def lockedFieldDiagnostics(
      patch: PatchOf,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    val locked = lockedFields(references.entity(patch))
    patch.fields.toList.zipWithIndex.flatMap((name, index) =>
      locked
        .get(name)
        .map(reason =>
          Diagnostic(PatchFieldNotEditable, s"$path.fields[$index]", s"'$name' is $reason")
        )
    )

  private def updateDiagnostics(
      command: UseCase.Command,
      patch: PatchOf,
      path: String
  ): List[Diagnostic] =
    val updates = command.effects.toList.collect {
      case update: Effect.Update
          if update.entity == patch.entity && isSingleRowFieldUpdate(update) =>
        update
    }
    if updates.isEmpty then
      List(
        Diagnostic(
          PatchWithoutUpdate,
          path,
          s"no single-row update of entity '${patch.entity}' applies this patch",
          Some(
            s"""Declare {"kind":"update","entity":"${patch.entity}"} on this command, listing the patch fields among its fields."""
          )
        )
      )
    else if updates.exists(_.fields.isEmpty) then Nil
    else
      val written = updates.flatMap(_.fields).toSet
      patch.fields.toList.zipWithIndex.collect {
        case (name, index) if !written(name) =>
          Diagnostic(
            PatchFieldNotUpdated,
            s"$path.fields[$index]",
            s"'$name' is not among the fields the update of entity '${patch.entity}' writes"
          )
      }

  private def isSingleRowFieldUpdate(update: Effect.Update): Boolean =
    update.cardinality == Cardinality(1, Some(1)) && update.state.isEmpty

  private def lockedFields(entity: Entity): Map[String, String] =
    entity.ownership
      .map(owner =>
        owner.ownerField ->
          s"the owner field of entity '${entity.id}'; reassigning it is its own command"
      )
      .toMap ++
      entity.lifecycle.map(lifecycle =>
        lifecycle.field ->
          s"the lifecycle status of entity '${entity.id}'; a transition changes it"
      )
