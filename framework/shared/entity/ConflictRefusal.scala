package marcel.entity

import marcel.core.{
  AppCodeFailure,
  CommandSpec,
  DefectCode,
  EventId,
  FrameworkErrors,
  OperationError
}
import marcel.i18n.{FrameworkCopy, Message}

import scala.util.control.NoStackTrace

/** What a command answers to the conflicts a save met; `Nil` stores it. */
private[marcel] object ConflictRefusal:
  def ofPatches[A](
      spec: CommandSpec[?, ?, A, ?],
      patches: PatchConflicts,
      at: EventId
  ): List[OperationError] =
    ofHiddenRow(spec, patches) match
      case Some(refusal) => List(refusal)
      case None =>
        val facts = Option.when(patches.changes.nonEmpty)(
          ConflictFacts(
            Conflict.Kind.Changed,
            patches.changes,
            ComparedArguments(at, Nil, Map.empty)
          )
        )
        of(spec, patches, facts)

  def ofHiddenRow(
      spec: CommandSpec[?, ?, ?, ?],
      patches: PatchConflicts
  ): Option[OperationError] =
    Option.when(patches.isRowHidden && !alwaysOverwrites(spec))(
      OperationError.Permission(FrameworkErrors.Forbidden, Message(FrameworkCopy.forbidden))
    )

  /** `facts` holds the changes of `patches` too. */
  def of[A](
      spec: CommandSpec[?, ?, A, ?],
      patches: PatchConflicts,
      facts: Option[ConflictFacts]
  ): List[OperationError] =
    facts.fold(Nil) { facts =>
      spec.whenDataChangedSinceSeen(Conflict[A](facts)) match
        case ConflictDecision.Overwrite => Nil
        case ConflictDecision.Reject(message) =>
          if patches.unverifiable.nonEmpty then patches.unverifiable else facts.refusal(message)
        case ConflictDecision.Undeclared if patches.changes.isEmpty => Nil
        case ConflictDecision.Undeclared =>
          List(
            OperationError.defect(
              DefectCode.UndeclaredConflictDecision,
              "this command edits through a Patch and does not say what happens when someone else " +
                "changed the same field; add `override def whenDataChangedSinceSeen(conflict: " +
                "Conflict[Args]) = Reject(Copy.x)`, or answer `Overwrite`, in its spec"
            )
          )
    }

  /** Whether the command answers `Overwrite` without reading the conflict. */
  def alwaysOverwrites[A](spec: CommandSpec[?, ?, A, ?]): Boolean =
    AppCodeFailure
      .caught(spec.whenDataChangedSinceSeen(Conflict[A](throw UnreadableConflict)))
      .contains(ConflictDecision.Overwrite)

  private object UnreadableConflict extends IllegalStateException with NoStackTrace
