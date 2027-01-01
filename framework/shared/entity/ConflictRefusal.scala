package marcel.entity

import marcel.core.{CommandSpec, DefectCode, EventId, FrameworkErrors, OperationError}
import marcel.i18n.{FrameworkCopy, Message}

import scala.util.control.{ControlThrowable, NonFatal}

/** What a command answers to the conflicts a save met; `Nil` stores it. */
private[marcel] object ConflictRefusal:
  def ofPatches[A](
      spec: CommandSpec[?, ?, A, ?],
      patches: PatchConflicts,
      at: EventId
  ): List[OperationError] =
    if patches.isRowHidden && !alwaysOverwrites(spec) then
      List(OperationError.Permission(FrameworkErrors.Forbidden, Message(FrameworkCopy.forbidden)))
    else of(spec, patches, ConflictFacts(Conflict.Kind.Changed, patches.changes, Nil, Nil, at))

  /** `facts` holds the changes of `patches` too. */
  def of[A](
      spec: CommandSpec[?, ?, A, ?],
      patches: PatchConflicts,
      facts: ConflictFacts
  ): List[OperationError] =
    if facts.changes.isEmpty && facts.kind != Conflict.Kind.Removed then Nil
    else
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

  /** Whether the command overwrites whatever the conflict holds. */
  def alwaysOverwrites(spec: CommandSpec[?, ?, ?, ?]): Boolean =
    unconditional(spec).contains(ConflictDecision.Overwrite)

  /** Whether the command may refuse a save that has no [[Patch]]. */
  def canRefuse(spec: CommandSpec[?, ?, ?, ?]): Boolean =
    !unconditional(spec).exists(decision =>
      decision == ConflictDecision.Overwrite || decision == ConflictDecision.Undeclared
    )

  // None when the answer depends on the conflict.
  private def unconditional[A](spec: CommandSpec[?, ?, A, ?]): Option[ConflictDecision] =
    try Some(spec.whenDataChangedSinceSeen(Conflict[A](throw ConflictRead)))
    catch
      case ConflictRead => None
      case NonFatal(_) => None

  private object ConflictRead extends ControlThrowable
