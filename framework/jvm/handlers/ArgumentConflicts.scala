package marcel.handlers

import marcel.entity.{ComparedArguments, Conflict, ConflictFacts}

import io.circe.Json

/** What the plain arguments of a command met in the rows it writes. */
private[marcel] final case class ArgumentConflicts(
    changes: List[ConflictFacts.Change],
    outdated: List[ArgumentConflicts.Outdated],
    compared: Set[String],
    replaced: Set[String],
    wasRowRemoved: Boolean
):
  def newerValues: Map[String, Json] =
    outdated.map(argument => argument.field -> argument.current).toMap

  /** The same, with each outdated argument a change like any other. */
  def askingAboutOutdated: ArgumentConflicts =
    copy(
      changes = changes ++ outdated.map(argument =>
        ConflictFacts.Change(argument.field, Some(argument.sent), argument.current)
      ),
      outdated = Nil
    )

  /** What to ask the command, `None` when nothing is in conflict. */
  def factsWith(
      patchChanges: List[ConflictFacts.Change],
      compared: ComparedArguments
  ): Option[ConflictFacts] =
    val all = patchChanges ++ changes.distinctBy(_.field)
    val kind =
      if all.isEmpty then Option.when(wasRowRemoved)(Conflict.Kind.Removed)
      else if patchChanges.isEmpty && changes.forall(_.seen.isEmpty) then
        Some(Conflict.Kind.Created)
      else Some(Conflict.Kind.Changed)
    kind.map(ConflictFacts(_, all, compared))

private[marcel] object ArgumentConflicts:
  val none: ArgumentConflicts =
    ArgumentConflicts(Nil, Nil, Set.empty, Set.empty, wasRowRemoved = false)

  /** Left alone by the person, with one newer value in every row it reaches. */
  final case class Outdated(field: String, sent: Json, current: Json)
