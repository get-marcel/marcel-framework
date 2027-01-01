package marcel.handlers

import marcel.core.EventId
import marcel.entity.{ComparedArguments, Conflict, ConflictFacts}

import io.circe.Json

/** What the plain arguments of a command met in the rows it writes. */
private[marcel] final case class ArgumentConflicts(
    changes: List[ConflictFacts.Change],
    // Left alone by the person, with one newer value in every row they reach.
    outdated: List[ArgumentConflicts.Outdated],
    compared: Set[String],
    // Written to at least one row that held another value.
    stored: Set[String],
    wasRowRemoved: Boolean
):
  def newerValues: Map[String, Json] =
    outdated.map(argument => argument.field -> argument.current).toMap

  /** These conflicts, where each outdated argument is a change like any other. */
  def askingAboutOutdated: ArgumentConflicts =
    copy(
      changes = changes ++ outdated.map(argument =>
        ConflictFacts.Change(argument.field, Some(argument.sent), argument.current)
      ),
      outdated = Nil
    )

  def factsWith(
      patchChanges: List[ConflictFacts.Change],
      newer: Map[String, Json],
      at: EventId
  ): ConflictFacts =
    ConflictFacts(
      kind =
        if patchChanges.isEmpty && changes.isEmpty && wasRowRemoved then Conflict.Kind.Removed
        else if patchChanges.isEmpty && changes.forall(_.seen.isEmpty) then Conflict.Kind.Created
        else Conflict.Kind.Changed,
      changes = patchChanges ++ changes.distinctBy(_.field),
      compared = ComparedArguments(at, compared.toList.sorted, newer)
    )

private[marcel] object ArgumentConflicts:
  final case class Outdated(field: String, sent: Json, current: Json)
