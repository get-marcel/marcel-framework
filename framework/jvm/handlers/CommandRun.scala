package marcel.handlers

import marcel.core.{EventDraft, OperationError}
import marcel.entity.ComparedArguments

import io.circe.Json

/** Which value a run gives an argument that the person left at an older one. */
private[marcel] enum CommandRunMode:
  case AsSent
  case WithNewer(values: Map[String, Json])

  /** As sent, with each newer value a change the command decides on. */
  case AskingAboutNewer

  def newerValues: Map[String, Json] = this match
    case WithNewer(values) => values
    case AsSent | AskingAboutNewer => Map.empty

  /** How to run again after a run that met `conflicts`, if it has to. */
  def next(isRefused: Boolean, conflicts: ArgumentConflicts): Option[CommandRunMode] = this match
    case AsSent => Option.when(conflicts.outdated.nonEmpty)(WithNewer(conflicts.newerValues))
    case WithNewer(values) =>
      Option.when(isRefused || values.keySet.exists(conflicts.replaced))(AskingAboutNewer)
    case AskingAboutNewer => None

  /** What follows a run refused before the comparison or by the commit. */
  def refused(errors: List[OperationError]): Either[CommandRunMode, CommandRun] =
    next(isRefused = true, ArgumentConflicts.none).toLeft(CommandRun(Left(errors)))

/** A run that counts, unless the commit refuses the drafts of `outcome`. */
private[marcel] final case class CommandRun(
    outcome: Either[List[OperationError], List[EventDraft]],
    // Some when `outcome` stores a newer value than the form sent.
    compared: Option[ComparedArguments] = None,
    mode: CommandRunMode = CommandRunMode.AsSent
)
