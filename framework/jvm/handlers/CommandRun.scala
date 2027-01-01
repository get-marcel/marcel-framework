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

  /** How to run again when this run is refused. */
  def ifRefused: Option[CommandRunMode] = this match
    case WithNewer(_) => Some(AskingAboutNewer)
    case AsSent | AskingAboutNewer => None

/** A run that settles the command, unless the commit refuses it and `ifRefused` says otherwise. */
private[marcel] final case class CommandRun(
    outcome: Either[List[OperationError], List[EventDraft]],
    // Some when `outcome` stores a newer value than the form sent.
    compared: Option[ComparedArguments] = None,
    ifRefused: Option[CommandRunMode] = None
)
