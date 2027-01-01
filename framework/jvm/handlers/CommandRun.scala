package marcel.handlers

import marcel.core.{EventDraft, OperationError}

import io.circe.Json

/** What a run does with an argument left alone that has a newer value. */
private[marcel] enum OutdatedArguments:
  /** Nothing: the run answers [[CommandRun.Outdated]] when it meets one. */
  case Report

  /** The newer `values`. */
  case Replace(values: Map[String, Json])

  /** What the person sent, if the command decides to overwrite. */
  case Ask

private[marcel] enum CommandRun:
  case Ended(outcome: Either[List[OperationError], List[EventDraft]])

  /** The run wrote arguments that have newer `values`; its drafts are void. */
  case Outdated(values: Map[String, Json])

  def drafts: List[EventDraft] = this match
    case Ended(outcome) => outcome.getOrElse(Nil)
    case Outdated(_) => Nil
