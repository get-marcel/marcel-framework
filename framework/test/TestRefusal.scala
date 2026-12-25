package marcel.test

import marcel.codec.MarcelCodec
import marcel.effects.TerminalFailure

enum TestRefusal derives MarcelCodec:
  case Refused(reason: String)

object TestRefusal:

  def describe(failure: TerminalFailure[TestRefusal]): String = failure match
    case TerminalFailure.Known(Refused(reason)) => reason
    case TerminalFailure.RetriesExhausted(lastDetail) => lastDetail
    case TerminalFailure.Unrunnable(detail) => detail
    case TerminalFailure.ConfirmedByOperator(explanation) => explanation
