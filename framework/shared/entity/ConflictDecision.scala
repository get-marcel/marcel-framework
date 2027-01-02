package marcel.entity

import marcel.i18n.{CopyText, Message}

export ConflictDecision.{Overwrite, Reject}

/** What [[marcel.core.CommandSpec.whenDataChangedSinceSeen]] answers, for the whole command:
  *
  * {{{
  * override def whenDataChangedSinceSeen(conflict: Conflict[SetBudgetCommand]) =
  *   if conflict.changed(_.limit) then Reject(Copy.limitChanged) else Overwrite
  * }}}
  */
sealed trait ConflictDecision

object ConflictDecision:
  private[marcel] case object Undeclared extends ConflictDecision

  /** Store what the person changed over whatever is there; a field left alone keeps the newer
    * value.
    */
  case object Overwrite extends ConflictDecision

  /** Store nothing and tell the person `message`. The shell shows it, and the form marks each field
    * that changed with its current value, unless the field is a reference or JSON; there the page
    * reads `CommandFormHandle.conflict`. Saving again confirms what the person sent.
    */
  final case class Reject(message: Message) extends ConflictDecision

  object Reject:
    def apply(message: CopyText[EmptyTuple]): Reject = Reject(Message(message))
