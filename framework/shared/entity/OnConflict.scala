package marcel.entity

import marcel.i18n.{CopyText, Message}

/** What a command does when a field its [[Patch]] changes no longer holds the value the person saw
  * while editing it. A command with a `Patch` argument declares one, or it does not compile:
  *
  * {{{
  * override def onConflict = OnConflict.Reject(Copy.budgetChanged)
  * override def onConflict = OnConflict.LastWins
  * }}}
  *
  * A field stored with the very value the patch sets is never a conflict.
  */
sealed trait OnConflict

object OnConflict:
  /** Store the patch over whatever is there. */
  case object LastWins extends OnConflict

  /** Store nothing and tell the person `message`. The shell shows it, and the form marks each field
    * that changed with its current value; saving again confirms the edit. The patch must know what
    * the person saw: a `CommandFormHandle` records it, and elsewhere [[Patch.fromRow]] does.
    */
  final case class Reject(message: Message) extends OnConflict

  object Reject:
    def apply(message: CopyText[EmptyTuple]): Reject = Reject(Message(message))
