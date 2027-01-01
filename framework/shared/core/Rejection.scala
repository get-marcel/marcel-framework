package marcel.core

import marcel.forms.FormPath
import marcel.i18n.{CopyText, Message}
import marcel.macros.SelectedFields

import scala.annotation.publicInBinary
import scala.util.chaining.scalaUtilChainingOps

/** A refusal of the command `A` as the person reads it: a message and the fields it marks. It
  * starts as the refusal itself, and no change turns it into a success. The server's log keeps
  * [[error]].
  */
final class Rejection[A] private (
    val error: OperationError,
    val message: Message,
    chosenFields: List[String]
):
  /** The fields to mark: the command's choice, or else the one the refusal named. */
  private[marcel] def fields: List[String] =
    if chosenFields.nonEmpty then chosenFields else Rejection.namedBy(error).toList

  def code: String = OperationError.code(error)

  /** Whether the command chose a message or fields of its own. */
  private[marcel] def isChosen: Boolean =
    chosenFields.nonEmpty || message != OperationError.message(error)

  /** Marks these fields, in place of any the refusal named; a second call adds more. The message
    * shows once, under the first of them that the page shows, or among the form's general errors
    * when it shows none.
    *
    * {{{
    * rejection.at(_.amount, _.overrideReason)
    * rejection.at(_.isUrgent).at(FormPath.within[EditTaskCommand](_.task)(_.title))
    * }}}
    */
  inline def at(inline fields: (A => Any)*): Rejection[A] = marking(SelectedFields.of[A](fields*))

  def at(field: FormPath[A, Any], others: FormPath[A, Any]*): Rejection[A] =
    marking((field +: others).map(_.name).toList)

  def withMessage(message: CopyText[EmptyTuple]): Rejection[A] = withMessage(Message(message))

  def withMessage(message: Message): Rejection[A] = new Rejection(error, message, chosenFields)

  @publicInBinary private[marcel] def marking(names: List[String]): Rejection[A] =
    new Rejection(error, message, (chosenFields ++ names).distinct)

  override def equals(other: Any): Boolean = other match
    case that: Rejection[?] =>
      that.error == error && that.message == message && that.fields == fields
    case _ => false

  override def hashCode: Int = (error, message, fields).hashCode

  override def toString: String = s"Rejection($error, $message, $fields)"

object Rejection:
  def of[A](error: OperationError): Rejection[A] =
    new Rejection(error, OperationError.message(error), Nil)

  private def namedBy(error: OperationError): Option[String] = error match
    case OperationError.Field(name, _, _, _) => Some(name)
    case OperationError.Conflict(name, _, _, _) => name
    case _ => None

  // The framework or `whenDataChangedSinceSeen` chose how these show.
  private val decidedElsewhere =
    Set(
      FrameworkErrors.EditConflict,
      FrameworkErrors.OutdatedPage,
      FrameworkErrors.Offline,
      FrameworkErrors.ServerUnavailable
    )

  // Two refusals the command turned into the same one are said once.
  private def withoutRepeatedChoices[A](shown: List[Rejection[A]]): List[Rejection[A]] =
    shown.zipWithIndex
      .distinctBy((rejection, index) =>
        if rejection.isChosen then (rejection.code, rejection.message, rejection.fields) else index
      )
      .map(_._1)

  /** Each refusal of `args` as `spec` shows it. */
  private[marcel] def shownBy[A](
      spec: CommandSpec[?, ?, A, ?],
      args: A,
      errors: List[OperationError]
  ): List[Rejection[A]] =
    errors
      .map { error =>
        val rejection = Rejection.of[A](error)
        if error.isDefect || decidedElsewhere(rejection.code) then rejection
        else
          // A throw here must not hide the refusal nor leave the form waiting.
          AppCodeFailure.caught(spec.whenRejectedShows(args, rejection)) match
            case Right(shown) => shown
            case Left(failure) =>
              System.err.println(s"${spec.name.value}.whenRejectedShows threw: $failure")
              rejection
      }
      .pipe(withoutRepeatedChoices)
