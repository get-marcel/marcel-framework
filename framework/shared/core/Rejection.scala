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
final case class Rejection[A] private (
    error: OperationError,
    message: Message,
    private val chosenFields: List[String]
):
  private[marcel] def fields: List[String] =
    if chosenFields.nonEmpty then chosenFields else error.fieldName.toList

  def code: String = OperationError.code(error)

  private[marcel] def isCustomized: Boolean =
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

object Rejection:
  def of[A](error: OperationError): Rejection[A] =
    new Rejection(error, OperationError.message(error), Nil)

  private def withoutRepeatedChoices[A](shown: List[Rejection[A]]): List[Rejection[A]] =
    shown.zipWithIndex
      .distinctBy((rejection, index) =>
        if rejection.isCustomized then (rejection.message, rejection.fields) else index
      )
      .map(_._1)

  private[marcel] def shownBy[A](
      spec: CommandSpec[?, ?, A, ?],
      args: A,
      errors: List[OperationError],
      reportFailure: (String, Throwable) => Unit
  ): List[Rejection[A]] =
    errors
      .map { error =>
        val rejection = Rejection.of[A](error)
        if error.isDefect || FrameworkErrors.notRefusedByRule(rejection.code) then rejection
        else
          // A throw here must not hide the refusal nor leave the form waiting.
          AppCodeFailure.caught(spec.whenRejectedShows(args, rejection)) match
            case Right(shown) => shown
            case Left(failure) =>
              reportFailure(s"${spec.name.value}.whenRejectedShows", failure)
              rejection
      }
      .pipe(withoutRepeatedChoices)
