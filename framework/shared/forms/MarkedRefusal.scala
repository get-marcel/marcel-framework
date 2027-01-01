package marcel.forms

import marcel.core.Rejection
import marcel.i18n.Message

/** One refusal on a form that marks `fields`. Each holds the error, and the page writes the message
  * once, under `speaker`.
  */
private[marcel] final case class MarkedRefusal(
    fields: List[String],
    code: ValidationCode[?],
    message: Message,
    speaker: String,
    isChosen: Boolean
):
  def errors: List[ValidationError.Field] = fields.map(errorAt)

  def errorAt(field: String): ValidationError.Field = ValidationError.Field(field, code, message)

  def isSilent(error: ValidationError): Boolean = error match
    case ValidationError.Field(field, _, _) => field != speaker && error == errorAt(field)
    case _ => false

  /** Moves the message to the first field the page shows; None when it shows none. */
  def spokenOutside(unshown: Set[String]): Option[MarkedRefusal] =
    fields.find(field => !unshown(field)).map(field => copy(speaker = field))

private[marcel] object MarkedRefusal:
  def of(rejection: Rejection[?]): Option[MarkedRefusal] =
    rejection.fields.headOption.map(
      MarkedRefusal(
        rejection.fields,
        ValidationCode.fromServer(rejection.code),
        rejection.message,
        _,
        rejection.isChosen
      )
    )
