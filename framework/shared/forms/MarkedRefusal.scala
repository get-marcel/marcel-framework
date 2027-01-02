package marcel.forms

import cats.data.NonEmptyList
import marcel.core.Rejection
import marcel.i18n.Message

// Every field holds the error; only speaker shows its message.
private[marcel] final case class MarkedRefusal(
    fields: NonEmptyList[String],
    code: ValidationCode[?],
    message: Message,
    speaker: String,
    isChosen: Boolean
):
  def errors: List[ValidationError.Field] = fields.toList.map(errorAt)

  def errorAt(field: String): ValidationError.Field = ValidationError.Field(field, code, message)

  def marks(field: String): Boolean = fields.exists(_ == field)

  def spokenOutside(unshown: Set[String]): Option[MarkedRefusal] =
    fields.find(field => !unshown(field)).map(field => copy(speaker = field))

private[marcel] object MarkedRefusal:
  def of(rejection: Rejection[?]): Option[MarkedRefusal] =
    NonEmptyList
      .fromList(rejection.fields)
      .map(fields =>
        MarkedRefusal(
          fields,
          ValidationCode.fromServer(rejection.code),
          rejection.message,
          speaker = fields.head,
          rejection.isChosen
        )
      )
