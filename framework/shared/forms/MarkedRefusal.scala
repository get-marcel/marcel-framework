package marcel.forms

import cats.data.NonEmptyList
import marcel.core.Rejection
import marcel.i18n.Message

private[marcel] enum MessagePlace:
  // The first of them that can show the message speaks.
  case Fields(shown: NonEmptyList[String])
  case FormFoot

// At its fields, each holds the error and only the speaker shows it.
private[marcel] final case class MarkedRefusal(
    fields: NonEmptyList[String],
    code: ValidationCode[?],
    message: Message,
    place: MessagePlace,
    isCustomized: Boolean
):
  def errors: List[ValidationError.Field] = place match
    case MessagePlace.Fields(_) => fields.toList.map(errorAt)
    case MessagePlace.FormFoot => Nil

  def formError: Option[ValidationError.Form] = place match
    case MessagePlace.Fields(_) => None
    case MessagePlace.FormFoot => Some(ValidationError.Form(code, message))

  def errorAt(field: String): ValidationError.Field = ValidationError.Field(field, code, message)

  def isMarking(field: String): Boolean = fields.exists(_ == field)

  def speaker(canShow: String => Boolean): Option[String] = place match
    case MessagePlace.Fields(shown) => shown.find(canShow)
    case MessagePlace.FormFoot => None

  def placedOutside(hiddenFields: Set[String]): MarkedRefusal =
    NonEmptyList.fromList(fields.filterNot(hiddenFields)) match
      case Some(shown) => copy(place = MessagePlace.Fields(shown))
      case None if isCustomized => copy(place = MessagePlace.FormFoot)
      // It may name a technical field, so the shell gives a notice instead.
      case None => this

private[marcel] object MarkedRefusal:
  def of(rejection: Rejection[?]): Option[MarkedRefusal] =
    NonEmptyList
      .fromList(rejection.fields)
      .map(fields =>
        MarkedRefusal(
          fields,
          ValidationCode.fromServer(rejection.code),
          rejection.message,
          MessagePlace.Fields(fields),
          rejection.isCustomized
        )
      )
