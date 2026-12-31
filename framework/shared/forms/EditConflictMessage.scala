package marcel.forms

import marcel.core.{FieldDef, FrameworkErrors}
import marcel.i18n.{Arg, FrameworkCopy, Message}

import io.circe.Json
import java.time.{Instant, LocalDate}

/** What a field refused as an edit conflict tells the person. */
private[marcel] object EditConflictMessage:
  private val MaxTextLength = 80

  val changedElsewhere: Message = Message(FrameworkCopy.editConflictChanged)

  def isEditConflict(error: ValidationError): Boolean =
    error.code.value == FrameworkErrors.EditConflict

  /** Names `current`, or only says it changed where the field's type has no text of its own, such
    * as an enum, a reference or an interval.
    */
  def of(fieldDef: FieldDef, current: Json): Message =
    if current.isNull then Message(FrameworkCopy.editConflictEmptied)
    else
      argOf(fieldDef, current).fold(changedElsewhere)(value =>
        Message(FrameworkCopy.editConflictCurrentValue, "value" -> value)
      )

  private def argOf(fieldDef: FieldDef, current: Json): Option[Arg] = fieldDef match
    case FieldDef.Str(_, _) => current.asString.map(text => Arg.Text.checked(shortened(text)))
    case FieldDef.Num(_, _, _) =>
      current.asNumber.flatMap(_.toBigDecimal).map(Arg.Number(_))
    case FieldDef.Money(_, currency, _) =>
      current.asNumber.flatMap(_.toLong).map(Arg.Money(_, currency))
    case FieldDef.DateOnly(_, _) => current.as[LocalDate].toOption.map(Arg.Date(_))
    case FieldDef.DateTime(_, _) =>
      current.asNumber.flatMap(_.toLong).map(millis => Arg.Instant(Instant.ofEpochMilli(millis)))
    case _ => None

  private def shortened(text: String): String =
    if text.length <= MaxTextLength then text else s"${text.take(MaxTextLength).trim}…"
