package marcel.forms

import marcel.core.{AppTime, FieldDef, FrameworkErrors}
import marcel.i18n.{Arg, DateFormat, FrameworkCopy, Message, Messages}
import marcel.schema.{FormInputKind, LocalTimeWire, SchemaFormField}
import marcel.values.{
  DateInterval,
  DateTimeInterval,
  IntervalEnd,
  MonthInterval,
  TimeOfDayInterval,
  YearWeek
}

import io.circe.Json
import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import scala.concurrent.duration.DurationLong

private[marcel] object EditConflictMessage:
  private val MaxTextLength = 80

  val changedElsewhere: Message = Message(FrameworkCopy.editConflictChanged)

  def isEditConflict(error: ValidationError): Boolean =
    error.code.value == FrameworkErrors.EditConflict

  // `messages` renders what an `Arg` cannot carry, such as an enum's label.
  def of(field: SchemaFormField, current: Json, messages: Messages): Message =
    if current.isNull then Message(FrameworkCopy.editConflictEmptied)
    else
      shown(field, current, messages).fold(changedElsewhere)(value =>
        Message(FrameworkCopy.editConflictCurrentValue, "value" -> value)
      )

  // complexity-allow: keep one case per FieldDef variant.
  private def shown(field: SchemaFormField, current: Json, messages: Messages): Option[Arg] =
    val format = messages.format
    field.fieldDef match
      case FieldDef.Str(_, _) => shownText(field.inputKind, current, messages)
      case FieldDef.Num(_, _, _) => current.as[BigDecimal].toOption.map(Arg.Number(_))
      case FieldDef.Money(_, currency, _) =>
        current.as[Long].toOption.map(Arg.Money(_, currency))
      case FieldDef.DateOnly(_, _) => current.as[LocalDate].toOption.map(Arg.Date(_))
      case FieldDef.DateTime(_, _) =>
        current.as[Long].toOption.map(millis => Arg.Instant(Instant.ofEpochMilli(millis)))
      case FieldDef.Bool(_, _) =>
        current.asBoolean.map(isTrue =>
          rendered(
            messages(
              if isTrue then Message(FrameworkCopy.booleanYes) else Message(FrameworkCopy.booleanNo)
            )
          )
        )
      case FieldDef.Duration(_, _) =>
        current.as[Long].toOption.map(millis => rendered(format.duration(millis.millis)))
      case FieldDef.Enum(_, enumName, _, _) =>
        current.asString.map(name => rendered(messages.enumLabel(enumName, name)))
      case FieldDef.DateTimeInterval(_, _) =>
        current
          .as[DateTimeInterval]
          .toOption
          .map(interval => span(format.dateTime(interval.start), format.dateTime(interval.end)))
      case FieldDef.DateInterval(_, end, _) =>
        DateInterval.wire(end).parse(current.hcursor).toOption.map { interval =>
          val named = if end == IntervalEnd.Inclusive then interval.last else interval.end
          span(format.date(interval.start), format.date(named))
        }
      case FieldDef.MonthInterval(_, end, _) =>
        MonthInterval.wire(end).parse(current.hcursor).toOption.map { interval =>
          val named = if end == IntervalEnd.Inclusive then interval.last else interval.end
          span(format.monthYear(interval.start), format.monthYear(named))
        }
      case FieldDef.TimeOfDayInterval(_, _) =>
        current
          .as[TimeOfDayInterval]
          .toOption
          .map(interval =>
            span(timeText(interval.start, messages), timeText(interval.end, messages))
          )
      // Only the page can name another row or a value of the app's own.
      case FieldDef.Ref(_, _, _) | FieldDef.Json(_) | FieldDef.File(_) => None

  private def shownText(
      inputKind: FormInputKind,
      current: Json,
      messages: Messages
  ): Option[Arg] = inputKind match
    case FormInputKind.Month =>
      current.as[YearMonth].toOption.map(Arg.Month(_, DateFormat.MonthYear))
    case FormInputKind.Week =>
      current.as[YearWeek].toOption.map { value =>
        val week = rendered(value.week.toString)
        val year = rendered(value.weekBasedYear.toString)
        rendered(messages(Message(FrameworkCopy.weekOfYear, "week" -> week, "year" -> year)))
      }
    case FormInputKind.Time =>
      current.asString.flatMap(LocalTimeWire.parse).map(time => rendered(timeText(time, messages)))
    case _ => current.asString.map(text => rendered(shortened(text)))

  private def timeText(time: LocalTime, messages: Messages): String =
    messages.format.time(LocalDate.ofEpochDay(0).atTime(time).toInstant(AppTime.zone))

  private def span(start: String, end: String): Arg = rendered(s"$start – $end")

  private def rendered(text: String): Arg = Arg.Text.checked(text)

  private def shortened(text: String): String =
    if text.length <= MaxTextLength then text else s"${text.take(MaxTextLength).trim}…"
