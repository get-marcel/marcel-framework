package marcel.ui

import marcel.forms.{DraftKey, IntervalEndpoint}
import marcel.i18n.{FrameworkCopy, t}
import tyrian.{Attr, Html}
import tyrian.Html.*

/** A browser event at one end of an interval control. Apply it to the current form owner. */
final case class IntervalInputEvent[+E](endpoint: IntervalEndpoint, input: E)

/** Start and end local date-time controls for a `DateTimeInterval`, read in `AppTime.zone`.
  *
  * Every interval control is a fieldset whose legend is the required `label`, so it needs no
  * separate `Label`. `elemId` (default: the field name) is the fieldset id; the ends are
  * `<elemId>-start` and `<elemId>-end`, and pass the same `elemId` to `FormUi.fieldErrors`.
  *
  * Command forms render `FormUi.dateTimeInterval`, apply events with `setDateTimeIntervalInput` and
  * show the field's single error with `FormUi.fieldErrors`. Both ends empty is a missing value; one
  * empty end, an unreadable end, or an end not after the start is a field error.
  *
  * ```scala
  * FormUi.dateTimeInterval(
  *   model.form,
  *   _.period,
  *   label = t(Copy.period),
  *   onInput = Msg.PeriodChanged.apply
  * )
  * ```
  */
object DateTimeIntervalInput:
  type Event = IntervalInputEvent[DateTimeInput.Event]

/** Start and end day controls for a `DateInterval.Inclusive` or `DateInterval.Exclusive`.
  *
  * The field's type says which day the second control takes. For `Inclusive` the person enters the
  * last day, so a single day repeats the date; for `Exclusive` they enter the day the interval
  * ends, which must come after the start. Command forms render `FormUi.dateInterval`, apply events
  * with `setDateIntervalInput` and show the field's single error with `FormUi.fieldErrors`.
  *
  * ```scala
  * FormUi.dateInterval(
  *   model.form,
  *   _.days,
  *   label = t(Copy.days),
  *   onInput = Msg.DaysChanged.apply
  * )
  * ```
  */
object DateIntervalInput:
  type Event = IntervalInputEvent[DateInput.Event]

/** Start and end month controls for a `MonthInterval.Inclusive` or `MonthInterval.Exclusive`.
  *
  * The field's type says which month the second control takes: the last month for `Inclusive`, the
  * month the interval ends for `Exclusive`. Command forms render `FormUi.monthInterval`, apply
  * events with `setMonthIntervalInput` and show the field's single error with `FormUi.fieldErrors`.
  *
  * ```scala
  * FormUi.monthInterval(
  *   model.form,
  *   _.months,
  *   label = t(Copy.months),
  *   onInput = Msg.MonthsChanged.apply
  * )
  * ```
  */
object MonthIntervalInput:
  type Event = IntervalInputEvent[MonthInput.Event]

/** Start and end time controls for a `TimeOfDayInterval`.
  *
  * An end before the start ends the next day, and the control says so under the times; equal times
  * are a field error. Command forms render `FormUi.timeOfDayInterval`, apply events with
  * `setTimeOfDayIntervalInput` and show the field's single error with `FormUi.fieldErrors`.
  *
  * ```scala
  * FormUi.timeOfDayInterval(
  *   model.form,
  *   _.hours,
  *   label = t(Copy.hours),
  *   onInput = Msg.HoursChanged.apply
  * )
  * ```
  */
object TimeOfDayIntervalInput:
  type Event = IntervalInputEvent[TimeInput.Event]

private[ui] object IntervalInput:
  final case class EndpointControl[M](
      endpoint: IntervalEndpoint,
      key: DraftKey,
      elemId: String,
      ariaLabel: String,
      isDisabled: Boolean,
      attrs: List[Attr[M]]
  ):
    def event[E](input: E): IntervalInputEvent[E] = IntervalInputEvent(endpoint, input)

  def hintId(elemId: String): String = s"$elemId-hint"

  def render[M](
      elemId: String,
      label: String,
      cls: String,
      endpointBasis: String,
      keyOf: IntervalEndpoint => DraftKey,
      hint: Option[String],
      isDisabled: Boolean,
      attrs: List[Attr[M]]
  )(control: EndpointControl[M] => Html[M]): Html[M] =
    def endpointControl(endpoint: IntervalEndpoint, controlId: String, endpointLabel: String) =
      div(
        _class := s"min-w-0 grow $endpointBasis",
        attribute("data-slot", "interval-endpoint")
      )(
        control(
          EndpointControl(
            endpoint,
            keyOf(endpoint),
            controlId,
            endpointLabel,
            isDisabled,
            attrs
          )
        )
      )
    val hintLine = hint.map(text =>
      p(
        id := hintId(elemId),
        _class := "mt-2 text-body text-muted-foreground",
        attribute("data-slot", "interval-hint")
      )(Html.text(text))
    )
    fieldset(
      id := elemId,
      _class := ClassNames(s"min-w-0 $cls"),
      attribute("data-slot", "interval-input")
    )(
      (List(
        legend(
          _class := "mb-2 text-label",
          attribute("data-slot", "interval-label")
        )(Html.text(label)),
        div(_class := "flex flex-wrap items-center gap-2")(
          endpointControl(IntervalEndpoint.Start, s"$elemId-start", t(FrameworkCopy.intervalStart)),
          span(attribute("aria-hidden", "true"))(Html.text("–")),
          endpointControl(IntervalEndpoint.End, s"$elemId-end", t(FrameworkCopy.intervalEnd))
        )
      ) ++ hintLine)*
    )
