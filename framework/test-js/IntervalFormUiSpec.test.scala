package marcel.test

import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{I18n, Messages}
import marcel.ui.{
  DateInput,
  DateIntervalInput,
  DateTimeInput,
  FormUi,
  IntervalInputEvent,
  MonthInput,
  MonthIntervalInput,
  TimeInput,
  TimeOfDayIntervalInput
}
import munit.FunSuite
import scala.scalajs.js
import tyrian.{Event as HtmlEvent, *}
import IntervalTestSupport.built

class IntervalFormUiSpec extends FunSuite:

  final case class Booking(
      period: DateTimeInterval,
      stay: Option[DateInterval.Inclusive],
      nights: Option[DateInterval.Exclusive],
      season: Option[MonthInterval.Inclusive],
      term: Option[MonthInterval.Exclusive],
      hours: Option[TimeOfDayInterval]
  ) derives MarcelCodec

  object SaveBooking extends CommandSpec[Any, Unit, Booking, Unit]:
    def access: AccessRule[Any, Unit, Booking, Unit] = AccessRule.public[Any, Booking]
    def validate(args: Booking, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Booking, db: TypedDb[Any]): List[EventDraft] = Nil

  private val period = built(
    DateTimeInterval.exclusive(
      Instant.parse("2026-06-18T17:00:00Z"),
      Instant.parse("2026-06-18T18:00:00Z")
    )
  )
  private val stayPath: FormPath[Booking, Option[DateInterval.Inclusive]] = FormPath("stay")
  private val nightsPath: FormPath[Booking, Option[DateInterval.Exclusive]] = FormPath("nights")
  private val seasonPath: FormPath[Booking, Option[MonthInterval.Inclusive]] = FormPath("season")
  private val termPath: FormPath[Booking, Option[MonthInterval.Exclusive]] = FormPath("term")
  private val hoursPath: FormPath[Booking, TimeOfDayInterval | Option[TimeOfDayInterval]] =
    FormPath("hours")

  override def beforeEach(context: BeforeEach): Unit =
    I18n.install(Messages.source)

  private def nativeEvent[M](html: Html[M], controlId: String, name: String, raw: String): M =
    def control(element: Elem[M]): Option[Tag[M]] =
      element match
        case tag: Tag[M] @unchecked =>
          if tag.attributes.contains(Attribute("id", controlId)) then Some(tag)
          else tag.children.iterator.flatMap(control).nextOption()
        case _ => None
    val handler = control(html).flatMap(_.attributes.collectFirst {
      case event: HtmlEvent[Tyrian.Event, M] @unchecked if event.name == name => event
    })
    val target = js.Dynamic.literal(value = raw, validity = js.Dynamic.literal(badInput = false))
    target.updateDynamic("type")("date")
    val event = js.Dynamic.literal(target = target).asInstanceOf[Tyrian.Event]
    handler.getOrElse(fail(s"$controlId must bind $name")).msg(event)

  private def stayControl(form: CommandFormHandle[?, ?, Booking]): Html[DateIntervalInput.Event] =
    FormUi.dateIntervalPath[DateIntervalInput.Event, Booking](
      form,
      stayPath,
      label = "Stay",
      onInput = identity
    )

  private def nightsControl(
      form: CommandFormHandle[?, ?, Booking]
  ): Html[DateIntervalInput.Event] =
    FormUi.dateIntervalPath[DateIntervalInput.Event, Booking](
      form,
      nightsPath,
      label = "Nights",
      onInput = identity
    )

  private def monthControl(
      form: CommandFormHandle[?, ?, Booking],
      path: FormPath[Booking, MonthInterval | Option[MonthInterval]]
  ): Html[MonthIntervalInput.Event] =
    FormUi.monthIntervalPath[MonthIntervalInput.Event, Booking](
      form,
      path,
      label = "Season",
      onInput = identity
    )

  private def hoursControl(
      form: CommandFormHandle[?, ?, Booking]
  ): Html[TimeOfDayIntervalInput.Event] =
    FormUi.timeOfDayIntervalPath[TimeOfDayIntervalInput.Event, Booking](
      form,
      hoursPath,
      label = "Opening hours",
      onInput = identity
    )

  private def time(
      form: CommandFormHandle[?, ?, Booking],
      endpoint: IntervalEndpoint,
      raw: String,
      hasBadInput: Boolean = false,
      controlKind: TimeControlKind = TimeControlKind.Native
  ): TimeOfDayIntervalInput.Event =
    val key = DraftKey.of("hours", endpoint, IntervalEnd.Exclusive)
    val revision = form.handle.inputRevisions.current(key.toString)
    IntervalInputEvent(
      endpoint,
      TimeInput.Event.Validated(
        TimeInput.Observation(raw, hasBadInput, controlKind, TimeRules(), revision)
      )
    )

  test("a date interval renders a fieldset named by its legend around start and end controls"):
    val stay =
      built(DateInterval.Inclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 3)))
    val html = stayControl(SaveBooking.form.setValue(_.stay, Some(stay))).render
    assert(html.contains("<fieldset id=\"stay\""), html)
    assert(html.matches("(?s).*<legend[^>]*>Stay</legend>.*"), html)
    assert(html.contains("id=\"stay-start\""), html)
    assert(html.contains("aria-label=\"Start\""), html)
    assert(html.contains("value=\"2026-11-01\""), html)
    assert(html.contains("id=\"stay-end\""), html)
    assert(html.contains("aria-label=\"End\""), html)
    assert(html.contains("value=\"2026-11-03\""), html)
    val nights =
      built(DateInterval.Exclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 4)))
    val exclusiveHtml = nightsControl(SaveBooking.form.setValue(_.nights, Some(nights))).render
    assert(exclusiveHtml.contains("value=\"2026-11-04\""), exclusiveHtml)
    assert(!exclusiveHtml.contains("value=\"2026-11-03\""), exclusiveHtml)

  test("each control reports its own endpoint and an inverted interval is one field error"):
    val initial = SaveBooking.form.setValue(_.period, period)
    val started = initial.setDateIntervalInput(
      stayPath,
      nativeEvent(stayControl(initial), "stay-start", "input", "2026-11-03")
    )
    assertEquals(started.errorsOf(stayPath), Nil)
    val ended = started.setDateIntervalInput(
      stayPath,
      nativeEvent(stayControl(started), "stay-end", "blur", "2026-11-01")
    )
    assertEquals(
      ended.errorsOf(stayPath).map(_.code.value),
      List("DATE_INTERVAL_LAST_BEFORE_FIRST")
    )
    val html = stayControl(ended).render
    assertEquals(html.split("aria-invalid=\"true\"", -1).length - 1, 2)
    assert(html.contains("aria-describedby=\"stay-error\""), html)
    val errors = FormUi
      .fieldErrorsPath[DateIntervalInput.Event, Booking, Option[DateInterval.Inclusive]](
        ended,
        stayPath
      )
      .render
    assertEquals(errors.split("The last day must be on or after the first day", -1).length - 1, 1)
    assertEquals(ended.submit._2, PageEffect.None)

    val corrected = ended.setDateIntervalInput(
      stayPath,
      IntervalInputEvent(
        IntervalEndpoint.End,
        DateInput.Event.Edited(DateDraft.fromRaw("2026-11-03"))
      )
    )
    assertEquals(corrected.errorsOf(stayPath), Nil)
    corrected.submit._2 match
      case PageEffect.Command(_, args: Booking, _) =>
        assertEquals(
          args.stay,
          Some(
            built(DateInterval.Inclusive.of(LocalDate.of(2026, 11, 3), LocalDate.of(2026, 11, 3)))
          )
        )
      case other => fail(s"expected the booking command, got $other")

  test("an exclusive end control takes the day the interval ends"):
    val initial = SaveBooking.form
      .setValue(_.period, period)
      .setValue(
        _.nights,
        Some(built(DateInterval.Exclusive.of(LocalDate.of(2026, 10, 1), LocalDate.of(2026, 10, 3))))
      )
    def enter(form: CommandFormHandle[?, ?, Booking], controlId: String, raw: String) =
      form.setDateIntervalInput(
        nightsPath,
        nativeEvent(nightsControl(form), controlId, "blur", raw)
      )
    val started = enter(initial, "nights-start", "2026-11-01")
    val empty = enter(started, "nights-end", "2026-11-01")
    assertEquals(
      empty.errorsOf(nightsPath).map(_.code.value),
      List("INTERVAL_END_NOT_AFTER_START")
    )
    val emptyErrors = FormUi
      .fieldErrorsPath[DateIntervalInput.Event, Booking, Option[DateInterval.Exclusive]](
        empty,
        nightsPath
      )
      .render
    assert(emptyErrors.contains("The end must be after the start"), emptyErrors)
    val ended = enter(empty, "nights-end", "2026-11-04")
    assertEquals(ended.errorsOf(nightsPath), Nil)
    assert(nightsControl(ended).render.contains("value=\"2026-11-04\""))
    ended.submit._2 match
      case PageEffect.Command(_, args: Booking, _) =>
        assertEquals(
          args.nights,
          Some(
            built(DateInterval.Exclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 4)))
          )
        )
      case other => fail(s"expected the booking command, got $other")

  test("a start-only edit of a prefilled interval reports the error of the field's end"):
    val prefilled =
      SaveBooking.form
        .setValue(_.period, period)
        .setValue(
          _.stay,
          Some(
            built(DateInterval.Inclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 3)))
          )
        )
        .setValue(
          _.nights,
          Some(
            built(DateInterval.Exclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 4)))
          )
        )
        .setValue(
          _.season,
          Some(built(MonthInterval.Inclusive.of(YearMonth.of(2026, 1), YearMonth.of(2026, 3))))
        )
        .setValue(
          _.term,
          Some(built(MonthInterval.Exclusive.of(YearMonth.of(2026, 1), YearMonth.of(2026, 4))))
        )
    val days = List(stayPath -> "stay-start", nightsPath -> "nights-start")
      .foldLeft(prefilled) { case (form, (path, controlId)) =>
        val control = FormUi.dateIntervalPath[DateIntervalInput.Event, Booking](
          form,
          path,
          label = "Days",
          onInput = identity
        )
        form.setDateIntervalInput(path, nativeEvent(control, controlId, "blur", "2026-11-04"))
      }
    val moved = List(seasonPath -> "season-start", termPath -> "term-start")
      .foldLeft(days) { case (form, (path, controlId)) =>
        form.setMonthIntervalInput(
          path,
          nativeEvent(monthControl(form, path), controlId, "blur", "2026-04")
        )
      }
    assertEquals(
      List(stayPath.name, nightsPath.name, seasonPath.name, termPath.name)
        .map(moved.errorsOf(_).map(_.code.value)),
      List(
        List("DATE_INTERVAL_LAST_BEFORE_FIRST"),
        List("INTERVAL_END_NOT_AFTER_START"),
        List("MONTH_INTERVAL_LAST_BEFORE_FIRST"),
        List("INTERVAL_END_NOT_AFTER_START")
      )
    )
    assertEquals(
      List("stay.last", "nights.end", "season.last", "term.end").map(moved.handle.edits.get),
      List(Some("2026-11-03"), Some("2026-11-04"), Some("2026-03"), Some("2026-04"))
    )

  test("leaving the start of a cleared interval for its empty end is quiet until submit"):
    val cleared = SaveBooking.form.setValue(_.period, period).setValue(_.stay, None)
    val left = cleared.setDateIntervalInput(
      stayPath,
      nativeEvent(stayControl(cleared), "stay-start", "blur", "2026-11-01")
    )
    assertEquals(left.errorsOf(stayPath), Nil)
    assertEquals(left.submit._1.errorsOf(stayPath).map(_.code.value), List("INVALID_INTERVAL"))

  test("leaving the first endpoint for an untouched end is quiet until submit"):
    val initial = SaveBooking.form.setValue(_.period, period)
    val started = initial.setDateIntervalInput(
      stayPath,
      nativeEvent(stayControl(initial), "stay-start", "input", "2026-11-01")
    )
    val left = started.setDateIntervalInput(
      stayPath,
      nativeEvent(stayControl(started), "stay-start", "blur", "2026-11-01")
    )
    assertEquals(left.errorsOf(stayPath), Nil)
    assert(!stayControl(left).render.contains("aria-invalid=\"true\""))
    val (submitted, effect) = left.submit
    assertEquals(effect, PageEffect.None)
    assertEquals(submitted.errorsOf(stayPath).map(_.code.value), List("INVALID_INTERVAL"))
    val blurredAgain = submitted.setDateIntervalInput(
      stayPath,
      nativeEvent(stayControl(submitted), "stay-start", "blur", "2026-11-01")
    )
    assertEquals(blurredAgain.errorsOf(stayPath).map(_.code.value), List("INVALID_INTERVAL"))
    val ended = blurredAgain.setDateIntervalInput(
      stayPath,
      nativeEvent(stayControl(blurredAgain), "stay-end", "input", "2026-11-03")
    )
    val cleared = ended.setDateIntervalInput(
      stayPath,
      nativeEvent(stayControl(ended), "stay-end", "input", "")
    )
    val touchedBoth = cleared.setDateIntervalInput(
      stayPath,
      nativeEvent(stayControl(cleared), "stay-end", "blur", "")
    )
    assertEquals(touchedBoth.errorsOf(stayPath).map(_.code.value), List("INVALID_INTERVAL"))

  test("leaving an end that was never typed in checks the pair"):
    val initial = SaveBooking.form.setValue(_.period, period)
    val started = initial.setDateIntervalInput(
      stayPath,
      nativeEvent(stayControl(initial), "stay-start", "blur", "2026-11-01")
    )
    assertEquals(started.errorsOf(stayPath), Nil)
    val left = started.setDateIntervalInput(
      stayPath,
      nativeEvent(stayControl(started), "stay-end", "blur", "")
    )
    assertEquals(left.errorsOf(stayPath).map(_.code.value), List("INVALID_INTERVAL"))

    def leave(form: CommandFormHandle[?, ?, Booking], endpoint: IntervalEndpoint) =
      form.setDateTimeIntervalInput(
        _.period,
        IntervalInputEvent(
          endpoint,
          DateTimeInput.Event.Validated(DateTimeDraft.fromRaw(""))
        )
      )
    val startLeft = leave(SaveBooking.form, IntervalEndpoint.Start)
    assertEquals(startLeft.errorsOf(_.period), Nil)
    val bothLeft = leave(startLeft, IntervalEndpoint.End)
    assertEquals(bothLeft.errorsOf(_.period).map(_.code.value), List("REQUIRED_FIELD_MISSING"))

  test("unreadable typed text at one end is reported on leaving it"):
    val initial = SaveBooking.form.setValue(_.period, period)
    val typed = initial.setTimeOfDayIntervalInput(
      hoursPath,
      time(initial, IntervalEndpoint.Start, "9:", controlKind = TimeControlKind.Text)
    )
    assertEquals(typed.errorsOf(hoursPath).map(_.code.value), List("INVALID_TIME"))
    assertEquals(typed.submit._1.errorsOf(hoursPath).map(_.code.value), List("INVALID_TIME"))
    val month = initial.setMonthIntervalInput(
      _.season,
      IntervalInputEvent(
        IntervalEndpoint.End,
        MonthInput.Event.Validated(MonthDraft.fromRaw("2026-1x"))
      )
    )
    assertEquals(month.errorsOf(_.season).map(_.code.value), List("INVALID_MONTH"))

  test("each end sits in its own endpoint box"):
    val html = stayControl(SaveBooking.form).render
    val boxed = html
      .split("data-slot=\"interval-endpoint\">", -1)
      .toList
      .tail
      .map(rest => rest.take(rest.indexOf("</div>")))
    assertEquals(boxed.map(_.contains("id=\"stay-start\"")), List(true, false), html)
    assertEquals(boxed.map(_.contains("id=\"stay-end\"")), List(false, true), html)

  test("date-time endpoints submit app-zone instants"):
    val form = SaveBooking.form
      .setDateTimeIntervalInput(
        _.period,
        IntervalInputEvent(
          IntervalEndpoint.Start,
          DateTimeInput.Event.Edited(DateTimeDraft.fromRaw("2026-06-18T14:00"))
        )
      )
      .setDateTimeIntervalInput(
        _.period,
        IntervalInputEvent(
          IntervalEndpoint.End,
          DateTimeInput.Event.Edited(DateTimeDraft.fromRaw("2026-06-18T15:00"))
        )
      )
    form.submit._2 match
      case PageEffect.Command(_, args: Booking, _) => assertEquals(args.period, period)
      case other => fail(s"expected the booking command, got $other")

  test("native bad input in one month endpoint is one invalid-month error after Enter"):
    val partial = SaveBooking.form
      .setValue(_.period, period)
      .setMonthIntervalInput(
        _.season,
        IntervalInputEvent(
          IntervalEndpoint.Start,
          MonthInput.Event.Edited(MonthDraft.fromNative("", hasBadInput = true))
        )
      )
    assertEquals(partial.errorsOf(_.season), Nil)
    val committed = partial.setMonthIntervalInput(
      _.season,
      IntervalInputEvent(
        IntervalEndpoint.Start,
        MonthInput.Event.Validated(MonthDraft.fromNative("", hasBadInput = true))
      )
    )
    assertEquals(committed.errorsOf(_.season).map(_.code.value), List("INVALID_MONTH"))
    assertEquals(committed.submit._2, PageEffect.None)
    val month = YearMonth.of(2026, 1)
    assertEquals(
      committed
        .setValue(_.season, Some(built(MonthInterval.Inclusive.of(month, month))))
        .parse
        .map(_.season.map(_.last)),
      Right(Some(month))
    )

  test("opening hours that end before the start show the next-day hint"):
    val initial = SaveBooking.form.setValue(_.period, period)
    val started =
      initial.setTimeOfDayIntervalInput(hoursPath, time(initial, IntervalEndpoint.Start, "22:00"))
    val overnight =
      started.setTimeOfDayIntervalInput(hoursPath, time(started, IntervalEndpoint.End, "02:00"))
    assertEquals(overnight.errorsOf(hoursPath), Nil)
    val overnightHtml = hoursControl(overnight).render
    assert(overnightHtml.contains("Ends the next day"), overnightHtml)
    assert(overnightHtml.contains("id=\"hours-hint\""), overnightHtml)
    assertEquals(overnightHtml.split("aria-describedby=\"hours-hint\"", -1).length - 1, 2)
    assertEquals(
      overnight.parse.map(_.hours.map(_.crossesMidnight)),
      Right(Some(true))
    )

    val daytime =
      overnight.setTimeOfDayIntervalInput(hoursPath, time(overnight, IntervalEndpoint.End, "23:00"))
    assert(!hoursControl(daytime).render.contains("Ends the next day"))

    val empty =
      overnight.setTimeOfDayIntervalInput(hoursPath, time(overnight, IntervalEndpoint.End, "22:00"))
    assertEquals(empty.errorsOf(hoursPath).map(_.code.value), List("TIME_OF_DAY_INTERVAL_EMPTY"))
    assert(!hoursControl(empty).render.contains("Ends the next day"))
    assertEquals(
      overnight.parse.map(_.hours),
      Right(Some(built(TimeOfDayInterval.exclusive(LocalTime.of(22, 0), LocalTime.of(2, 0)))))
    )

  test("native bad input at either end is one unreadable-point error per interval kind"):
    val initial = SaveBooking.form.setValue(_.period, period)
    val unreadablePeriod = initial.setDateTimeIntervalInput(
      _.period,
      IntervalInputEvent(
        IntervalEndpoint.End,
        DateTimeInput.Event.Validated(DateTimeDraft.NativeBadInput)
      )
    )
    assertEquals(unreadablePeriod.errorsOf(_.period).map(_.code.value), List("INVALID_DATE_TIME"))
    val unreadableStay = initial.setDateIntervalInput(
      stayPath,
      IntervalInputEvent(
        IntervalEndpoint.Start,
        DateInput.Event.Validated(DateDraft.NativeBadInput)
      )
    )
    assertEquals(unreadableStay.errorsOf(stayPath).map(_.code.value), List("INVALID_DATE"))
    assertEquals(unreadableStay.validate.handle.errors.keySet, Set("stay"))
    val unreadableHours = initial.setTimeOfDayIntervalInput(
      hoursPath,
      time(initial, IntervalEndpoint.Start, "", hasBadInput = true)
    )
    assertEquals(unreadableHours.errorsOf(hoursPath).map(_.code.value), List("INVALID_TIME"))
    assertEquals(unreadableHours.submit._2, PageEffect.None)

  test("an unchanged interval blur keeps record feedback while a sibling is invalid"):
    val recordError = ValidationError.Field("stay", ValidationCode.InvalidInterval)
    val stay =
      built(DateInterval.Inclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 3)))
    given MarcelValidator[Booking] with
      def validate(value: Booking): List[ValidationError] =
        if value.stay.contains(stay) then List(recordError) else Nil
    val rejected =
      SaveBooking.form.setValue(_.period, period).setValue(_.stay, Some(stay)).submit._1
    assertEquals(rejected.errorsOf(stayPath), List(recordError))
    val missing = rejected.setDraft("period.start", "")
    val blurred = missing.setDateIntervalInput(
      stayPath,
      IntervalInputEvent(
        IntervalEndpoint.End,
        DateInput.Event.Validated(DateDraft.fromRaw("2026-11-03"))
      )
    )
    assertEquals(blurred.errorsOf(stayPath), List(recordError))
    val changed = blurred.setDateIntervalInput(
      stayPath,
      IntervalInputEvent(
        IntervalEndpoint.End,
        DateInput.Event.Edited(DateDraft.fromRaw("2026-11-04"))
      )
    )
    assertEquals(changed.errorsOf(stayPath), Nil)

  test("a rejected clear-on-confirm submit restores interval drafts as touched fields"):
    val stay =
      built(DateInterval.Inclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 3)))
    val (submitted, effect) =
      SaveBooking.form.clearOnConfirm.setValue(_.period, period).setValue(_.stay, Some(stay)).submit
    val rejected = effect match
      case PageEffect.Command(_, _, Some(reqId)) => submitted.reject(reqId, Nil)
      case other => fail(s"expected the booking command, got $other")
    assertEquals(rejected.parse.map(_.stay), Right(Some(stay)))
