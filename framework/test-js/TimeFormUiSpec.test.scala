package marcel.test

import java.time.{Duration, LocalTime}
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.schema.*
import marcel.sync.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages}
import marcel.ui.{FormUi, TimeInput}
import munit.FunSuite
import scala.compiletime.testing.typeChecks
import scala.scalajs.js
import snabbdom.{AttrValue, VNode}
import tyrian.runtime.Rendering
import tyrian.{Event as HtmlEvent, *}
import marcel.i18n.TestMessages

class TimeFormUiSpec extends FunSuite:
  private def observation(
      raw: String,
      hasBadInput: Boolean = false,
      controlKind: TimeControlKind = TimeControlKind.Native,
      renderedRules: TimeRules = TimeRules(),
      renderedRevision: InputRevision = InputRevision()
  ): TimeInput.Observation =
    TimeInput.Observation(raw, hasBadInput, controlKind, renderedRules, renderedRevision)

  final case class Times(requiredTime: LocalTime, optionalTime: Option[LocalTime])
      derives MarcelCodec

  object SaveTimes extends CommandSpec[Any, Unit, Times, Unit]:
    def access: AccessRule[Any, Unit, Times, Unit] = AccessRule.public[Any, Times]
    def validate(args: Times, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Times, db: TypedDb[Any]): List[EventDraft] = Nil

  override def beforeEach(context: BeforeEach): Unit =
    I18n.install(Messages.source)

  test("TimeInput parser distinguishes empty, invalid, and exact valid time"):
    assertEquals(TimeInput.parse(""), Right(None))
    assertEquals(TimeInput.parse("24:00"), Left(TimeDraftError.Invalid))
    assertEquals(TimeInput.parse("09:"), Left(TimeDraftError.Invalid))
    assertEquals(
      TimeInput.parse("09:30:45.123456789"),
      Right(Some(LocalTime.of(9, 30, 45, 123456789)))
    )

  test("standalone events apply to current state within one render"):
    val entered = TimeInput.State
      .initial()
      .updated(
        TimeInput.Event.Edited(observation("23:30"))
      )
    assertEquals(entered.updated(TimeInput.Event.Ignored), entered)
    assertEquals(entered.draft.raw, "23:30")
    val invalid = TimeInput.State
      .initial()
      .updated(
        TimeInput.Event.Validated(observation(""))
      )
    assert(invalid.updated(TimeInput.Event.Focused(observation(""))).shouldValidate)

  test("native clear changes bad input only after a user edit"):
    val partial = TimeInput.State
      .initial()
      .updated(
        TimeInput.Event.Edited(observation("", hasBadInput = true))
      )
    val invalid = partial.updated(TimeInput.Event.Validated(observation("", hasBadInput = true)))
    val remounted = invalid
      .updated(TimeInput.Event.Focused(observation("")))
      .updated(TimeInput.Event.Validated(observation("")))
    assertEquals(remounted.draft.parse(), Left(TimeDraftError.Invalid))
    val cleared = remounted.updated(TimeInput.Event.Edited(observation("")))
    assertEquals(cleared.draft.parse(), Right(None))
    assert(!cleared.shouldValidate)

  test("focus and validation keep a newer programmatic value"):
    val current = TimeInput.State.initial(TimeDraft.fromValue(Some(LocalTime.of(23, 30))))
    val focused = current.updated(TimeInput.Event.Focused(observation("")))
    val validated = focused.updated(TimeInput.Event.Validated(observation("")))
    assertEquals(validated.draft.raw, "23:30")
    assert(validated.shouldValidate)

  test("native TimeInput retains public input attributes"):
    val output = TimeInput[String](
      TimeInput.State.initial(),
      _.toString,
      elemId = "starts-at",
      name = "startsAt",
      ariaLabel = "Start time",
      isRequired = true,
      isDisabled = true
    ).render
    for attribute <- List(
        "id=\"starts-at\"",
        "name=\"startsAt\"",
        "aria-label=\"Start time\"",
        "required",
        "disabled",
        "data-slot=\"time-input\""
      )
    do assert(output.contains(attribute), output)

  test("standalone native bad input stays quiet while editing and announces pt-BR on blur"):
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map("Enter a valid time" -> CatalogEntry.Text("Informe um horário válido")),
          Map.empty
        )
      )
    )
    val editing = TimeInput[String](
      TimeInput.State.initial(TimeDraft.NativeBadInput(TimeRules())),
      _.toString,
      elemId = "starts-at"
    ).render
    val validated = TimeInput[String](
      TimeInput.State.initial(TimeDraft.NativeBadInput(TimeRules())).validate,
      _.toString,
      elemId = "starts-at"
    ).render
    assert(!editing.contains("value="), editing)
    assert(!editing.contains("aria-invalid=\"true\""), editing)
    assert(validated.contains("aria-invalid=\"true\""), validated)
    assert(validated.contains("aria-describedby=\"starts-at-error\""), validated)
    assert(validated.contains("role=\"alert\""), validated)
    assert(validated.contains("Informe um horário válido"), validated)

  test("standalone empty and current time rules render specific errors"):
    val empty = TimeInput[String](
      TimeInput.State.initial().validate,
      _.toString,
      elemId = "starts-at",
      isRequired = true
    ).render
    val optional = TimeInput[String](
      TimeInput.State.initial().validate,
      _.toString,
      elemId = "starts-at"
    ).render
    val outside = TimeInput[String](
      TimeInput.State.initial(TimeDraft.fromValue(Some(LocalTime.of(12, 0)))).validate,
      _.toString,
      elemId = "starts-at",
      rules = TimeRules(min = Some(LocalTime.of(23, 0)), max = Some(LocalTime.of(1, 0)))
    ).render
    assert(empty.contains("This field is required"), empty)
    assert(!optional.contains("aria-invalid=\"true\""), optional)
    assert(outside.contains("Enter a time from 23:00 through 01:00"), outside)

  test("typed Form UI retains native bad input and links the optional field error"):
    val form = SaveTimes.form
      .setValue(_.requiredTime, LocalTime.of(23, 30))
      .setTimeInput(_.optionalTime, TimeInput.Event.Edited(observation("", hasBadInput = true)))
    assertEquals(form.errorsOf(_.optionalTime), Nil)
    val (submitted, effect) = form.submit
    val input = FormUi.time[String, Times](submitted, _.optionalTime, onInput = _.toString).render
    val errors =
      FormUi.fieldErrors[String, Times, Option[LocalTime]](submitted, _.optionalTime).render
    assertEquals(effect, PageEffect.None)
    assertEquals(submitted.errorsOf(_.optionalTime).map(_.code.value), List("INVALID_TIME"))
    assert(input.contains("aria-invalid=\"true\""), input)
    assert(input.contains("aria-describedby=\"optionalTime-error\""), input)
    assert(!input.contains("value="), input)
    assert(errors.contains("role=\"alert\""), errors)
    assert(errors.contains("Enter a valid time"), errors)

  test("Form owner accepts a native clear without an input event"):
    val partial = SaveTimes.form
      .setValue(_.requiredTime, LocalTime.of(23, 30))
      .setTimeInput(_.optionalTime, TimeInput.Event.Edited(observation("", hasBadInput = true)))
    val invalid = partial.setTimeInput(
      _.optionalTime,
      TimeInput.Event.Validated(observation("", hasBadInput = true))
    )
    val retained = invalid.setTimeInput(_.optionalTime, TimeInput.Event.Validated(observation("")))
    assertEquals(retained.errorsOf(_.optionalTime).map(_.code.value), List("INVALID_TIME"))
    val cleared = retained.setTimeInput(_.optionalTime, TimeInput.Event.Edited(observation("")))
    assertEquals(cleared.errorsOf(_.optionalTime), Nil)
    cleared.submit._2 match
      case PageEffect.Command(_, args: Times, _) =>
        assertEquals(args, Times(LocalTime.of(23, 30), None))
      case other => fail(s"expected command after clear, got $other")

  test("time blur validates only its field and correction emits an exact typed command"):
    val (requiredError, _) = SaveTimes.form.submit
    val invalid = requiredError.setTimeInput(
      _.optionalTime,
      TimeInput.Event.Validated(observation("24:00", controlKind = TimeControlKind.Text))
    )
    assertEquals(invalid.errorsOf(_.requiredTime).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
    assertEquals(invalid.errorsOf(_.optionalTime).map(_.code.value), List("INVALID_TIME"))
    val corrected = invalid
      .setValue(_.requiredTime, LocalTime.of(23, 30))
      .setTimeInput(
        _.optionalTime,
        TimeInput.Event.Edited(observation("23:30:45.125", controlKind = TimeControlKind.Text))
      )
      .withTimeRules(_.optionalTime, TimeRules(step = TimeStep.Any))
    assertEquals(corrected.errorsOf(_.optionalTime), Nil)
    corrected.submit._2 match
      case PageEffect.Command(_, args: Times, _) =>
        assertEquals(args, Times(LocalTime.of(23, 30), Some(LocalTime.of(23, 30, 45, 125000000))))
      case other => fail(s"expected command, got $other")

  test("default Any keeps a nanosecond prefill visible and configured minute rejects it"):
    val precise = LocalTime.of(23, 30, 45, 123456789)
    val default = SaveTimes.form.setValue(_.requiredTime, precise)
    assertEquals(default.submit._1.errorsOf(_.requiredTime), Nil)
    val minute = default.withTimeRules(_.requiredTime, TimeRules(step = TimeStep.Minute))
    assertEquals(
      minute.submit._1.errorsOf(_.requiredTime).map(_.code.value),
      List("TIME_STEP_MISMATCH")
    )
    val output = FormUi.time[String, Times](default, _.requiredTime, onInput = _.toString).render
    assert(output.contains("type=\"text\""), output)
    assert(output.contains("value=\"23:30:45.123456789\""), output)
    assert(output.contains("step=\"any\""), output)
    default.submit._2 match
      case PageEffect.Command(_, args: Times, _) => assertEquals(args.requiredTime, precise)
      case other => fail(s"expected command, got $other")

  test("time renderer uses typed bounds and exact fractional step"):
    val rules = TimeRules(
      min = Some(LocalTime.of(23, 0)),
      max = Some(LocalTime.of(1, 0)),
      step = TimeStep.every(Duration.ofMillis(125))
    )
    val form = SaveTimes.form.withTimeRules(_.requiredTime, rules)
    val output = FormUi.time[String, Times](form, _.requiredTime, onInput = _.toString).render
    assert(output.contains("type=\"time\""), output)
    assert(output.contains("min=\"23:00\""), output)
    assert(output.contains("max=\"01:00\""), output)
    assert(output.contains("step=\"0.125\""), output)
    val blocked = form.setValue(_.requiredTime, LocalTime.of(12, 0)).submit._1
    assertEquals(
      blocked.errorsOf(_.requiredTime).map(_.code.value),
      List("TIME_OUTSIDE_OVERNIGHT_RANGE")
    )

  test("time renderer rejects conflicting raw bound and step attrs"):
    for name <- List("min", "max", "step", "STEP") do
      val failure = intercept[IllegalArgumentException] {
        TimeInput[String](
          TimeInput.State.initial(),
          _.toString,
          elemId = "starts-at",
          attrs = List(tyrian.Html.attribute(name, "60"))
        )
      }
      assert(failure.getMessage.contains("TimeRules"), failure.getMessage)
    val migrated = SaveTimes.form
      .withTimeRules(_.requiredTime, TimeRules(step = TimeStep.every(Duration.ofMillis(1))))
    val rendered = FormUi.time[String, Times](migrated, _.requiredTime, onInput = _.toString).render
    assert(rendered.contains("step=\"0.001\""), rendered)

  test("native editing keeps its rendered rule snapshot while submit checks current rules"):
    val initial = TimeRules(step = TimeStep.Any)
    val current = TimeRules(min = Some(LocalTime.of(23, 31)))
    val form = SaveTimes.form
      .setTimeInput(
        _.requiredTime,
        TimeInput.Event.Edited(observation("23:30", renderedRules = initial))
      )
      .withTimeRules(_.requiredTime, current)
    val rendered = FormUi.time[String, Times](form, _.requiredTime, onInput = _.toString).render
    assert(rendered.contains("type=\"time\""), rendered)
    assert(rendered.contains("step=\"any\""), rendered)
    val (blocked, effect) = form.submit
    assertEquals(effect, PageEffect.None)
    assertEquals(blocked.errorsOf(_.requiredTime).map(_.code.value), List("TIME_BEFORE_MINIMUM"))

  test("focus captures presentation without clearing validation feedback"):
    val (invalid, _) = SaveTimes.form.submit
    val withFormError = invalid.withErrors(
      List(
        ValidationError.Field("requiredTime", ValidationCode.RequiredFieldMissing),
        ValidationError.Form(ValidationCode.InvalidForm)
      )
    )
    val focused = withFormError.setTimeInput(
      _.requiredTime,
      TimeInput.Event.Focused(observation(""))
    )
    assertEquals(focused.errorsOf(_.requiredTime).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
    assertEquals(focused.formErrors.map(_.code.value), List("INVALID_FORM"))
    assertEquals(
      focused.handle.timeDraftOf("requiredTime"),
      TimeDraft.NativeEditing("", TimeRules())
    )
    val ignored = focused.setTimeInput(
      _.requiredTime,
      TimeInput.Event.Ignored
    )
    assertEquals(ignored, focused)

  test("unchanged Time validation keeps server rejection and confirmation"):
    val time = LocalTime.of(23, 30)
    val initial: CommandFormHandle[Any, Unit, Times] = SaveTimes.form.setValue(_.requiredTime, time)
    val revision = initial.handle.inputRevisions.current("requiredTime")
    val (submitted, effect) = initial.submit
    val reqId = effect match
      case PageEffect.Command(_, _: Times, Some(id)) => id
      case other => fail(s"expected command, got $other")
    val rejected = submitted.reject(
      reqId,
      List(OperationError.Form("REJECTED", TestMessages.text("Rejected")))
    )
    val focused = rejected.setTimeInput(
      _.requiredTime,
      TimeInput.Event.Focused(observation("23:30", renderedRevision = revision))
    )
    val validated = focused.setTimeInput(
      _.requiredTime,
      TimeInput.Event.Validated(observation("23:30", renderedRevision = revision))
    )
    assertEquals(validated.formErrors.map(_.message), rejected.formErrors.map(_.message))
    assertEquals(validated.errorsOf(_.requiredTime), Nil)
    assertEquals(validated.valueOf(_.requiredTime), "23:30")

    val confirmed = submitted.confirm(reqId)
    val stillConfirmed = confirmed
      .setTimeInput(
        _.requiredTime,
        TimeInput.Event.Focused(observation("23:30", renderedRevision = revision))
      )
      .setTimeInput(
        _.requiredTime,
        TimeInput.Event.Validated(observation("23:30", renderedRevision = revision))
      )
    assert(stillConfirmed.confirmed)
    val edited = validated.setTimeInput(
      _.requiredTime,
      TimeInput.Event.Edited(observation("23:31", renderedRevision = revision))
    )
    assertEquals(edited.formErrors, Nil)
    assert(
      !stillConfirmed
        .setTimeInput(
          _.requiredTime,
          TimeInput.Event.Edited(observation("23:31", renderedRevision = revision))
        )
        .confirmed
    )

  test("Time keeps external field feedback until an edit and rechecks current rules"):
    val time = LocalTime.of(23, 30)
    val message = TestMessages.text("That time is unavailable")
    val externalError = ValidationError.Field(
      "requiredTime",
      ValidationCode.fromServer("TIME_UNAVAILABLE"),
      message
    )
    val initial: CommandFormHandle[Any, Unit, Times] = SaveTimes.form.setValue(_.requiredTime, time)
    val revision = initial.handle.inputRevisions.current("requiredTime")
    val (submitted, effect) = initial.submit
    val reqId = effect match
      case PageEffect.Command(_, _: Times, Some(id)) => id
      case other => fail(s"expected command, got $other")
    val rejected = submitted.reject(
      reqId,
      List(OperationError.Field("requiredTime", "TIME_UNAVAILABLE", message))
    )
    assertEquals(rejected.errorsOf(_.requiredTime), List(externalError))
    val unchanged = rejected
      .setTimeInput(
        _.requiredTime,
        TimeInput.Event.Focused(observation("23:30", renderedRevision = revision))
      )
      .setTimeInput(
        _.requiredTime,
        TimeInput.Event.Validated(observation("23:30", renderedRevision = revision))
      )
    assertEquals(unchanged.errorsOf(_.requiredTime), List(externalError))
    assertEquals(
      initial
        .withErrors(List(externalError))
        .setTimeInput(
          _.requiredTime,
          TimeInput.Event.Validated(observation("23:30", renderedRevision = revision))
        )
        .errorsOf(_.requiredTime),
      List(externalError)
    )

    val stricter = unchanged
      .withTimeRules(_.requiredTime, TimeRules(min = Some(LocalTime.of(23, 31))))
      .setTimeInput(
        _.requiredTime,
        TimeInput.Event.Validated(observation("23:30", renderedRevision = revision))
      )
    assertEquals(stricter.errorsOf(_.requiredTime).map(_.code.value), List("TIME_BEFORE_MINIMUM"))
    assertEquals(stricter.submit._2, PageEffect.None)
    val relaxed = stricter
      .withTimeRules(_.requiredTime, TimeRules())
      .setTimeInput(
        _.requiredTime,
        TimeInput.Event.Validated(observation("23:30", renderedRevision = revision))
      )
    assertEquals(relaxed.errorsOf(_.requiredTime), Nil)

    val edited = unchanged.setTimeInput(
      _.requiredTime,
      TimeInput.Event.Edited(observation("23:31", renderedRevision = revision))
    )
    assertEquals(edited.errorsOf(_.requiredTime), Nil)
    assertEquals(
      unchanged.clearErrors
        .setTimeInput(
          _.requiredTime,
          TimeInput.Event.Validated(observation("23:30", renderedRevision = revision))
        )
        .errorsOf(_.requiredTime),
      Nil
    )
    assertEquals(unchanged.reset.errorsOf(_.requiredTime), Nil)

    val (retried, retryEffect) = unchanged.submit
    assertEquals(retried.errorsOf(_.requiredTime), Nil)
    retryEffect match
      case PageEffect.Command(_, args: Times, _) => assertEquals(args.requiredTime, time)
      case other => fail(s"expected retry command, got $other")

  test("fine base starts with visible exact text editing"):
    val rules = TimeRules(min = Some(LocalTime.of(0, 0, 0, 1)), step = TimeStep.Minute)
    val form = SaveTimes.form.withTimeRules(_.requiredTime, rules)
    val output = FormUi.time[String, Times](form, _.requiredTime, onInput = _.toString).render
    assert(output.contains("type=\"text\""), output)
    assert(output.contains("min=\"00:00:00.000000001\""), output)
    assert(output.contains("step=\"60\""), output)

  test("native editing renders a default value for remount without changing step base"):
    val rules = TimeRules(step = TimeStep.Minute)
    val form = SaveTimes.form
      .withTimeRules(_.requiredTime, rules)
      .setTimeInput(
        _.requiredTime,
        TimeInput.Event.Edited(observation("23:30", renderedRules = rules))
      )
    val output = FormUi.time[String, Times](form, _.requiredTime, onInput = _.toString).render
    assert(output.contains("value=\"23:30\""), output)
    assert(output.contains("min=\"00:00\""), output)
    assert(output.contains("step=\"60\""), output)

  test("pending rejection restores time while preserving rules"):
    val time = LocalTime.of(23, 30)
    val initial: CommandFormHandle[Any, Unit, Times] = SaveTimes.form.clearOnConfirm
      .withTimeRules(_.requiredTime, TimeRules(min = Some(LocalTime.of(23, 0))))
      .setValue(_.requiredTime, time)
    val (submitted, effect) = initial.submit
    val reqId = effect match
      case PageEffect.Command(_, args: Times, Some(id)) =>
        assertEquals(args.requiredTime, time)
        id
      case other => fail(s"expected command, got $other")
    val editing = submitted.setTimeInput(
      requiredPath,
      controlEvent(timeControl(submitted, requiredPath), "input", "", hasBadInput = true)
    )
    assertEquals(editing.valueOf(_.requiredTime), "")
    assertEquals(editing.parse.left.map(_.map(_.code.value)), Left(List("INVALID_TIME")))
    val restored = editing.reject(
      reqId,
      List(OperationError.Form("REJECTED", TestMessages.text("Rejected")))
    )
    assertEquals(restored.valueOf(_.requiredTime), "23:30")
    assertEquals(restored.handle.timeEditingModes, Map.empty)
    val output = FormUi.time[String, Times](restored, _.requiredTime, onInput = _.toString).render
    assert(output.contains("value=\"23:30\""), output)
    restored.submit._2 match
      case PageEffect.Command(_, args: Times, _) => assertEquals(args.requiredTime, time)
      case other => fail(s"expected restored command, got $other")

  test("Enter or blur in a time being saved shows no error, and an edit is still checked"):
    val entered: CommandFormHandle[Any, Unit, Times] =
      SaveTimes.form.setValue(_.requiredTime, morning)
    for form <- List(entered, entered.clearOnConfirm) do
      val saving = form.submit._1
      val html = timeControl(saving, requiredPath)
      val left =
        saving.setTimeInput(requiredPath, controlEvent(html, "blur", saving.valueOf(requiredPath)))
      assertEquals(left, saving)
      val edited = List("input", "blur").foldLeft(saving)((current, name) =>
        current.setTimeInput(requiredPath, controlEvent(html, name, "", hasBadInput = true))
      )
      assertEquals(edited.errorsOf(requiredPath).map(_.code.value), List("INVALID_TIME"))

  private val requiredPath: FormPath[Times, LocalTime | Option[LocalTime]] = FormPath(
    "requiredTime"
  )
  private val optionalPath: FormPath[Times, LocalTime | Option[LocalTime]] = FormPath(
    "optionalTime"
  )
  private val morning = LocalTime.of(9, 30)

  private def timeControl(
      form: CommandFormHandle[?, Unit, Times],
      field: FormPath[Times, LocalTime | Option[LocalTime]]
  )(using FormSchema[Times]): Html[TimeInput.Event] =
    FormUi.timePath(form, field, elemId = field.name, onInput = identity).setKey("caller")

  // Synthetic events test callback reduction, not browser native validity.
  private def controlEvent(
      html: Html[TimeInput.Event],
      name: String,
      raw: String,
      hasBadInput: Boolean = false,
      isTextInput: Boolean = false,
      key: String = ""
  ): TimeInput.Event =
    def handler(element: Elem[TimeInput.Event]): Option[HtmlEvent[Tyrian.Event, TimeInput.Event]] =
      element match
        case tag: Tag[TimeInput.Event] =>
          tag.attributes
            .collectFirst {
              case event: HtmlEvent[Tyrian.Event, TimeInput.Event] @unchecked
                  if event.name == name =>
                event
            }
            .orElse(tag.children.iterator.flatMap(handler).nextOption())
        case _ => None
    val target =
      js.Dynamic.literal(value = raw, validity = js.Dynamic.literal(badInput = hasBadInput))
    target.updateDynamic("type")(if isTextInput then "text" else "time")
    handler(html)
      .getOrElse(fail(s"TimeInput must bind $name"))
      .msg(
        js.Dynamic
          .literal(
            target = target,
            key = key,
            isComposing = false,
            ctrlKey = false,
            metaKey = false,
            altKey = false
          )
          .asInstanceOf[Tyrian.Event]
      )

  private def vnode(html: Html[TimeInput.Event]): VNode.Element =
    Rendering.toVNode(html, (_: TimeInput.Event) => (), _ => TimeInput.Event.Ignored) match
      case node: VNode.Element => node
      case _ => fail("Expected a time control element")

  private def inputNode(node: VNode.Element): VNode.Element =
    if node.sel == "input" then node
    else
      node.children
        .collectFirst { case child: VNode.Element => inputNode(child) }
        .getOrElse(fail("Expected a time input"))

  test("standalone initialization, raw validation and current replacement retain exact time"):
    val invalid = TimeInput.State.initial(TimeDraft.Text("09:")).validate
    assertEquals(invalid.draft.parse(), Left(TimeDraftError.Invalid))
    assert(invalid.shouldValidate)
    assert(TimeInput[String](invalid, _.toString, "time").render.contains("aria-invalid=\"true\""))
    val exact = LocalTime.of(9, 30, 45, 123456789)
    val replaced = invalid.reset(TimeDraft.fromValue(Some(exact)))
    assertEquals(replaced.draft.parse(), Right(Some(exact)))
    assert(!replaced.shouldValidate)
    val control = TimeInput[TimeInput.Event](replaced, identity, "time").setKey("caller")
    val validated = TimeInput[TimeInput.Event](replaced.validate, identity, "time").setKey("caller")
    assertEquals(vnode(control).sel, "div")
    assertEquals(inputNode(vnode(control)).data.props.get("value"), Some[Any]("09:30:45.123456789"))
    assertEquals(inputNode(vnode(control)).data.key, inputNode(vnode(validated)).data.key)
    val again = replaced.reset(replaced.draft)
    assert(
      inputNode(vnode(control)).data.key != inputNode(
        vnode(TimeInput(again, identity, "time"))
      ).data.key
    )
    assertEquals(again.reset().draft.parse(), Right(None))

  test("standalone superseded callbacks cannot replace or validate the current editor"):
    val initial = TimeInput.State.initial(TimeDraft.fromValue(Some(morning)))
    val rendered = TimeInput[TimeInput.Event](initial, identity, "time")
    for name <- List("input", "focus", "blur") do
      val event = controlEvent(rendered, name, if name == "focus" then "09:30" else "10:30")
      for draft <- List(TimeDraft.empty, initial.draft) do
        val current = initial.reset(draft).validate
        val updated = current.updated(event)
        assertEquals(updated.draft, current.draft)
        assertEquals(updated.shouldValidate, true)
        assertEquals(
          inputNode(vnode(TimeInput[TimeInput.Event](updated, identity, "time"))).data.key,
          inputNode(vnode(TimeInput[TimeInput.Event](current, identity, "time"))).data.key
        )

  test("standalone focus edit validation and ignored events retain the current revision"):
    val initial = TimeInput.State.initial().reset(TimeDraft.fromValue(Some(morning)))
    val key = inputNode(vnode(TimeInput[TimeInput.Event](initial, identity, "time"))).data.key
    val current = List("focus", "input", "blur").foldLeft(initial) { (state, name) =>
      val control = TimeInput[TimeInput.Event](state, identity, "time")
      val next = state.updated(controlEvent(control, name, "10:30"))
      assertEquals(
        inputNode(vnode(TimeInput[TimeInput.Event](next, identity, "time"))).data.key,
        key
      )
      next
    }
    assertEquals(current.draft.parse(), Right(Some(LocalTime.of(10, 30))))
    assert(current.shouldValidate)
    assertEquals(current.updated(TimeInput.Event.Ignored).draft, current.draft)

  test("superseded form time callbacks preserve replacement rules and feedback"):
    val initial: CommandFormHandle[Any, Unit, Times] =
      SaveTimes.form.setValue(_.requiredTime, morning).setValue(_.optionalTime, Some(morning))
    val rules = TimeRules(min = Some(LocalTime.of(10, 0)))
    val formError = ValidationError.Form(ValidationCode.InvalidForm)
    for
      field <- List(requiredPath, optionalPath); name <- List("input", "focus", "blur");
      shouldReset <- List(true, false)
    do
      val event = controlEvent(
        timeControl(initial, field),
        name,
        if name == "focus" then "09:30" else "10:30"
      )
      val replacement = if shouldReset then initial.reset else initial.setDraft(field, "09:30")
      val feedback = ValidationError.Field(field.name, ValidationCode.fromServer("UNAVAILABLE"))
      val current = replacement.withTimeRules(field, rules).withErrors(List(feedback, formError))
      val updated = current.setTimeInput(field, event)
      assertEquals(updated.edits, current.edits)
      assertEquals(updated.errorsOf(field), List(feedback))
      assertEquals(updated.formErrors, List(formError))
      assertEquals(
        inputNode(vnode(timeControl(updated, field))).data.attrs.get("min"),
        Some(AttrValue("10:00"))
      )
      assertEquals(
        inputNode(vnode(timeControl(updated, field))).data.key,
        inputNode(vnode(timeControl(current, field))).data.key
      )

  test("old time edits cannot escape reset or same typed replacement through either submit route"):
    val initial: CommandFormHandle[Any, Unit, Times] =
      SaveTimes.form.setValue(_.requiredTime, morning).setValue(_.optionalTime, Some(morning))
    val requiredEdit = controlEvent(timeControl(initial, requiredPath), "input", "10:30")
    val optionalEdit = controlEvent(timeControl(initial, optionalPath), "input", "10:30")
    val replaced =
      initial.setValue(_.requiredTime, morning).setTimeInput(requiredPath, requiredEdit)
    val cleared =
      initial.reset.setValue(_.requiredTime, morning).setTimeInput(optionalPath, optionalEdit)
    for
      (form, expected) <- List(
        replaced -> Times(morning, Some(morning)),
        cleared -> Times(morning, None)
      ); isAuthorized <- List(false, true)
    do
      val submitted =
        if isAuthorized then form.submit(None, TypedDb.detached[Any](Map.empty), ())
        else form.submit
      submitted._2 match
        case PageEffect.Command(_, args: Times, _) => assertEquals(args, expected)
        case other => fail(s"Expected exact time command, got $other")
    val reset = initial.reset.setTimeInput(requiredPath, requiredEdit)
    assertEquals(reset.submit._2, PageEffect.None)
    assertEquals(reset.submit(None, TypedDb.detached[Any](Map.empty), ())._2, PageEffect.None)

  test("caller keys leave time replacement and native text mode identity inside the wrapper"):
    val exact = LocalTime.of(9, 30, 45, 123456789)
    val initial: CommandFormHandle[Any, Unit, Times] =
      SaveTimes.form.setValue(_.requiredTime, exact)
    val before = vnode(timeControl(initial, requiredPath))
    val replaced = initial.setValue(_.requiredTime, exact)
    val after = vnode(timeControl(replaced, requiredPath))
    assertEquals(before.sel, "span")
    assertEquals(before.data.key, Some("caller"))
    assertEquals(before.data.key, after.data.key)
    assertEquals(
      inputNode(before).data.props.get("value"),
      inputNode(after).data.props.get("value")
    )
    assert(inputNode(before).data.key != inputNode(after).data.key)
    val edited = replaced.setTimeInput(
      requiredPath,
      controlEvent(timeControl(replaced, requiredPath), "input", "09:30", isTextInput = true)
    )
    val validated = edited.setTimeInput(
      requiredPath,
      controlEvent(timeControl(edited, requiredPath), "blur", "09:30", isTextInput = true)
    )
    assertEquals(
      inputNode(vnode(timeControl(edited, requiredPath))).data.key,
      inputNode(after).data.key
    )
    assert(
      inputNode(vnode(timeControl(validated, requiredPath))).data.key != inputNode(after).data.key
    )
    assertEquals(
      inputNode(vnode(timeControl(validated, requiredPath))).data.props.get("value"),
      Some[Any]("09:30")
    )

  test(
    "native time keyup keeps optional partial invalid until explicit clear on both submit routes"
  ):
    val initial: CommandFormHandle[Any, Unit, Times] =
      SaveTimes.form.setValue(_.requiredTime, morning)
    val event = controlEvent(
      timeControl(initial, optionalPath),
      "keyup",
      "",
      hasBadInput = true,
      key = "Backspace"
    )
    val editing = initial.setTimeInput(optionalPath, event)
    assertEquals(editing.errorsOf(optionalPath), Nil)
    for isAuthorized <- List(false, true) do
      val submitted =
        if isAuthorized then editing.submit(None, TypedDb.detached[Any](Map.empty), ())
        else editing.submit
      assertEquals(submitted._2, PageEffect.None)
      assertEquals(submitted._1.errorsOf(optionalPath).map(_.code.value), List("INVALID_TIME"))
    val clear = controlEvent(timeControl(editing, optionalPath), "keyup", "", key = "Backspace")
    val cleared = editing.setTimeInput(optionalPath, clear)
    assertEquals(cleared.parse, Right(Times(morning, None)))
    assertEquals(cleared.errorsOf(optionalPath), Nil)

  test("standalone compiler contract separates initialization from current-state replacement"):
    assert(!typeChecks("marcel.ui.TimeInput.State.empty"))
    assert(!typeChecks("marcel.ui.TimeInput.State.fromValue(None)"))
    assert(!typeChecks("marcel.ui.TimeInput.State(marcel.forms.TimeDraft.empty, true)"))
    assert(
      !typeChecks("marcel.ui.TimeInput.State.initial().copy(draft = marcel.forms.TimeDraft.empty)")
    )
    assert(typeChecks("marcel.ui.TimeInput.State.initial().reset().validate"))

  private def timeDefaults(raw: String = "09:30"): FormSchema[Times] =
    given FormField[LocalTime] with
      def fieldDef(required: Boolean): FieldDef = FieldDef.Str(required, Some(raw))
      def constraints: List[FieldConstraint] = FormField.localTime.constraints
      def draft(value: LocalTime, locale: Locale): FieldDraft =
        FormField.localTime.draft(value, locale)
    FormSchema.product[Times]

  private def submitTime(form: CommandFormHandle[Any, Unit, Times], isAuthorized: Boolean)(using
      FormSchema[Times]
  ) =
    if isAuthorized then form.submit(None, TypedDb.detached[Any](Map.empty), ()) else form.submit

  private def timeArguments(effect: PageEffect[?, Any, Unit]): Times = effect match
    case PageEffect.Command(_, value: Times, _) => value
    case other => fail(s"Expected typed time command, got $other")

  test("public time controls show and submit required optional defaults with no raw presence"):
    given FormSchema[Times] = timeDefaults()
    val form: CommandFormHandle[Any, Unit, Times] = SaveTimes.form
    val controls = List(
      FormUi.time[TimeInput.Event, Times](form, _.requiredTime, onInput = identity),
      FormUi.time[TimeInput.Event, Times](form, _.optionalTime, onInput = identity),
      timeControl(form, requiredPath),
      timeControl(form, optionalPath)
    )
    controls.foreach(control =>
      assertEquals(inputNode(vnode(control)).data.props.get("value"), Some[Any]("09:30"))
    )
    assertEquals(form.edits, Map.empty[String, String])
    assertEquals(form.handle.defaultDrafts, Map.empty[String, String])
    for isAuthorized <- List(false, true) do
      assertEquals(timeArguments(submitTime(form, isAuthorized)._2), Times(morning, Some(morning)))
    val invalidSibling = form.setDraft(_.optionalTime, "bad")
    assertEquals(
      invalidSibling.parse.swap.toOption.toList.flatten.map(_.code.value),
      List("INVALID_TIME")
    )
    assertEquals(
      inputNode(vnode(timeControl(invalidSibling, requiredPath))).data.props.get("value"),
      Some[Any]("09:30")
    )

  test("unchanged default time callbacks retain absence external feedback and confirmation"):
    given FormSchema[Times] = timeDefaults()
    val initial: CommandFormHandle[Any, Unit, Times] = SaveTimes.form
    val (submitted, effect) = initial.submit
    val request = effect match
      case PageEffect.Command(_, _: Times, Some(id)) => id
      case other => fail(s"Expected default command, got $other")
    val confirmed = submitted.confirm(request)
    for field <- List(requiredPath, optionalPath) do
      val error = ValidationError.Field(field.name, ValidationCode.fromServer("UNAVAILABLE"))
      val formError = ValidationError.Form(ValidationCode.InvalidForm)
      val feedback = initial.withErrors(List(error, formError))
      for form <- List(confirmed, feedback) do
        val current = List("focus", "input", "blur").foldLeft(form) { (owner, name) =>
          owner.setTimeInput(field, controlEvent(timeControl(owner, field), name, "09:30"))
        }
        assertEquals(current.edits, Map.empty[String, String])
        assertEquals(current.confirmed, form.confirmed)
        assertEquals(current.errorsOf(field), form.errorsOf(field))
        assertEquals(current.formErrors, form.formErrors)
        assertEquals(
          inputNode(vnode(timeControl(current, field))).data.props.get("value"),
          Some[Any]("09:30")
        )

  test("explicit time drafts and None win over defaults while reset restores missing presence"):
    given FormSchema[Times] = timeDefaults()
    val initial: CommandFormHandle[Any, Unit, Times] = SaveTimes.form
    for field <- List(requiredPath, optionalPath); isAuthorized <- List(false, true) do
      val empty = initial.setDraft(field, "")
      assertEquals(
        inputNode(vnode(timeControl(empty, field))).data.props.get("value"),
        Some[Any]("")
      )
      val submitted = submitTime(empty, isAuthorized)
      if field == requiredPath then
        assertEquals(submitted._2, PageEffect.None)
        assertEquals(submitted._1.errorsOf(field).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
      else assertEquals(timeArguments(submitted._2), Times(morning, None))
    val none = initial.setValue(_.optionalTime, Option.empty[LocalTime])
    assertEquals(none.edits, Map("optionalTime" -> ""))
    assertEquals(timeArguments(none.submit._2), Times(morning, None))
    val typed = none.setValue(_.requiredTime, LocalTime.of(9, 45))
    assertEquals(timeArguments(typed.submit._2), Times(LocalTime.of(9, 45), None))
    val raw = typed.setDraft(_.requiredTime, "09:15")
    assertEquals(timeArguments(raw.submit._2), Times(LocalTime.of(9, 15), None))
    val reset = raw.reset
    assertEquals(reset.edits, Map.empty[String, String])
    assertEquals(reset.handle.defaultDrafts, Map.empty[String, String])
    assertEquals(
      inputNode(vnode(timeControl(reset, requiredPath))).data.props.get("value"),
      Some[Any]("09:30")
    )
    assertEquals(timeArguments(reset.submit._2), Times(morning, Some(morning)))

  test("default time partial input stays quiet invalid and correctable in both submit routes"):
    given FormSchema[Times] = timeDefaults()
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map("Enter a valid time" -> CatalogEntry.Text("Informe um horário válido")),
          Map.empty
        )
      )
    )
    val initial: CommandFormHandle[Any, Unit, Times] = SaveTimes.form
    for field <- List(requiredPath, optionalPath) do
      val partial = initial.setTimeInput(
        field,
        controlEvent(
          timeControl(initial, field),
          "keyup",
          "",
          hasBadInput = true,
          key = "Backspace"
        )
      )
      assertEquals(partial.errorsOf(field), Nil)
      for isAuthorized <- List(false, true) do
        val submitted = submitTime(partial, isAuthorized)
        assertEquals(submitted._2, PageEffect.None)
        assertEquals(submitted._1.errorsOf(field).map(_.code.value), List("INVALID_TIME"))
        assert(
          timeControl(submitted._1, field).render
            .contains("aria-describedby=\"" + field.name + "-error\"")
        )
        assert(
          FormUi
            .fieldErrorsPath[String, Times, LocalTime | Option[LocalTime]](submitted._1, field)
            .render
            .contains("Informe um horário válido")
        )
      val corrected =
        partial.setTimeInput(field, controlEvent(timeControl(partial, field), "input", "09:30"))
      assertEquals(timeArguments(corrected.submit._2), Times(morning, Some(morning)))
      val cleared = corrected.setTimeInput(
        field,
        controlEvent(timeControl(corrected, field), "keyup", "", key = "Backspace")
      )
      if field == requiredPath then assertEquals(cleared.submit._2, PageEffect.None)
      else assertEquals(timeArguments(cleared.submit._2), Times(morning, None))

  test("current time rules reject the visible default without hiding a valid sibling"):
    given FormSchema[Times] = timeDefaults()
    val initial: CommandFormHandle[Any, Unit, Times] = SaveTimes.form
    val limited = initial.withTimeRules(requiredPath, TimeRules(min = Some(LocalTime.of(10, 0))))
    for isAuthorized <- List(false, true) do
      val (submitted, effect) = submitTime(limited, isAuthorized)
      assertEquals(effect, PageEffect.None)
      assertEquals(submitted.edits, Map.empty[String, String])
      assertEquals(submitted.errorsOf(requiredPath).map(_.code.value), List("TIME_BEFORE_MINIMUM"))
      assertEquals(submitted.errorsOf(optionalPath), Nil)
      for field <- List(requiredPath, optionalPath) do
        assertEquals(
          inputNode(vnode(timeControl(submitted, field))).data.props.get("value"),
          Some[Any]("09:30")
        )
    val preciseSchema = timeDefaults("09:30:45.123456789")
    val precise = SaveTimes.form(using preciseSchema)
    val rendered = timeControl(precise, requiredPath)(using preciseSchema)
    assertEquals(
      inputNode(vnode(rendered)).data.props.get("value"),
      Some[Any]("09:30:45.123456789")
    )
    assert(rendered.render.contains("type=\"text\""))
    assertEquals(precise.edits, Map.empty[String, String])

  test("generic time bindings must forward their form schema context"):
    assert(
      !typeChecks(
        """def control[A](form: marcel.page.CommandFormHandle[Any, Unit, A], field: marcel.forms.FormPath[A, java.time.LocalTime | Option[java.time.LocalTime]]) = marcel.ui.FormUi.timePath[marcel.ui.TimeInput.Event, A](form, field, onInput = identity)"""
      )
    )
    assert(
      typeChecks(
        """def control[A](form: marcel.page.CommandFormHandle[Any, Unit, A], field: marcel.forms.FormPath[A, java.time.LocalTime | Option[java.time.LocalTime]])(using marcel.forms.FormSchema[A]) = marcel.ui.FormUi.timePath[marcel.ui.TimeInput.Event, A](form, field, onInput = identity)"""
      )
    )
