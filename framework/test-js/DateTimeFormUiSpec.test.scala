package marcel.test

import io.circe.Decoder
import java.time.Instant
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages, TestMessages}
import marcel.ui.{DateTimeInput, FormUi}
import munit.FunSuite
import scala.scalajs.js
import snabbdom.{AttrValue, VNode}
import tyrian.runtime.Rendering
import tyrian.{Event as HtmlEvent, *}

class DateTimeFormUiSpec extends FunSuite:
  final case class Slot(startsAt: Instant, endsAt: Option[Instant]) derives MarcelCodec

  object SaveSlot extends CommandSpec[Any, Unit, Slot, Unit]:
    def access: AccessRule[Any, Unit, Slot, Unit] = AccessRule.public[Any, Slot]
    def validate(args: Slot, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Slot, db: TypedDb[Any]): List[EventDraft] = Nil

  private val startsAtPath: FormPath[Slot, Instant | Option[Instant]] = FormPath("startsAt")
  private val endsAtPath: FormPath[Slot, Instant | Option[Instant]] = FormPath("endsAt")
  private val afternoon = Instant.parse("2026-06-18T17:30:00Z")

  override def beforeEach(context: BeforeEach): Unit =
    I18n.install(Messages.source)

  // Native validity and browser event ordering require a real browser.
  private def syntheticNativeEvent(
      html: Html[DateTimeInput.Event],
      name: String,
      raw: String,
      hasBadInput: Boolean,
      key: String = ""
  ): DateTimeInput.Event =
    def handler(
        element: Elem[DateTimeInput.Event]
    ): Option[HtmlEvent[Tyrian.Event, DateTimeInput.Event]] =
      element match
        case tag: Tag[DateTimeInput.Event] =>
          tag.attributes
            .collectFirst {
              case event: HtmlEvent[Tyrian.Event, DateTimeInput.Event] @unchecked
                  if event.name == name =>
                event
            }
            .orElse(tag.children.iterator.flatMap(handler).nextOption())
        case _ => None
    val target = js.Dynamic.literal(
      value = raw,
      validity = js.Dynamic.literal(badInput = hasBadInput)
    )
    target.updateDynamic("type")("datetime-local")
    val event = js.Dynamic
      .literal(
        target = target,
        key = key,
        isComposing = false,
        ctrlKey = false,
        metaKey = false,
        altKey = false
      )
      .asInstanceOf[Tyrian.Event]
    handler(html).getOrElse(fail(s"DateTimeInput must bind $name")).msg(event)

  private def control(
      form: CommandFormHandle[?, ?, Slot],
      field: FormPath[Slot, Instant | Option[Instant]]
  ): Html[DateTimeInput.Event] =
    FormUi.dateTimePath[DateTimeInput.Event, Slot](form, field, onInput = identity)

  private def nativeInput(html: Html[DateTimeInput.Event]): VNode.Element =
    def find(vnode: VNode): Option[VNode.Element] = vnode match
      case node: VNode.Element if node.sel == "input" => Some(node)
      case node: VNode.Element => node.children.iterator.flatMap(find).nextOption()
      case _ => None
    find(
      Rendering.toVNode(html, (_: DateTimeInput.Event) => (), _ => DateTimeInput.Event.Ignored)
    ).getOrElse(fail("DateTimeInput must render a native input"))

  private def attributeOf(input: VNode.Element, name: String): Option[String] =
    input.data.attrs.get(name).collect { case AttrValue.StringAttrValue(value) => value }

  test("a set instant renders as an app-zone datetime-local value"):
    val input = nativeInput(control(SaveSlot.form.setValue(_.startsAt, afternoon), startsAtPath))
    assertEquals(attributeOf(input, "type"), Some("datetime-local"))
    assertEquals(input.data.props.get("value"), Some[Any]("2026-06-18T14:30"))

  test("a value with seconds and milliseconds satisfies the native step"):
    val precise = Instant.parse("2026-06-19T01:30:15.250Z")
    val input = nativeInput(control(SaveSlot.form.setValue(_.endsAt, Some(precise)), endsAtPath))
    assertEquals(input.data.props.get("value"), Some[Any]("2026-06-18T22:30:15.250"))
    assertEquals(attributeOf(input, "step"), Some("any"))

  test("parse reads app-zone local text and rejects malformed, impossible or out-of-range text"):
    assertEquals(DateTimeInput.parse(""), Right(None))
    assertEquals(DateTimeInput.parse("2026-06-18T14:30"), Right(Some(afternoon)))
    List("18/06/2026 14:30", "2026-02-30T10:00", "2300-01-01T10:00").foreach { raw =>
      assertEquals(DateTimeInput.parse(raw), Left(DateTimeDraftError.Invalid), raw)
    }

  test("a native local value submits the app-zone instant"):
    val empty = SaveSlot.form
    val typed = empty.setDateTimeInput(
      startsAtPath,
      syntheticNativeEvent(control(empty, startsAtPath), "input", "2026-06-18T14:30", false)
    )
    typed.submit._2 match
      case PageEffect.Command(_, args: Slot, _) => assertEquals(args, Slot(afternoon, None))
      case other => fail(s"expected the slot command, got $other")

  test("partial native input stays quiet until Enter and then blocks submission"):
    val filled = SaveSlot.form.setValue(_.startsAt, afternoon)
    val editing = filled.setDateTimeInput(
      endsAtPath,
      syntheticNativeEvent(control(filled, endsAtPath), "keyup", "", true, "1")
    )
    assertEquals(editing.errorsOf(endsAtPath), Nil)
    val committed = editing.setDateTimeInput(
      endsAtPath,
      syntheticNativeEvent(control(editing, endsAtPath), "keydown", "", true, "Enter")
    )
    assertEquals(committed.errorsOf(endsAtPath).map(_.code.value), List("INVALID_DATE_TIME"))
    val input = nativeInput(control(committed, endsAtPath))
    assertEquals(attributeOf(input, "aria-invalid"), Some("true"))
    assertEquals(input.data.props.get("value"), None)
    assertEquals(committed.submit._2, PageEffect.None)

  test("a repeated native bad-input edit hides shown errors while editing continues"):
    val filled = SaveSlot.form.setValue(_.startsAt, afternoon)
    val committed = filled.setDateTimeInput(
      endsAtPath,
      syntheticNativeEvent(control(filled, endsAtPath), "keydown", "", true, "Enter")
    )
    assertEquals(committed.errorsOf(endsAtPath).map(_.code.value), List("INVALID_DATE_TIME"))
    val editing = committed.setDateTimeInput(
      endsAtPath,
      syntheticNativeEvent(control(committed, endsAtPath), "keyup", "", true, "2")
    )
    assertEquals(editing.errorsOf(endsAtPath), Nil)

  test("unchanged native observations retain server feedback until the value changes"):
    val initial = SaveSlot.form.setValue(_.startsAt, afternoon)
    val server = ValidationError.Field("startsAt", ValidationCode.InvalidDateTime)
    val rejected = initial.withErrors(List(server))
    val unchanged = rejected
      .setDateTimeInput(
        startsAtPath,
        syntheticNativeEvent(
          control(rejected, startsAtPath),
          "keyup",
          "2026-06-18T14:30",
          false,
          "1"
        )
      )
      .setDateTimeInput(
        startsAtPath,
        syntheticNativeEvent(control(rejected, startsAtPath), "blur", "2026-06-18T14:30", false)
      )
    assertEquals(unchanged.errorsOf(startsAtPath), List(server))
    val corrected = unchanged.setDateTimeInput(
      startsAtPath,
      syntheticNativeEvent(control(unchanged, startsAtPath), "input", "2026-06-18T15:30", false)
    )
    assertEquals(corrected.errorsOf(startsAtPath), Nil)

  test("a browser's trimmed fraction of a prefilled instant retains server feedback"):
    val precise = Instant.parse("2026-06-19T01:30:15.250Z")
    val server = ValidationError.Field("endsAt", ValidationCode.InvalidDateTime)
    val rejected = SaveSlot.form
      .setValue(_.startsAt, afternoon)
      .setValue(_.endsAt, Some(precise))
      .withErrors(List(server))
    val blurred = rejected.setDateTimeInput(
      endsAtPath,
      syntheticNativeEvent(control(rejected, endsAtPath), "blur", "2026-06-18T22:30:15.25", false)
    )
    assertEquals(blurred.errorsOf(endsAtPath), List(server))

  test("standalone state announces an invalid date-time only after validation"):
    val invalid = DateTimeDraft.fromNative("", hasBadInput = true)
    val editing = DateTimeInput.State.empty.updated(DateTimeInput.Event.Edited(invalid))
    val quiet = DateTimeInput[String](editing, _.toString, elemId = "starts-at").render
    val validated = editing.updated(DateTimeInput.Event.Validated(invalid))
    val announced = DateTimeInput[String](validated, _.toString, elemId = "starts-at").render
    assert(!quiet.contains("aria-invalid=\"true\""), quiet)
    assert(announced.contains("aria-describedby=\"starts-at-error\""), announced)
    assert(announced.contains("Enter a valid date and time"), announced)
    assertEquals(
      validated.reset(Some(afternoon)).draft,
      DateTimeDraft.fromRaw("2026-06-18T14:30")
    )

  private def nativeValue(html: Html[DateTimeInput.Event]): Option[Any] =
    nativeInput(html).data.props.get("value")

  private def renderedErrors(
      form: CommandFormHandle[?, ?, Slot],
      field: FormPath[Slot, Instant | Option[Instant]]
  ): String =
    FormUi.fieldErrorsPath[DateTimeInput.Event, Slot, Instant | Option[Instant]](form, field).render

  private val july = Instant.parse("2026-07-15T18:45:00Z")

  private def slotAt(field: FormPath[Slot, Instant | Option[Instant]], instant: Instant): Slot =
    if field == endsAtPath then Slot(afternoon, Some(instant)) else Slot(instant, None)

  test("validation retains invalid date-times the native control reports as empty"):
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map(
            "Enter a valid date and time" -> CatalogEntry.Text(
              "Informe uma data e um horário válidos"
            ),
            "This field is required" -> CatalogEntry.Text("Este campo é obrigatório")
          ),
          Map.empty
        )
      )
    )
    for path <- List(startsAtPath, endsAtPath) do
      val isRequired = path == startsAtPath
      val stored = SaveSlot.form.setValue(_.startsAt, afternoon).setDraft(path, "2026-02-30T14:30")
      val html = control(stored, path)
      for event <- List(
          syntheticNativeEvent(html, "blur", "", false),
          syntheticNativeEvent(html, "keydown", "", false, "Enter")
        )
      do
        val checked = stored.setDateTimeInput(path, event)
        assertEquals(checked.valueOf(path), "2026-02-30T14:30")
        assertEquals(checked.errorsOf(path).map(_.code.value), List("INVALID_DATE_TIME"))
        assertEquals(checked.submit._2, PageEffect.None)
        assertEquals(
          checked.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2,
          PageEffect.None
        )
        val rendered = control(checked, path).render
        assert(rendered.contains("aria-invalid=\"true\""), rendered)
        assert(rendered.contains(s"aria-describedby=\"${path.name}-error\""), rendered)
        val errors = renderedErrors(checked, path)
        assert(errors.contains(s"id=\"${path.name}-error\""), errors)
        assert(errors.contains("Informe uma data e um horário válidos"), errors)
        assert(!errors.contains("Este campo é obrigatório"), errors)
      val cleared =
        stored.setDateTimeInput(path, syntheticNativeEvent(html, "keyup", "", false, "Backspace"))
      assertEquals(cleared.valueOf(path), "")
      assertEquals(cleared.errorsOf(path), Nil)
      val committed = cleared.setDateTimeInput(
        path,
        syntheticNativeEvent(control(cleared, path), "keydown", "", false, "Enter")
      )
      assertEquals(committed.valueOf(path), "")
      assertEquals(
        committed.errorsOf(path).map(_.code.value),
        if isRequired then List("REQUIRED_FIELD_MISSING") else Nil
      )
      for effect <- List(
          committed.submit._2,
          committed.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2
        )
      do
        effect match
          case PageEffect.None if isRequired => ()
          case PageEffect.Command(_, args: Slot, _) if !isRequired =>
            assertEquals(args, Slot(afternoon, None))
          case other => fail(s"Expected the explicit clear outcome, got $other")
      val validated = stored.setDateTimeInput(path, syntheticNativeEvent(html, "blur", "", false))
      for current <- List(validated.reset, validated.setDraft(path, "")) do
        val checked = current.setDateTimeInput(path, syntheticNativeEvent(html, "blur", "", false))
        assertEquals(checked.valueOf(path), "")
        assertEquals(
          checked.errorsOf(path).map(_.code.value),
          if isRequired then List("REQUIRED_FIELD_MISSING") else Nil
        )
        assertEquals(nativeValue(control(checked, path)), Some[Any](""))
        val rendered = control(checked, path).render
        val errors = renderedErrors(checked, path)
        assertEquals(rendered.contains("aria-invalid=\"true\""), isRequired, rendered)
        assertEquals(
          rendered.contains(s"aria-describedby=\"${path.name}-error\""),
          isRequired,
          rendered
        )
        assertEquals(errors.contains("Este campo é obrigatório"), isRequired, errors)
        assert(!errors.contains("Informe uma data e um horário válidos"), errors)
      val corrected = validated.setDateTimeInput(
        path,
        syntheticNativeEvent(html, "input", "2026-06-18T15:30", false)
      )
      assertEquals(corrected.errorsOf(path), Nil)
      for (current, raw, instant) <- List(
          (corrected, "2026-06-18T15:30", afternoon.plusSeconds(3600)),
          (validated.setDraft(path, "2026-07-15T15:45"), "2026-07-15T15:45", july)
        )
      do
        val checked =
          current.setDateTimeInput(path, syntheticNativeEvent(html, "keydown", raw, false, "Enter"))
        assertEquals(checked.valueOf(path), raw)
        assertEquals(checked.errorsOf(path), Nil)
        assertEquals(nativeValue(control(checked, path)), Some[Any](raw))
        for effect <- List(
            checked.submit._2,
            checked.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2
          )
        do
          effect match
            case PageEffect.Command(_, args: Slot, _) => assertEquals(args, slotAt(path, instant))
            case other => fail(s"Expected the replacement instant command, got $other")
    val standalone =
      DateTimeInput.State(DateTimeDraft.Raw("2026-02-30T14:30"), shouldValidate = false)
    val html = DateTimeInput(standalone, identity[DateTimeInput.Event], "standalone")
    for event <- List(
        syntheticNativeEvent(html, "blur", "", false),
        syntheticNativeEvent(html, "keydown", "", false, "Enter")
      )
    do
      val checked = standalone.updated(event)
      assertEquals(checked.draft, standalone.draft)
      assertEquals(checked.shouldValidate, true)
    val validated = standalone.updated(syntheticNativeEvent(html, "blur", "", false))
    for isRequired <- List(true, false) do
      val translated = DateTimeInput(
        validated,
        identity[DateTimeInput.Event],
        "standalone",
        isRequired = isRequired
      ).render
      assert(translated.contains("aria-invalid=\"true\""), translated)
      assert(translated.contains("aria-describedby=\"standalone-error\""), translated)
      assert(translated.contains("role=\"alert\""), translated)
      assert(translated.contains("Informe uma data e um horário válidos"), translated)
      assert(!translated.contains("Este campo é obrigatório"), translated)
    assertEquals(
      validated.updated(syntheticNativeEvent(html, "keyup", "", false, "Backspace")).draft,
      DateTimeDraft.empty
    )
    val resetChecked = validated.reset().updated(syntheticNativeEvent(html, "blur", "", false))
    assertEquals(resetChecked.draft, DateTimeDraft.empty)
    assertEquals(resetChecked.shouldValidate, true)
    for isRequired <- List(true, false) do
      val resetHtml = DateTimeInput(
        resetChecked,
        identity[DateTimeInput.Event],
        "standalone",
        isRequired = isRequired
      )
      assertEquals(nativeValue(resetHtml), Some[Any](""))
      val rendered = resetHtml.render
      assertEquals(rendered.contains("aria-invalid=\"true\""), isRequired, rendered)
      assertEquals(rendered.contains("aria-describedby=\"standalone-error\""), isRequired, rendered)
      assertEquals(rendered.contains("Este campo é obrigatório"), isRequired, rendered)
      assert(!rendered.contains("Informe uma data e um horário válidos"), rendered)

  test("reset restores a schema default over a retained invalid date-time"):
    val derived = FormSchema.fromProduct[Slot]
    given FormSchema[Slot] = new FormSchema.Impl[Slot](
      SchemaForm(
        derived.form.entity.copy(fields =
          derived.form.entity.fields.updated(
            "startsAt",
            FieldDef.DateTime(required = true, default = Some(afternoon.toEpochMilli))
          )
        )
      ),
      summon[Decoder[Slot]],
      MarcelValidator.none[Slot]
    )
    val stored = SaveSlot.form.setDraft(startsAtPath, "2026-02-30T14:30")
    val html = control(stored, startsAtPath)
    val validated =
      stored.setDateTimeInput(startsAtPath, syntheticNativeEvent(html, "blur", "", false))
    assertEquals(validated.valueOf(startsAtPath), "2026-02-30T14:30")
    assertEquals(validated.errorsOf(startsAtPath).map(_.code.value), List("INVALID_DATE_TIME"))
    val restored = validated.reset.setDateTimeInput(
      startsAtPath,
      syntheticNativeEvent(html, "keydown", "2026-06-18T14:30", false, "Enter")
    )
    assertEquals(restored.valueOf(startsAtPath), "2026-06-18T14:30")
    assertEquals(restored.errorsOf(startsAtPath), Nil)
    assertEquals(nativeValue(control(restored, startsAtPath)), Some[Any]("2026-06-18T14:30"))
    for effect <- List(
        restored.submit._2,
        restored.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2
      )
    do
      effect match
        case PageEffect.Command(_, args: Slot, _) => assertEquals(args, Slot(afternoon, None))
        case other => fail(s"Expected the default instant command, got $other")

  test("validating a retained invalid date-time checks only its field until submit"):
    val stored = SaveSlot.form.setDraft(endsAtPath, "2026-02-30T14:30")
    val validated = stored.setDateTimeInput(
      endsAtPath,
      syntheticNativeEvent(control(stored, endsAtPath), "keydown", "", false, "Enter")
    )
    assertEquals(validated.errorsOf(endsAtPath).map(_.code.value), List("INVALID_DATE_TIME"))
    assertEquals(validated.errorsOf(startsAtPath), Nil)
    for (submitted, effect) <- List(
        validated.submit,
        validated.submit(None, TypedDb.detached[Nothing](Map.empty), ())
      )
    do
      assertEquals(effect, PageEffect.None)
      assertEquals(
        submitted.errorsOf(startsAtPath).map(_.code.value),
        List("REQUIRED_FIELD_MISSING")
      )
      assertEquals(submitted.errorsOf(endsAtPath).map(_.code.value), List("INVALID_DATE_TIME"))

  test("accepted spaced date-times bind the canonical native wire"):
    for path <- List(startsAtPath, endsAtPath) do
      val form = SaveSlot.form.setValue(_.startsAt, afternoon).setDraft(path, " 2026-06-18T14:30 ")
      assertEquals(form.valueOf(path), " 2026-06-18T14:30 ")
      assertEquals(nativeValue(control(form, path)), Some[Any]("2026-06-18T14:30"))
      for effect <- List(
          form.submit._2,
          form.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2
        )
      do
        effect match
          case PageEffect.Command(_, args: Slot, _) => assertEquals(args, slotAt(path, afternoon))
          case other => fail(s"Expected the spaced instant command, got $other")
    val standalone =
      DateTimeInput.State(DateTimeDraft.Raw(" 2026-06-18T14:30 "), shouldValidate = false)
    assertEquals(
      nativeValue(DateTimeInput(standalone, identity[DateTimeInput.Event], "standalone")),
      Some[Any]("2026-06-18T14:30")
    )

  test("validation of the same parsed instant retains real server rejection feedback"):
    for path <- List(startsAtPath, endsAtPath) do
      val form = SaveSlot.form.setValue(_.startsAt, afternoon).setDraft(path, " 2026-06-18T14:30 ")
      val (pending, effect) = form.submit
      val request = effect match
        case PageEffect.Command(_, args: Slot, Some(id)) =>
          assertEquals(args, slotAt(path, afternoon))
          id
        case other => fail(s"Expected actual submitted command, got $other")
      val rejected = pending.reject(
        request,
        List(
          OperationError.Field(
            path.name,
            "DATETIME_SERVER_REJECTED",
            TestMessages.text("Rejected date and time")
          )
        )
      )
      assertEquals(rejected.valueOf(path), " 2026-06-18T14:30 ")
      assertEquals(rejected.errorsOf(path).map(_.code.value), List("DATETIME_SERVER_REJECTED"))
      val rejectedControl = control(rejected, path).render
      assert(rejectedControl.contains("aria-invalid=\"true\""), rejectedControl)
      assert(renderedErrors(rejected, path).contains("Rejected date and time"))
      val html = control(rejected, path)
      for event <- List(
          syntheticNativeEvent(html, "blur", "2026-06-18T14:30", false),
          syntheticNativeEvent(html, "keydown", "2026-06-18T14:30", false, "Enter")
        )
      do
        val validated = rejected.setDateTimeInput(path, event)
        assertEquals(validated.valueOf(path), " 2026-06-18T14:30 ")
        assertEquals(validated.errorsOf(path), rejected.errorsOf(path))
        val rendered = control(validated, path).render
        assert(rendered.contains("aria-invalid=\"true\""), rendered)
        assert(rendered.contains(s"aria-describedby=\"${path.name}-error\""), rendered)
        val errors = renderedErrors(validated, path)
        assert(errors.contains("Rejected date and time"), errors)
        for retained <- List(
            validated.submit._2,
            validated.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2
          )
        do
          retained match
            case PageEffect.Command(_, args: Slot, _) => assertEquals(args, slotAt(path, afternoon))
            case other => fail(s"Expected retained instant command, got $other")
    val standalone =
      DateTimeInput.State(DateTimeDraft.Raw(" 2026-06-18T14:30 "), shouldValidate = true)
    val html = DateTimeInput(standalone, identity[DateTimeInput.Event], "standalone")
    for event <- List(
        syntheticNativeEvent(html, "blur", "2026-06-18T14:30", false),
        syntheticNativeEvent(html, "keydown", "2026-06-18T14:30", false, "Enter")
      )
    do
      val checked = standalone.updated(event)
      assertEquals(checked.draft, standalone.draft)
      assertEquals(checked.shouldValidate, true)
