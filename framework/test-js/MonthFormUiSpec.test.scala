package marcel.test

import io.circe.Decoder
import java.time.YearMonth
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages}
import marcel.ui.{FormUi, MonthInput}
import munit.FunSuite
import scala.scalajs.js
import snabbdom.VNode
import tyrian.runtime.Rendering
import tyrian.{Event as HtmlEvent, *}
import marcel.i18n.TestMessages

class MonthFormUiSpec extends FunSuite:
  final case class Months(requiredMonth: YearMonth, optionalMonth: Option[YearMonth])
      derives MarcelCodec

  object SaveMonths extends CommandSpec[Any, Unit, Months, Unit]:
    def access: AccessRule[Any, Unit, Months, Unit] = AccessRule.public[Any, Months]
    def validate(args: Months, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Months, db: TypedDb[Any]): List[EventDraft] = Nil

  override def beforeEach(context: BeforeEach): Unit =
    I18n.install(Messages.source)

  test("month parsing distinguishes absence, malformed text, and strict ISO months"):
    assertEquals(MonthInput.parse(""), Right(None))
    assertEquals(MonthInput.parse("2026-5"), Left(MonthDraftError.Invalid))
    assertEquals(MonthInput.parse("2026-13"), Left(MonthDraftError.Invalid))
    assertEquals(MonthInput.parse("2026-05"), Right(Some(YearMonth.of(2026, 5))))

  test("standalone month validation stays quiet while editing and announces errors"):
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map("Enter a valid month" -> CatalogEntry.Text("Informe um mês válido")),
          Map.empty
        )
      )
    )
    val draft = MonthDraft.fromRaw("2026-13")
    val editing = MonthInput[String](
      MonthInput.State(draft, shouldValidate = false),
      _.toString,
      elemId = "competence"
    ).render
    val validated = MonthInput[String](
      MonthInput.State(draft, shouldValidate = true),
      _.toString,
      elemId = "competence"
    ).render

    assert(!editing.contains("aria-invalid=\"true\""), editing)
    assert(!editing.contains("Informe um mês válido"), editing)
    assert(validated.contains("aria-invalid=\"true\""), validated)
    assert(validated.contains("aria-describedby=\"competence-error\""), validated)
    assert(validated.contains("role=\"alert\""), validated)
    assert(validated.contains("Informe um mês válido"), validated)

  test("standalone required and optional empty months remain distinct"):
    val requiredEmpty = MonthInput[String](
      MonthInput.State(MonthDraft.empty, shouldValidate = true),
      _.toString,
      elemId = "required-month",
      required = true
    ).render
    val optionalEmpty = MonthInput[String](
      MonthInput.State(MonthDraft.empty, shouldValidate = true),
      _.toString,
      elemId = "optional-month"
    ).render

    assert(requiredEmpty.contains("This field is required"), requiredEmpty)
    assert(!optionalEmpty.contains("aria-invalid=\"true\""), optionalEmpty)

  test("month blur validates only its field and keeps existing sibling errors"):
    val malformed = MonthInput.Event.Validated(MonthDraft.fromRaw("2026-13"))
    val blurred = SaveMonths.form.setMonthInput(_.optionalMonth, malformed)

    assertEquals(blurred.errorsOf(_.requiredMonth), Nil)
    assertEquals(blurred.errorsOf(_.optionalMonth).map(_.code.value), List("INVALID_MONTH"))
    assertEquals(blurred.submit._2, PageEffect.None)
    assertEquals(
      blurred.submit._1.errorsOf(_.requiredMonth).map(_.code.value),
      List("REQUIRED_FIELD_MISSING")
    )

    val (withRequiredError, _) = SaveMonths.form.submit
    val withBothErrors = withRequiredError.setMonthInput(_.optionalMonth, malformed)
    assertEquals(
      withBothErrors.errorsOf(_.requiredMonth).map(_.code.value),
      List("REQUIRED_FIELD_MISSING")
    )
    assertEquals(withBothErrors.errorsOf(_.optionalMonth).map(_.code.value), List("INVALID_MONTH"))

    val corrected = withBothErrors
      .setValue(_.requiredMonth, YearMonth.of(2026, 5))
      .setMonthInput(
        _.optionalMonth,
        MonthInput.Event.Validated(MonthDraft.fromRaw("2026-06"))
      )
    assertEquals(corrected.errorsOf(_.optionalMonth), Nil)
    corrected.submit._2 match
      case PageEffect.Command(_, args: Months, _) =>
        assertEquals(args, Months(YearMonth.of(2026, 5), Some(YearMonth.of(2026, 6))))
      case other => fail(s"expected command, got $other")

  test("fallback malformed text blocks submission without native bad-input evidence"):
    val editing = SaveMonths.form
      .setValue(_.requiredMonth, YearMonth.of(2026, 5))
      .setMonthInput(
        _.optionalMonth,
        MonthInput.Event.Edited(MonthDraft.fromRaw("2026-13"))
      )

    assertEquals(editing.errorsOf(_.optionalMonth), Nil)
    val (submitted, effect) = editing.submit
    assertEquals(effect, PageEffect.None)
    assertEquals(submitted.errorsOf(_.optionalMonth).map(_.code.value), List("INVALID_MONTH"))

  test("native invalid validation links the accessible month error"):
    val invalid = MonthInput.Event.Validated(MonthDraft.fromNative("", hasBadInput = true))
    val form = SaveMonths.form
      .setValue(_.requiredMonth, YearMonth.of(2026, 5))
      .setMonthInput(_.optionalMonth, invalid)
    val (submitted, effect) = form.submit
    val control = FormUi
      .month[String, Months](
        submitted,
        _.optionalMonth,
        onInput = _.toString
      )
      .render

    assertEquals(effect, PageEffect.None)
    assertEquals(submitted.errorsOf(_.optionalMonth).map(_.code.value), List("INVALID_MONTH"))
    assert(control.contains("aria-invalid=\"true\""), control)
    assert(control.contains("aria-describedby=\"optionalMonth-error\""), control)

  test("current bounds block command emission and corrected input emits YearMonth"):
    val min = YearMonth.of(2026, 6)
    val bounded = SaveMonths.form
      .withMonthBounds(_.requiredMonth, MonthBounds(min = Some(min)))
      .setValue(_.requiredMonth, min.minusMonths(1))
      .setValue(_.optionalMonth, Option.empty[YearMonth])
    val (rejected, noEffect) = bounded.submit

    assertEquals(noEffect, PageEffect.None)
    assertEquals(
      rejected.errorsOf(_.requiredMonth).map(_.code.value),
      List("MONTH_BEFORE_MINIMUM")
    )

    val (_, effect) = rejected
      .setMonthInput(
        _.requiredMonth,
        MonthInput.Event.Edited(MonthDraft.fromValue(Some(min)))
      )
      .submit
    effect match
      case PageEffect.Command(_, args: Months, _) => assertEquals(args, Months(min, None))
      case other => fail(s"expected command, got $other")

  test("rejection restores the pending month and retained bounds"):
    val month = YearMonth.of(2026, 5)
    val bounds = MonthBounds(min = Some(month), max = Some(month.plusMonths(1)))
    val initial = SaveMonths.form.clearOnConfirm
      .withMonthBounds(_.requiredMonth, bounds)
      .setValue(_.requiredMonth, month)
      .setValue(_.optionalMonth, Option.empty[YearMonth])
    val (submitted, effect) = initial.submit
    val reqId = effect match
      case PageEffect.Command(_, args: Months, Some(id)) =>
        assertEquals(args, Months(month, None))
        id
      case other => fail(s"expected initial command, got $other")
    val edited = submitted.setMonthInput(
      _.requiredMonth,
      MonthInput.Event.Edited(MonthDraft.fromNative("", hasBadInput = true))
    )
    val restored = edited.reject(
      reqId,
      List(OperationError.Form("REJECTED", TestMessages.text("Rejected")))
    )

    assertEquals(restored.valueOf(_.requiredMonth), month.toString)
    restored.submit._2 match
      case PageEffect.Command(_, args: Months, _) => assertEquals(args, Months(month, None))
      case other => fail(s"expected restored month command, got $other")
    val (outOfBounds, _) = restored.setValue(_.requiredMonth, month.minusMonths(1)).submit
    assertEquals(
      outOfBounds.errorsOf(_.requiredMonth).map(_.code.value),
      List("MONTH_BEFORE_MINIMUM")
    )

  test("failure restores the pending month without native bad-input evidence"):
    val month = YearMonth.of(2026, 5)
    val initial = SaveMonths.form.clearOnConfirm
      .setValue(_.requiredMonth, month)
      .setValue(_.optionalMonth, Option.empty[YearMonth])
    val (submitted, effect) = initial.submit
    val reqId = effect match
      case PageEffect.Command(_, args: Months, Some(id)) =>
        assertEquals(args, Months(month, None))
        id
      case other => fail(s"expected initial command, got $other")
    val edited = submitted.setMonthInput(
      _.requiredMonth,
      MonthInput.Event.Edited(MonthDraft.fromNative("", hasBadInput = true))
    )
    val restored = edited.fail(
      reqId,
      message = TestMessages.text("Offline")
    )

    assertEquals(restored.valueOf(_.requiredMonth), month.toString)
    restored.submit._2 match
      case PageEffect.Command(_, args: Months, _) => assertEquals(args, Months(month, None))
      case other => fail(s"expected restored month command, got $other")

class MonthNativeBindingSpec extends FunSuite:
  final case class Months(requiredMonth: YearMonth, optionalMonth: Option[YearMonth], title: String)
      derives MarcelCodec
  private val derived = FormSchema.fromProduct[Months]
  given FormSchema[Months] = new FormSchema.Impl[Months](
    derived.form,
    summon[Decoder[Months]],
    new MarcelValidator[Months]:
      def validate(value: Months): List[ValidationError] =
        if value.optionalMonth.contains(YearMonth.of(2026, 9)) then
          List(ValidationError.Field("optionalMonth", ValidationCode.InvalidMonth))
        else Nil
  )
  object Save extends CommandSpec[Any, Unit, Months, Unit]:
    def access: AccessRule[Any, Unit, Months, Unit] = AccessRule.public[Any, Months]
    def validate(args: Months, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Months, db: TypedDb[Any]): List[EventDraft] = Nil
  private val optional: FormPath[Months, YearMonth | Option[YearMonth]] = FormPath("optionalMonth")
  private val required: FormPath[Months, YearMonth | Option[YearMonth]] = FormPath("requiredMonth")
  private val month = YearMonth.of(2026, 5)
  private def initial = Save.form.setValue(_.requiredMonth, month).setValue(_.title, "Proof")
  private def argsWith(
      path: FormPath[Months, YearMonth | Option[YearMonth]],
      entered: YearMonth
  ): Months =
    if path == optional then Months(month, Some(entered), "Proof")
    else Months(entered, None, "Proof")
  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)
  private def control(
      form: CommandFormHandle[?, ?, Months],
      path: FormPath[Months, YearMonth | Option[YearMonth]] = optional
  ): Html[MonthInput.Event] =
    FormUi.monthPath[MonthInput.Event, Months](form, path, onInput = identity)
  // Native validity and browser ordering require a real browser.
  private def observe(
      html: Html[MonthInput.Event],
      name: String,
      raw: String,
      hasBadInput: Boolean,
      key: String = ""
  ): MonthInput.Event =
    def handler(
        element: Elem[MonthInput.Event]
    ): Option[HtmlEvent[Tyrian.Event, MonthInput.Event]] = element match
      case tag: Tag[MonthInput.Event] =>
        tag.attributes
          .collectFirst {
            case event: HtmlEvent[Tyrian.Event, MonthInput.Event] @unchecked
                if event.name == name =>
              event
          }
          .orElse(tag.children.iterator.flatMap(handler).nextOption())
      case _ => None
    val target =
      js.Dynamic.literal(value = raw, validity = js.Dynamic.literal(badInput = hasBadInput))
    target.updateDynamic("type")("month")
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
    handler(html).getOrElse(fail(s"Month must bind $name")).msg(event)
  private def native(html: Html[MonthInput.Event]): VNode.Element =
    def find(node: VNode): Option[VNode.Element] = node match
      case element: VNode.Element if element.sel == "input" => Some(element)
      case element: VNode.Element => element.children.iterator.flatMap(find).nextOption()
      case _ => None
    find(Rendering.toVNode(html, (_: MonthInput.Event) => (), _ => MonthInput.Event.Ignored))
      .getOrElse(fail("Expected native input"))

  test("real rendered handlers capture native partial before both canonical submits"):
    for path <- List(required, optional) do
      val base = initial
      val html = control(base, path)
      val edit = observe(html, "keyup", "", true, "5")
      val editing = base.setMonthInput(path, edit)
      assertEquals(editing.errorsOf(path), Nil)
      val entered = editing.setMonthInput(path, observe(html, "keydown", "", true, "Enter"))
      assertEquals(entered.errorsOf(path).map(_.code.value), List("INVALID_MONTH"))
      assertEquals(entered.submit._2, PageEffect.None)
      assertEquals(
        entered.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2,
        PageEffect.None
      )
      val corrected = entered.setMonthInput(path, observe(html, "input", "2026-06", false))
      corrected.submit._2 match
        case PageEffect.Command(_, args: Months, _) =>
          assertEquals(args, argsWith(path, YearMonth.of(2026, 6)))
        case other => fail(s"Expected exact command, got $other")

  test("keyup clear removes native evidence without changing the empty wire"):
    val html = control(initial)
    val invalid = initial.setMonthInput(optional, observe(html, "blur", "", true))
    val cleared = invalid.setMonthInput(optional, observe(html, "keyup", "", false, "Backspace"))
    assertEquals(cleared.parse, Right(Months(month, None, "Proof")))
    assertEquals(cleared.errorsOf(optional), Nil)

  test("unchanged external feedback survives blur with an unrelated required field missing"):
    val error = ValidationError.Field("optionalMonth", ValidationCode.InvalidMonth)
    val rejected =
      initial.setValue(_.optionalMonth, Some(month)).withErrors(List(error)).setDraft(_.title, "")
    val unchanged =
      rejected.setMonthInput(optional, observe(control(rejected), "blur", month.toString, false))
    assertEquals(unchanged.errorsOf(optional), List(error))
    assertEquals(
      unchanged.parse.left.toOption.toList.flatten.collect {
        case ValidationError.Field(field, _, _) => field
      },
      List("title")
    )

  test("blur checks local rules and submit owns record validation"):
    val value = initial.setValue(_.optionalMonth, Some(YearMonth.of(2026, 9)))
    val blurred = value.setMonthInput(optional, observe(control(value), "blur", "2026-09", false))
    assertEquals(blurred.errorsOf(optional), Nil)
    val submitted = blurred.submit._1
    assertEquals(submitted.errorsOf(optional).map(_.code.value), List("INVALID_MONTH"))
    val missingOther = submitted.setDraft(_.title, "")
    val observed =
      missingOther.setMonthInput(optional, observe(control(missingOther), "blur", "2026-09", false))
    assertEquals(observed.errorsOf(optional).map(_.code.value), List("INVALID_MONTH"))
    val corrected =
      observed.setMonthInput(optional, observe(control(observed), "input", "2026-10", false))
    assertEquals(corrected.errorsOf(optional), Nil)

  test("reset and explicit same-wire replacement reach the actual native binding"):
    val base = initial
    val partial = base.setMonthInput(optional, observe(control(base), "keyup", "", true, "5"))
    assertEquals(native(control(base)).data.key, native(control(partial)).data.key)
    val other = partial.setDraft(_.title, "Changed")
    assertEquals(native(control(partial)).data.key, native(control(other)).data.key)
    val reset = partial.reset.setValue(_.requiredMonth, month).setValue(_.title, "Proof")
    assert(native(control(base)).data.key != native(control(reset)).data.key)
    assertEquals(
      native(control(base)).data.props.get("value"),
      native(control(reset)).data.props.get("value")
    )
    val twice = reset.reset.setValue(_.requiredMonth, month).setValue(_.title, "Proof")
    assert(native(control(reset)).data.key != native(control(twice)).data.key)
    val replacement = twice.setValue(_.optionalMonth, Option.empty[YearMonth])
    assert(native(control(twice)).data.key != native(control(replacement)).data.key)
    assertEquals(replacement.parse, Right(Months(month, None, "Proof")))

  test("old rendered callbacks apply to the current owner without discarding live input"):
    val html = control(initial)
    val ignored = observe(html, "keydown", "", false, "ArrowLeft")
    val entered = initial.setValue(_.optionalMonth, Some(month))
    assertEquals(entered.setMonthInput(optional, ignored), entered)
    val reset = entered.reset.setValue(_.requiredMonth, month).setValue(_.title, "Proof")
    val live = reset.setMonthInput(optional, observe(html, "input", "2026-06", false))
    assertEquals(live.parse, Right(Months(month, Some(YearMonth.of(2026, 6)), "Proof")))

  test("local schema constraints still report when another required field is missing"):
    val schema = new FormSchema.Impl[Months](
      SchemaForm(
        derived.form.entity.copy(fieldConstraints =
          derived.form.entity.fieldConstraints.updated(
            "optionalMonth",
            List(FieldConstraint.YearMonth, FieldConstraint.MaxLength(6))
          )
        )
      ),
      summon[Decoder[Months]],
      MarcelValidator.none[Months]
    )
    val form = Save
      .form(using schema)
      .setValue(_.requiredMonth, month)
      .setValue(_.optionalMonth, Some(month))
      .setDraft(_.title, "")
    val html =
      FormUi.monthPath[MonthInput.Event, Months](form, optional, onInput = identity)(using schema)
    val observed =
      form.setMonthInput(optional, observe(html, "blur", month.toString, false))(using schema)
    assertEquals(observed.errorsOf(optional).map(_.code), List(ValidationCode.MaxLength))

  test("pending restoration replaces native state and stale replies change nothing"):
    val base = initial.clearOnConfirm.setValue(_.optionalMonth, Some(YearMonth.of(2026, 6)))
    val (submitted, effect) = base.submit
    val request = effect match
      case PageEffect.Command(_, args: Months, Some(request)) =>
        assertEquals(args, Months(month, Some(YearMonth.of(2026, 6)), "Proof"))
        request
      case other => fail(s"Expected pending command, got $other")
    assert(native(control(base)).data.key != native(control(submitted)).data.key)
    val stale = ClientReqId.fresh()
    assertEquals(submitted.fail(stale), submitted)
    assertEquals(submitted.reject(stale, Nil), submitted)
    assertEquals(submitted.confirm(stale), submitted)
    for restored <- List(submitted.reject(request, Nil), submitted.fail(request)) do
      assertEquals(restored.parse, Right(Months(month, Some(YearMonth.of(2026, 6)), "Proof")))
      assert(native(control(submitted)).data.key != native(control(restored)).data.key)

  test("standalone updates and explicit resets use the current owner"):
    val html = MonthInput(MonthInput.State.empty, identity[MonthInput.Event], "standalone")
    val invalid = MonthInput.State.empty.updated(observe(html, "keyup", "", true, "5"))
    assertEquals(invalid.draft.parse(), Left(MonthDraftError.Invalid))
    val validated = invalid.updated(observe(html, "keydown", "", true, "Enter"))
    assertEquals(validated.shouldValidate, true)
    assertEquals(validated.updated(observe(html, "keydown", "", false, "ArrowLeft")), validated)
    val reset = validated.reset(Some(month))
    assertEquals(reset.draft.parse(), Right(Some(month)))
    assertEquals(reset.shouldValidate, false)
    assert(
      native(html).data.key != native(
        MonthInput(reset, identity[MonthInput.Event], "standalone")
      ).data.key
    )

  test("schema default is rendered, explicit clear stays absent, and reset restores it"):
    val defaultMonth = YearMonth.of(2026, 6)
    val schema = new FormSchema.Impl[Months](
      SchemaForm(
        derived.form.entity.copy(fields =
          derived.form.entity.fields.updated(
            "optionalMonth",
            FieldDef.Str(required = false, default = Some(defaultMonth.toString))
          )
        )
      ),
      summon[Decoder[Months]],
      MarcelValidator.none[Months]
    )
    def monthControl(form: CommandFormHandle[?, ?, Months]): Html[MonthInput.Event] =
      FormUi.monthPath[MonthInput.Event, Months](form, optional, onInput = identity)(using schema)
    val form = Save.form(using schema).setValue(_.requiredMonth, month).setValue(_.title, "Proof")
    assertEquals(native(monthControl(form)).data.props.get("value"), Some[Any]("2026-06"))
    assertEquals(form.parse(using schema), Right(Months(month, Some(defaultMonth), "Proof")))
    val partial =
      form.setMonthInput(optional, observe(monthControl(form), "keyup", "", true, "5"))(using
        schema
      )
    assertEquals(partial.submit(using schema)._2, PageEffect.None)
    val restored = partial.reset.setValue(_.requiredMonth, month).setValue(_.title, "Proof")
    assertEquals(native(monthControl(restored)).data.props.get("value"), Some[Any]("2026-06"))
    assertEquals(restored.parse(using schema), Right(Months(month, Some(defaultMonth), "Proof")))
    val cleared = restored.setMonthInput(
      optional,
      observe(monthControl(restored), "keyup", "", false, "Backspace")
    )(using schema)
    assertEquals(cleared.parse(using schema), Right(Months(month, None, "Proof")))
    assertEquals(native(monthControl(cleared)).data.props.get("value"), Some[Any](""))

  test("accepted raw months project canonical native wire before both submits and bounds"):
    val june = YearMonth.of(2026, 6)
    for path <- List(required, optional) do
      val form = initial.setDraft(path, " 2026-06 ")
      assertEquals(form.valueOf(path), " 2026-06 ")
      assertEquals(native(control(form, path)).data.props.get("value"), Some[Any]("2026-06"))
      for effect <- List(
          form.submit._2,
          form.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2
        )
      do
        effect match
          case PageEffect.Command(_, args: Months, _) => assertEquals(args, argsWith(path, june))
          case other => fail(s"Expected canonical month command, got $other")
      val bounded = form.withMonthBounds(path, MonthBounds(min = Some(june.plusMonths(1))))
      assertEquals(native(control(bounded, path)).data.props.get("value"), Some[Any]("2026-06"))
      for (submitted, effect) <- List(
          bounded.submit,
          bounded.submit(None, TypedDb.detached[Nothing](Map.empty), ())
        )
      do
        assertEquals(effect, PageEffect.None)
        assertEquals(submitted.errorsOf(path).map(_.code.value), List("MONTH_BEFORE_MINIMUM"))
      val blurred =
        bounded.setMonthInput(path, observe(control(bounded, path), "blur", "2026-06", false))
      assertEquals(blurred.valueOf(path), " 2026-06 ")
      assertEquals(blurred.errorsOf(path).map(_.code.value), List("MONTH_BEFORE_MINIMUM"))
    val standalone = MonthInput.State(MonthDraft.Raw(" 2026-06 "), shouldValidate = false)
    val standaloneHtml = MonthInput(standalone, identity[MonthInput.Event], "standalone")
    assertEquals(native(standaloneHtml).data.props.get("value"), Some[Any]("2026-06"))

  test("validation retains invalid months the native control reports as empty"):
    for path <- List(required, optional) do
      val rejected = initial.setDraft(path, "2026-13")
      val enter = observe(control(rejected, path), "keydown", "", false, "Enter")
      val validated = rejected.setMonthInput(path, enter)
      assertEquals(validated.valueOf(path), "2026-13")
      assertEquals(validated.errorsOf(path).map(_.code.value), List("INVALID_MONTH"))
      assertEquals(validated.submit._2, PageEffect.None)
      assertEquals(
        validated.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2,
        PageEffect.None
      )
      val html = control(validated, path)
      val rendered = html.render
      assert(rendered.contains("aria-invalid=\"true\""), rendered)
      assert(rendered.contains(s"aria-describedby=\"${path.name}-error\""), rendered)
      validated.setMonthInput(path, observe(html, "input", "2026-06", false)).submit._2 match
        case PageEffect.Command(_, args: Months, _) =>
          assertEquals(args, argsWith(path, YearMonth.of(2026, 6)))
        case other => fail(s"Expected corrected month command, got $other")
      val cleared = validated.setMonthInput(path, observe(html, "keyup", "", false, "Backspace"))
      assertEquals(cleared.valueOf(path), "")
      assertEquals(cleared.errorsOf(path), Nil)
      val recheckedEmpty =
        cleared.setMonthInput(path, observe(control(cleared, path), "blur", "", false))
      assertEquals(recheckedEmpty.valueOf(path), "")
      assertEquals(
        recheckedEmpty.errorsOf(path).map(_.code.value),
        if path == required then List("REQUIRED_FIELD_MISSING") else Nil
      )
      for current <- List(validated.reset, validated.setDraft(path, "")) do
        val checked = current.setMonthInput(path, MonthInput.Event.Validated(MonthDraft.empty))
        assertEquals(checked.valueOf(path), "")
      val nativeBad = validated.setMonthInput(path, observe(html, "blur", "", true))
      assertEquals(nativeBad.valueOf(path), "")
      assertEquals(native(control(nativeBad, path)).data.props.get("value"), None)
      val checkedBad =
        nativeBad.setMonthInput(path, observe(control(nativeBad, path), "blur", "", false))
      assertEquals(
        checkedBad.parse.left.toOption.toList.flatten.map(_.code.value),
        List("INVALID_MONTH")
      )
      assertEquals(native(control(checkedBad, path)).data.props.get("value"), None)
      val edited = checkedBad.setMonthInput(
        path,
        observe(control(checkedBad, path), "keyup", "", false, "Backspace")
      )
      assertEquals(edited.errorsOf(path), Nil)
    val rejected = MonthInput.State(MonthDraft.Raw("2026-13"), shouldValidate = false)
    val html = MonthInput(rejected, identity[MonthInput.Event], "standalone")
    val validated = rejected.updated(observe(html, "blur", "", false))
    assertEquals(validated.draft, rejected.draft)
    assertEquals(validated.shouldValidate, true)
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map("Enter a valid month" -> CatalogEntry.Text("Informe um mês válido")),
          Map.empty
        )
      )
    )
    val translated = MonthInput(validated, identity[MonthInput.Event], "standalone").render
    assert(translated.contains("aria-invalid=\"true\""), translated)
    assert(translated.contains("aria-describedby=\"standalone-error\""), translated)
    assert(translated.contains("role=\"alert\""), translated)
    assert(translated.contains("Informe um mês válido"), translated)
    I18n.install(Messages.source)
    assertEquals(
      validated.updated(observe(html, "keyup", "", false, "Backspace")).draft,
      MonthDraft.empty
    )
    assertEquals(
      validated.reset().updated(observe(html, "blur", "", false)).draft,
      MonthDraft.empty
    )
    assertEquals(
      validated.reset(Some(month)).updated(MonthInput.Event.Ignored).draft.parse(),
      Right(Some(month))
    )
    val nativeBad = rejected.updated(observe(html, "blur", "", true))
    assertEquals(nativeBad.draft, MonthDraft.NativeBadInput)
    val checkedBad = nativeBad.updated(observe(html, "blur", "", false))
    assertEquals(checkedBad.draft, MonthDraft.NativeBadInput)
    assertEquals(
      checkedBad.updated(observe(html, "keyup", "", false, "Backspace")).draft,
      MonthDraft.empty
    )

  test("validation of the same parsed month retains real server rejection feedback"):
    for path <- List(required, optional) do
      val (pending, effect) = initial.setDraft(path, " 2026-06 ").submit
      val request = effect match
        case PageEffect.Command(_, args: Months, Some(id)) =>
          assertEquals(args, argsWith(path, YearMonth.of(2026, 6)))
          id
        case other => fail(s"Expected actual submitted command, got $other")
      val rejected = pending.reject(
        request,
        List(
          OperationError.Field(
            path.name,
            "SERVER_MONTH_REJECTED",
            TestMessages.text("Rejected month")
          )
        )
      )
      assertEquals(rejected.valueOf(path), " 2026-06 ")
      assertEquals(rejected.errorsOf(path).map(_.code.value), List("SERVER_MONTH_REJECTED"))
      val html = control(rejected, path)
      assertEquals(native(html).data.props.get("value"), Some[Any]("2026-06"))
      for event <- List(
          observe(html, "blur", "2026-06", false),
          observe(html, "keydown", "2026-06", false, "Enter")
        )
      do
        val validated = rejected.setMonthInput(path, event)
        assertEquals(validated.valueOf(path), " 2026-06 ")
        assertEquals(validated.errorsOf(path), rejected.errorsOf(path))
        for retained <- List(
            validated.submit._2,
            validated.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2
          )
        do
          retained match
            case PageEffect.Command(_, args: Months, _) =>
              assertEquals(args, argsWith(path, YearMonth.of(2026, 6)))
            case other => fail(s"Expected retained month command, got $other")
    val standalone = MonthInput.State(MonthDraft.Raw(" 2026-06 "), shouldValidate = true)
    val html = MonthInput(standalone, identity[MonthInput.Event], "standalone")
    val checked = standalone.updated(observe(html, "blur", "2026-06", false))
    assertEquals(checked.draft, standalone.draft)
    assertEquals(checked.shouldValidate, true)
