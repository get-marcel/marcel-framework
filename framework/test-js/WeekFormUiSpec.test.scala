package marcel.test

import io.circe.Decoder
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages}
import marcel.ui.{FormUi, WeekInput}
import munit.FunSuite
import scala.scalajs.js
import snabbdom.VNode
import tyrian.runtime.Rendering
import tyrian.{Event as HtmlEvent, *}
import marcel.i18n.TestMessages

class WeekFormUiSpec extends FunSuite:
  final case class Weeks(requiredWeek: YearWeek, optionalWeek: Option[YearWeek], title: String)
      derives MarcelCodec
  private val derived = FormSchema.fromProduct[Weeks]
  given FormSchema[Weeks] = new FormSchema.Impl[Weeks](
    derived.form,
    summon[Decoder[Weeks]],
    new MarcelValidator[Weeks]:
      def validate(value: Weeks): List[ValidationError] =
        if value.optionalWeek.contains(YearWeek.unsafe("2026-W09")) then
          List(ValidationError.Field("optionalWeek", ValidationCode.InvalidWeek))
        else Nil
  )
  object Save extends CommandSpec[Any, Unit, Weeks, Unit]:
    def access: AccessRule[Any, Unit, Weeks, Unit] = AccessRule.public[Any, Weeks]
    def validate(args: Weeks, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Weeks, db: TypedDb[Any]): List[EventDraft] = Nil
  private val optional: FormPath[Weeks, YearWeek | Option[YearWeek]] = FormPath("optionalWeek")
  private val required: FormPath[Weeks, YearWeek | Option[YearWeek]] = FormPath("requiredWeek")
  private val week = YearWeek.unsafe("2026-W01")
  private def initial = Save.form.setValue(_.requiredWeek, week).setValue(_.title, "Proof")
  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)
  private def control(
      form: CommandFormHandle[?, ?, Weeks],
      path: FormPath[Weeks, YearWeek | Option[YearWeek]] = optional
  ): Html[WeekInput.Event] =
    FormUi.weekPath[WeekInput.Event, Weeks](form, path, onInput = identity)
  // Native validity and browser ordering require a real browser.
  private def observe(
      html: Html[WeekInput.Event],
      name: String,
      raw: String,
      hasBadInput: Boolean,
      key: String = ""
  ): WeekInput.Event =
    def handler(
        element: Elem[WeekInput.Event]
    ): Option[HtmlEvent[Tyrian.Event, WeekInput.Event]] = element match
      case tag: Tag[WeekInput.Event] =>
        tag.attributes
          .collectFirst {
            case event: HtmlEvent[Tyrian.Event, WeekInput.Event] @unchecked if event.name == name =>
              event
          }
          .orElse(tag.children.iterator.flatMap(handler).nextOption())
      case _ => None
    val target =
      js.Dynamic.literal(value = raw, validity = js.Dynamic.literal(badInput = hasBadInput))
    target.updateDynamic("type")("week")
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
    handler(html).getOrElse(fail(s"Week must bind $name")).msg(event)
  private def native(html: Html[WeekInput.Event]): VNode.Element =
    def find(node: VNode): Option[VNode.Element] = node match
      case element: VNode.Element if element.sel == "input" => Some(element)
      case element: VNode.Element => element.children.iterator.flatMap(find).nextOption()
      case _ => None
    find(Rendering.toVNode(html, (_: WeekInput.Event) => (), _ => WeekInput.Event.Ignored))
      .getOrElse(fail("Expected native input"))

  test("real rendered handlers capture native partial before both canonical submits"):
    for path <- List(required, optional) do
      val base = initial
      val html = control(base, path)
      val edit = observe(html, "keyup", "", true, "5")
      val editing = base.setWeekInput(path, edit)
      assertEquals(editing.errorsOf(path), Nil)
      val entered = editing.setWeekInput(path, observe(html, "keydown", "", true, "Enter"))
      assertEquals(entered.errorsOf(path).map(_.code.value), List("INVALID_WEEK"))
      assertEquals(entered.submit._2, PageEffect.None)
      assertEquals(
        entered.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2,
        PageEffect.None
      )
      val corrected = entered.setWeekInput(path, observe(html, "input", "2026-W02", false))
      corrected.submit._2 match
        case PageEffect.Command(_, args: Weeks, _) =>
          assertEquals(
            args,
            if path == optional then Weeks(week, Some(YearWeek.unsafe("2026-W02")), "Proof")
            else Weeks(YearWeek.unsafe("2026-W02"), None, "Proof")
          )
        case other => fail(s"Expected exact command, got $other")

  test("keyup clear removes native evidence without changing the empty wire"):
    val html = control(initial)
    val invalid = initial.setWeekInput(optional, observe(html, "blur", "", true))
    val cleared = invalid.setWeekInput(optional, observe(html, "keyup", "", false, "Backspace"))
    assertEquals(cleared.parse, Right(Weeks(week, None, "Proof")))
    assertEquals(cleared.errorsOf(optional), Nil)

  test("unchanged external feedback survives blur with an unrelated required field missing"):
    val error = ValidationError.Field("optionalWeek", ValidationCode.InvalidWeek)
    val rejected =
      initial.setValue(_.optionalWeek, Some(week)).withErrors(List(error)).setDraft(_.title, "")
    val unchanged =
      rejected.setWeekInput(optional, observe(control(rejected), "blur", week.toString, false))
    assertEquals(unchanged.errorsOf(optional), List(error))
    assertEquals(
      unchanged.parse.left.toOption.toList.flatten.collect {
        case ValidationError.Field(field, _, _) => field
      },
      List("title")
    )

  test("blur checks local rules and submit owns record validation"):
    val value = initial.setValue(_.optionalWeek, Some(YearWeek.unsafe("2026-W09")))
    val blurred = value.setWeekInput(optional, observe(control(value), "blur", "2026-W09", false))
    assertEquals(blurred.errorsOf(optional), Nil)
    val submitted = blurred.submit._1
    assertEquals(submitted.errorsOf(optional).map(_.code.value), List("INVALID_WEEK"))
    val missingOther = submitted.setDraft(_.title, "")
    val observed =
      missingOther.setWeekInput(optional, observe(control(missingOther), "blur", "2026-W09", false))
    assertEquals(observed.errorsOf(optional).map(_.code.value), List("INVALID_WEEK"))
    val corrected =
      observed.setWeekInput(optional, observe(control(observed), "input", "2026-W10", false))
    assertEquals(corrected.errorsOf(optional), Nil)

  test("reset and explicit same-wire replacement reach the actual native binding"):
    val base = initial
    val partial = base.setWeekInput(optional, observe(control(base), "keyup", "", true, "5"))
    assertEquals(native(control(base)).data.key, native(control(partial)).data.key)
    val other = partial.setDraft(_.title, "Changed")
    assertEquals(native(control(partial)).data.key, native(control(other)).data.key)
    val reset = partial.reset.setValue(_.requiredWeek, week).setValue(_.title, "Proof")
    assert(native(control(base)).data.key != native(control(reset)).data.key)
    assertEquals(
      native(control(base)).data.props.get("value"),
      native(control(reset)).data.props.get("value")
    )
    val twice = reset.reset.setValue(_.requiredWeek, week).setValue(_.title, "Proof")
    assert(native(control(reset)).data.key != native(control(twice)).data.key)
    val replacement = twice.setValue(_.optionalWeek, Option.empty[YearWeek])
    assert(native(control(twice)).data.key != native(control(replacement)).data.key)
    assertEquals(replacement.parse, Right(Weeks(week, None, "Proof")))

  test("old rendered callbacks apply to the current owner without discarding live input"):
    val html = control(initial)
    val ignored = observe(html, "keydown", "", false, "ArrowLeft")
    val entered = initial.setValue(_.optionalWeek, Some(week))
    assertEquals(entered.setWeekInput(optional, ignored), entered)
    val reset = entered.reset.setValue(_.requiredWeek, week).setValue(_.title, "Proof")
    val live = reset.setWeekInput(optional, observe(html, "input", "2026-W02", false))
    assertEquals(live.parse, Right(Weeks(week, Some(YearWeek.unsafe("2026-W02")), "Proof")))

  test("local schema constraints still report when another required field is missing"):
    val schema = new FormSchema.Impl[Weeks](
      SchemaForm(
        derived.form.entity.copy(fieldConstraints =
          derived.form.entity.fieldConstraints.updated(
            "optionalWeek",
            List(FieldConstraint.YearWeek, FieldConstraint.MaxLength(6))
          )
        )
      ),
      summon[Decoder[Weeks]],
      MarcelValidator.none[Weeks]
    )
    val form = Save
      .form(using schema)
      .setValue(_.requiredWeek, week)
      .setValue(_.optionalWeek, Some(week))
      .setDraft(_.title, "")
    val html =
      FormUi.weekPath[WeekInput.Event, Weeks](form, optional, onInput = identity)(using schema)
    val observed =
      form.setWeekInput(optional, observe(html, "blur", week.toString, false))(using schema)
    assertEquals(observed.errorsOf(optional).map(_.code), List(ValidationCode.MaxLength))

  test("pending restoration replaces native state and stale replies change nothing"):
    val base = initial.clearOnConfirm.setValue(_.optionalWeek, Some(YearWeek.unsafe("2026-W02")))
    val (submitted, effect) = base.submit
    val request = effect match
      case PageEffect.Command(_, args: Weeks, Some(request)) =>
        assertEquals(args, Weeks(week, Some(YearWeek.unsafe("2026-W02")), "Proof"))
        request
      case other => fail(s"Expected pending command, got $other")
    assert(native(control(base)).data.key != native(control(submitted)).data.key)
    val stale = ClientReqId.fresh()
    assertEquals(submitted.fail(stale), submitted)
    assertEquals(submitted.reject(stale, Nil), submitted)
    assertEquals(submitted.confirm(stale), submitted)
    for restored <- List(submitted.reject(request, Nil), submitted.fail(request)) do
      assertEquals(restored.parse, Right(Weeks(week, Some(YearWeek.unsafe("2026-W02")), "Proof")))
      assert(native(control(submitted)).data.key != native(control(restored)).data.key)

  test("standalone updates and explicit resets use the current owner"):
    val html = WeekInput(WeekInput.State.empty, identity[WeekInput.Event], "standalone")
    val invalid = WeekInput.State.empty.updated(observe(html, "keyup", "", true, "5"))
    assertEquals(invalid.draft.parse(), Left(YearWeekError.Invalid))
    val validated = invalid.updated(observe(html, "keydown", "", true, "Enter"))
    assertEquals(validated.shouldValidate, true)
    assertEquals(validated.updated(observe(html, "keydown", "", false, "ArrowLeft")), validated)
    val reset = validated.reset(Some(week))
    assertEquals(reset.draft.parse(), Right(Some(week)))
    assertEquals(reset.shouldValidate, false)
    assert(
      native(html).data.key != native(
        WeekInput(reset, identity[WeekInput.Event], "standalone")
      ).data.key
    )

  test("schema default is rendered, explicit clear stays absent, and reset restores it"):
    val defaultWeek = YearWeek.unsafe("2026-W02")
    val schema = new FormSchema.Impl[Weeks](
      SchemaForm(
        derived.form.entity.copy(fields =
          derived.form.entity.fields.updated(
            "optionalWeek",
            FieldDef.Str(required = false, default = Some(defaultWeek.toString))
          )
        )
      ),
      summon[Decoder[Weeks]],
      MarcelValidator.none[Weeks]
    )
    def weekControl(form: CommandFormHandle[?, ?, Weeks]): Html[WeekInput.Event] =
      FormUi.weekPath[WeekInput.Event, Weeks](form, optional, onInput = identity)(using schema)
    val form = Save.form(using schema).setValue(_.requiredWeek, week).setValue(_.title, "Proof")
    assertEquals(native(weekControl(form)).data.props.get("value"), Some[Any]("2026-W02"))
    assertEquals(form.parse(using schema), Right(Weeks(week, Some(defaultWeek), "Proof")))
    val partial =
      form.setWeekInput(optional, observe(weekControl(form), "keyup", "", true, "5"))(using
        schema
      )
    assertEquals(partial.submit(using schema)._2, PageEffect.None)
    val restored = partial.reset.setValue(_.requiredWeek, week).setValue(_.title, "Proof")
    assertEquals(native(weekControl(restored)).data.props.get("value"), Some[Any]("2026-W02"))
    assertEquals(restored.parse(using schema), Right(Weeks(week, Some(defaultWeek), "Proof")))
    val cleared = restored.setWeekInput(
      optional,
      observe(weekControl(restored), "keyup", "", false, "Backspace")
    )(using schema)
    assertEquals(cleared.parse(using schema), Right(Weeks(week, None, "Proof")))
    assertEquals(native(weekControl(cleared)).data.props.get("value"), Some[Any](""))

  test("public parsing and standalone validation render translated linked errors"):
    assertEquals(WeekInput.parse(""), Right(None))
    assertEquals(WeekInput.parse("2021-W53"), Left(YearWeekError.Invalid))
    assertEquals(WeekInput.parse("2020-W53"), Right(Some(YearWeek.unsafe("2020-W53"))))
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map("Enter a valid week" -> CatalogEntry.Text("Informe uma semana válida")),
          Map.empty
        )
      )
    )
    val invalid = WeekInput.State(WeekDraft.NativeBadInput, shouldValidate = true)
    val html = WeekInput(invalid, identity[WeekInput.Event], "week").render
    assert(html.contains("aria-invalid=\"true\""), html)
    assert(html.contains("aria-describedby=\"week-error\""), html)
    assert(html.contains("role=\"alert\""), html)
    assert(html.contains("Informe uma semana válida"), html)
    val empty = WeekInput.State.empty.copy(shouldValidate = true)
    I18n.install(Messages.source)
    assert(
      WeekInput(empty, identity[WeekInput.Event], "week", isRequired = true).render
        .contains("This field is required")
    )
    assert(
      !WeekInput(empty, identity[WeekInput.Event], "week").render.contains("aria-invalid=\"true\"")
    )

  test("accepted raw weeks project canonical native wire before both submits"):
    for (raw, canonical) <- List(
        " 2026-W01 " -> "2026-W01",
        "00001-W01" -> "0001-W01",
        "10000-W01" -> "10000-W01"
      )
    do
      val form = initial.setDraft(_.optionalWeek, raw)
      assertEquals(form.valueOf(_.optionalWeek), raw)
      assertEquals(native(control(form)).data.props.get("value"), Some[Any](canonical))
      for effect <- List(
          form.submit._2,
          form.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2
        )
      do
        effect match
          case PageEffect.Command(_, args: Weeks, _) =>
            assertEquals(args.optionalWeek.map(_.toString), Some(canonical))
          case other => fail(s"Expected canonical week command, got $other")
    val invalid = initial.setDraft(_.optionalWeek, "+10000-W01")
    assertEquals(invalid.submit._2, PageEffect.None)
    assertEquals(invalid.submit._1.errorsOf(optional).map(_.code.value), List("INVALID_WEEK"))

  test(
    "validation retains rejected raw weeks while real editing and current replacements clear them"
  ):
    for path <- List(required, optional) do
      val rejected = initial.setDraft(path, "2021-W53")
      val validated =
        rejected.setWeekInput(path, observe(control(rejected, path), "keydown", "", false, "Enter"))
      assertEquals(validated.valueOf(path), "2021-W53")
      assertEquals(validated.errorsOf(path).map(_.code.value), List("INVALID_WEEK"))
      assertEquals(validated.submit._2, PageEffect.None)
      assertEquals(
        validated.submit(None, TypedDb.detached[Nothing](Map.empty), ())._2,
        PageEffect.None
      )
      val cleared = validated.setWeekInput(path, WeekInput.Event.Edited(WeekDraft.empty))
      assertEquals(cleared.valueOf(path), "")
      assertEquals(cleared.errorsOf(path), Nil)
      assertEquals(
        cleared.setWeekInput(path, WeekInput.Event.Validated(WeekDraft.empty)).valueOf(path),
        ""
      )
      for current <- List(validated.reset, validated.setDraft(path, "")) do
        val checked = current.setWeekInput(path, WeekInput.Event.Validated(WeekDraft.empty))
        assertEquals(checked.valueOf(path), "")
      val nativeBad =
        validated.setWeekInput(path, WeekInput.Event.Validated(WeekDraft.NativeBadInput))
      assertEquals(nativeBad.valueOf(path), "")
      assertEquals(native(control(nativeBad, path)).data.props.get("value"), None)
      val checkedBad = nativeBad.setWeekInput(path, WeekInput.Event.Validated(WeekDraft.empty))
      assertEquals(
        checkedBad.parse.left.toOption.toList.flatten.map(_.code.value),
        List("INVALID_WEEK")
      )
      assertEquals(native(control(checkedBad, path)).data.props.get("value"), None)
      assertEquals(
        checkedBad.setWeekInput(path, WeekInput.Event.Edited(WeekDraft.empty)).errorsOf(path),
        Nil
      )
    val rejected = WeekInput.State(WeekDraft.Raw("2021-W53"), shouldValidate = false)
    val validation = WeekInput.Event.Validated(WeekDraft.empty)
    val validated = rejected.updated(validation)
    assertEquals(validated.draft, rejected.draft)
    assertEquals(validated.shouldValidate, true)
    assertEquals(validated.updated(WeekInput.Event.Edited(WeekDraft.empty)).draft, WeekDraft.empty)
    assertEquals(validated.reset().updated(validation).draft, WeekDraft.empty)
    assertEquals(
      validated.reset(Some(week)).updated(WeekInput.Event.Ignored).draft.parse(),
      Right(Some(week))
    )
    val nativeBad = rejected.updated(WeekInput.Event.Validated(WeekDraft.NativeBadInput))
    assertEquals(nativeBad.draft, WeekDraft.NativeBadInput)
    val checkedBad = nativeBad.updated(validation)
    assertEquals(checkedBad.draft, WeekDraft.NativeBadInput)
    assertEquals(checkedBad.updated(WeekInput.Event.Edited(WeekDraft.empty)).draft, WeekDraft.empty)

  test("validation of the same parsed week retains real server rejection feedback"):
    for (raw, canonical) <- List(" 2026-W01 " -> "2026-W01", "00001-W01" -> "0001-W01") do
      val (pending, effect) = initial.setDraft(_.optionalWeek, raw).submit
      val request = effect match
        case PageEffect.Command(_, args: Weeks, Some(id)) =>
          assertEquals(args.optionalWeek.map(_.toString), Some(canonical))
          id
        case other => fail(s"Expected actual submitted command, got $other")
      val rejected = pending.reject(
        request,
        List(
          OperationError.Field(
            "optionalWeek",
            "SERVER_WEEK_REJECTED",
            TestMessages.text("Rejected week")
          )
        )
      )
      assertEquals(rejected.valueOf(optional), raw)
      assertEquals(rejected.errorsOf(optional).map(_.code.value), List("SERVER_WEEK_REJECTED"))
      val html = control(rejected)
      assertEquals(native(html).data.props.get("value"), Some[Any](canonical))
      val validated = rejected.setWeekInput(optional, observe(html, "blur", canonical, false))
      assertEquals(validated.valueOf(optional), raw)
      assertEquals(validated.errorsOf(optional), rejected.errorsOf(optional))
      val standalone = WeekInput.State(WeekDraft.Raw(raw), shouldValidate = true)
      val checked = standalone.updated(WeekInput.Event.Validated(WeekDraft.Raw(canonical)))
      assertEquals(checked.draft, standalone.draft)
      assertEquals(checked.shouldValidate, true)
