package marcel.test

import io.circe.{Decoder, Encoder}
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages, TestMessages}
import marcel.ui.{FormUi, NumberHints, NumberInput, NumberStep, SliderRangeEvaluator, SliderRules}
import munit.FunSuite
import scala.scalajs.js
import snabbdom.{AttrValue, VNode}
import tyrian.runtime.Rendering
import tyrian.{Event as HtmlEvent, *}

class NumberFormUiSpec extends FunSuite:
  final case class Numbers(
      amount: Double,
      optional: Option[Double],
      count: Int,
      serial: Long,
      title: String
  ) derives MarcelCodec
  object Save extends CommandSpec[Any, Unit, Numbers, Unit]:
    def access: AccessRule[Any, Unit, Numbers, Unit] = AccessRule.public[Any, Numbers]
    def validate(args: Numbers, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Numbers, db: TypedDb[Any]): List[EventDraft] = Nil

  final case class Tracking(isTracked: Boolean, quantity: Option[NonNegativeInt])
      derives MarcelCodec
  object Configure extends CommandSpec[Any, Unit, Tracking, Unit]:
    def access: AccessRule[Any, Unit, Tracking, Unit] = AccessRule.public[Any, Tracking]
    def validate(args: Tracking, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Tracking, db: TypedDb[Any]): List[EventDraft] = Nil

  private val optional = FormPath[Numbers, Option[Double]]("optional")
  private val amount = FormPath[Numbers, Double]("amount")
  private val count = FormPath[Numbers, Int]("count")
  private def initial(using FormSchema[Numbers]): CommandFormHandle[Any, Unit, Numbers] =
    Save.form
      .setValue(_.amount, 12.0)
      .setValue(_.count, 2147483647)
      .setValue(_.serial, 9007199254740993L)
      .setValue(_.title, "Proof")

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)
  override def afterEach(context: AfterEach): Unit = I18n.install(Messages.source)

  private def control[B](form: CommandFormHandle[Any, Unit, Numbers], field: FormPath[Numbers, B])(
      using FormSchema[Numbers]
  ): Html[NumberInput.Event] =
    FormUi.numberPath(form, field, onInput = identity[NumberInput.Event], elemId = field.name)

  private def native(html: Html[NumberInput.Event]): VNode.Element =
    def find(node: VNode): Option[VNode.Element] = node match
      case element: VNode.Element if element.sel == "input" => Some(element)
      case element: VNode.Element => element.children.iterator.flatMap(find).nextOption()
      case _ => None
    find(Rendering.toVNode(html, (_: NumberInput.Event) => (), _ => NumberInput.Event.Ignored))
      .getOrElse(fail("Expected actual native number input"))

  private def observe(
      html: Html[NumberInput.Event],
      name: String,
      raw: String,
      hasBadInput: Boolean = false,
      key: String = "",
      isConnected: Boolean = true,
      isComposing: Boolean = false
  ): NumberInput.Event =
    def find(element: Elem[NumberInput.Event]): Option[HtmlEvent[Tyrian.Event, NumberInput.Event]] =
      element match
        case tag: Tag[NumberInput.Event] =>
          tag.attributes
            .collectFirst {
              case event: HtmlEvent[Tyrian.Event, NumberInput.Event] @unchecked
                  if event.name == name =>
                event
            }
            .orElse(tag.children.iterator.flatMap(find).nextOption())
        case _ => None
    val vnode = native(html)
    val getter: js.Function1[String, String] = attribute =>
      vnode.data.attrs
        .get(attribute)
        .collect { case AttrValue.StringAttrValue(value) => value }
        .orNull
    val target = js.Dynamic.literal(
      value = raw,
      validity = js.Dynamic.literal(badInput = hasBadInput),
      isConnected = isConnected,
      getAttribute = getter
    )
    val event = js.Dynamic
      .literal(
        target = target,
        key = key,
        isComposing = isComposing,
        ctrlKey = false,
        metaKey = false,
        altKey = false
      )
      .asInstanceOf[Tyrian.Event]
    find(html).getOrElse(fail(s"Number input must bind $name")).msg(event)

  private def entered[B](
      form: CommandFormHandle[Any, Unit, Numbers],
      field: FormPath[Numbers, B],
      name: String,
      raw: String,
      hasBadInput: Boolean = false,
      key: String = ""
  )(using FormSchema[Numbers]): CommandFormHandle[Any, Unit, Numbers] =
    form.setNumberInput(field, observe(control(form, field), name, raw, hasBadInput, key))

  private def commandArgs(effect: PageEffect[?, Any, Unit]): Numbers = effect match
    case PageEffect.Command(_, value: Numbers, _) => value
    case other => fail(s"Expected exact numeric command, got $other")

  test("rendered native partial handlers distinguish invalid from empty and block both submits"):
    for field <- List(FormPath[Numbers, Any]("amount"), FormPath[Numbers, Any]("optional")) do
      val editing = entered(initial, field, "input", "", true)
      assertEquals(editing.errorsOf(field), Nil)
      assertEquals(native(control(editing, field)).data.props.get("value"), None)
      val validated = entered(editing, field, "keydown", "", true, "Enter")
      assertEquals(validated.errorsOf(field).map(_.code.value), List("INVALID_NUMBER"))
      assertEquals(validated.submit._2, PageEffect.None)
      assertEquals(validated.submit(None, TypedDb.detached[Any](Map.empty), ())._2, PageEffect.None)
    val missing = entered(initial, amount, "input", "")
    assertEquals(
      missing.submit._1.errorsOf(amount).map(_.code.value),
      List("REQUIRED_FIELD_MISSING")
    )
    assertEquals(
      commandArgs(initial.submit._2),
      Numbers(12, None, 2147483647, 9007199254740993L, "Proof")
    )

  test("native correction and same-wire clear submit exact Int Long and decimal values"):
    val invalid = entered(entered(initial, optional, "input", "", true), optional, "blur", "", true)
    val corrected = entered(invalid, optional, "input", "2.5")
    for effect <- List(
        corrected.submit._2,
        corrected.submit(None, TypedDb.detached[Any](Map.empty), ())._2
      )
    do
      val value = commandArgs(effect)
      assertEquals(value, Numbers(12, Some(2.5), 2147483647, 9007199254740993L, "Proof"))
      assertEquals(
        summon[Encoder[Numbers]].apply(value).noSpaces,
        "{\"amount\":12,\"optional\":2.5,\"count\":2147483647,\"serial\":9007199254740993,\"title\":\"Proof\"}"
      )
    val cleared = entered(invalid, optional, "keyup", "", false, "Backspace")
    assertEquals(cleared.errorsOf(optional), Nil)
    assertEquals(commandArgs(cleared.submit._2).optional, None)

  test("schema whole-number rule governs feedback and both submits"):
    val editing = entered(initial, count, "input", "1.5")
    assertEquals(editing.errorsOf(count), Nil)
    val validated = entered(editing, count, "blur", "1.5")
    assertEquals(validated.errorsOf(count).map(_.code.value), List("MUST_BE_WHOLE_NUMBER"))
    assertEquals(
      validated.parse.left.map(_.map(_.code.value)),
      Left(List("MUST_BE_WHOLE_NUMBER"))
    )
    assertEquals(validated.submit._2, PageEffect.None)
    assertEquals(validated.submit(None, TypedDb.detached[Any](Map.empty), ())._2, PageEffect.None)
    val corrected = entered(entered(validated, count, "input", "3"), count, "blur", "3")
    assertEquals(corrected.errorsOf(count), Nil)
    assertEquals(commandArgs(corrected.submit._2).count, 3)

  test("schema defaults seed value and reset"):
    val derived = FormSchema.fromProduct[Numbers]
    val schema = new FormSchema.Impl[Numbers](
      SchemaForm(
        derived.form.entity.copy(fields =
          derived.form.entity.fields
            .updated("optional", FieldDef.Num(false, NumberKind.Decimal, Some(6.5)))
        )
      ),
      summon[Decoder[Numbers]],
      MarcelValidator.none[Numbers]
    )
    val blank: CommandFormHandle[Any, Unit, Numbers] = Save.form(using schema)
    assertEquals(blank.valueOf(optional), "6.5")
    val changed = blank.setValue(_.optional, Some(2.5))
    assertEquals(changed.valueOf(optional), "2.5")
    assertEquals(changed.reset.valueOf(optional), "6.5")
    val noDefault: CommandFormHandle[Any, Unit, Numbers] = Save.form
    assertEquals(noDefault.setValue(_.optional, Some(2.5)).reset.valueOf(optional), "")

  test("reset and explicit replacement change actual value binding identity only when requested"):
    val form = initial
    val before = native(control(form, optional))
    val observed = entered(form, optional, "input", "7")
    val reset = observed.reset.reset
    val after = native(control(reset, optional))
    assertEquals(before.data.props.get("value"), Some[Any](""))
    assertEquals(after.data.props.get("value"), Some[Any](""))
    assert(before.data.key != after.data.key)
    assertEquals(native(control(reset.reset, optional)).data.props.get("value"), Some[Any](""))
    assert(after.data.key != native(control(reset.reset, optional)).data.key)
    val partial = entered(form, optional, "input", "", true)
    val unrelated = partial.setDraft(_.title, "Updated")
    assertEquals(
      native(control(partial, optional)).data.key,
      native(control(unrelated, optional)).data.key
    )
    assertEquals(native(control(unrelated, optional)).data.props.get("value"), None)
    val replacement = form.setValue(_.optional, Option.empty[Double])
    assert(before.data.key != native(control(replacement, optional)).data.key)

  test(
    "unchanged field observations retain genuine domain and server feedback despite sibling decode failure"
  ):
    val derived = FormSchema.fromProduct[Numbers]
    val domain = new FormSchema.Impl[Numbers](
      derived.form,
      summon[Decoder[Numbers]],
      MarcelValidator(value =>
        if value.optional.contains(2.5) then
          List(
            ValidationError.Field(
              "optional",
              ValidationCode.MustBeBetween,
              ValidationCode.MustBeBetween.args("min" -> 3, "max" -> 10)
            )
          )
        else Nil
      )
    )
    val quantity = entered(initial(using domain), optional, "input", "2.5")(using domain)
    val rejected = quantity.submit(using domain)._1
    assertEquals(rejected.errorsOf(optional).map(_.code.value), List("MUST_BE_BETWEEN"))
    val siblingInvalid = rejected.setDraft(_.count, "bogus")
    val unchanged = entered(siblingInvalid, optional, "blur", "2.5")(using domain)
    assertEquals(unchanged.errorsOf(optional).map(_.code.value), List("MUST_BE_BETWEEN"))
    val external = quantity.withErrors(
      List(
        ValidationError.Field(
          "optional",
          ValidationCode.fromServer("STOCK_CHANGED"),
          TestMessages.text("Stock changed")
        )
      )
    )
    assertEquals(
      entered(external, optional, "blur", "2.5")(using domain).errorsOf(optional).map(_.code.value),
      List("STOCK_CHANGED")
    )

  test(
    "standalone errors are translated linked and quiet while editing; reset changes the actual VNode"
  ):
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map("Enter a valid number" -> CatalogEntry.Text("Informe um número válido")),
          Map.empty
        )
      )
    )
    val initialState = NumberInput.State.empty
    def render(state: NumberInput.State) =
      NumberInput(
        state,
        identity[NumberInput.Event],
        "quantity",
        NumberHints(step = NumberStep.Any)
      )
    val editing = initialState.updated(observe(render(initialState), "input", "", true))
    assert(!render(editing).render.contains("Informe um número válido"))
    val validated = editing.updated(observe(render(editing), "blur", "", true))
    val html = render(validated).render
    assert(html.contains("Informe um número válido"))
    assert(html.contains("role=\"alert\"") && html.contains("aria-describedby=\"quantity-error\""))
    val reset = validated.reset()
    assertEquals(
      native(render(validated.reset(Some(BigDecimal("2.5"))))).data.props.get("value"),
      Some[Any]("2.5")
    )
    assert(native(render(initialState)).data.key != native(render(reset)).data.key)
    assertEquals(native(render(reset)).data.props.get("value"), Some[Any](""))

  test("hints reject malformed finite settings and draft parsing preserves exact decimal absence"):
    assertEquals(
      intercept[IllegalArgumentException](NumberHints(min = Some(Double.NaN))).getMessage,
      "requirement failed: Number min must be finite"
    )
    assertEquals(
      intercept[IllegalArgumentException](
        NumberHints(max = Some(Double.PositiveInfinity))
      ).getMessage,
      "requirement failed: Number max must be finite"
    )
    assertEquals(
      intercept[IllegalArgumentException](NumberHints(step = NumberStep.Fixed(0))).getMessage,
      "requirement failed: Number step must be positive and finite"
    )
    assertEquals(NumberDraft.empty.parse(), Right(None))
    assertEquals(NumberDraft.fromNative("", true).parse(), Left(NumberInputError.Invalid))
    assertEquals(
      NumberDraft.fromValue(Some(BigDecimal("9007199254740993"))).parse(),
      Right(Some(BigDecimal("9007199254740993")))
    )
    def parsed(raw: String) = NumberDraft.fromNative(raw, false).parse()
    assertEquals(parsed("2.5"), Right(Some(BigDecimal("2.5"))))
    assertEquals(parsed(" 3 "), Right(Some(BigDecimal(3))))
    assertEquals(parsed("-1"), Right(Some(BigDecimal(-1))))
    assertEquals(parsed("bogus"), Left(NumberInputError.Invalid))
    assertEquals(parsed("1e400"), Left(NumberInputError.Invalid))
    val html = control(initial, optional)
    assertEquals(
      observe(html, "keydown", "", true, "Enter", isComposing = true),
      NumberInput.Event.Ignored
    )
    assertEquals(observe(html, "input", "7", isConnected = false), NumberInput.Event.Ignored)

  test("number failures keep distinct structured codes and meaningful copy"):
    val errors = List(
      NumberInputError.Invalid.atField("amount"),
      ValidationError.Field("amount", ValidationCode.MustBeWholeNumber)
    )
    assertEquals(errors.map(_.code.value), List("INVALID_NUMBER", "MUST_BE_WHOLE_NUMBER"))
    val html = FormUi
      .fieldErrors[NumberInput.Event, Numbers, Double](
        initial.withErrors(errors),
        _.amount,
        elemId = "amount"
      )
      .render
    assert(html.contains("Enter a valid number"))
    assert(html.contains("Must be a whole number"))

  test("number feedback follows clear reset and rejection restoration in both submit modes"):
    val quantity = entered(entered(initial, optional, "input", "2.5"), optional, "blur", "2.5")
    for form <- List(quantity, quantity.clearOnConfirm) do
      val (submitted, effect) = form.submit
      assertEquals(commandArgs(effect).optional, Some(2.5))
      val restored = submitted.reject(
        submitted.lastReqId.get,
        List(
          OperationError.Field("optional", "STOCK_CHANGED", TestMessages.text("Stock changed"))
        )
      )
      assertEquals(restored.errorsOf(optional).map(_.code.value), List("STOCK_CHANGED"))
      assertEquals(restored.clearErrors.errorsOf(optional), Nil)
      assertEquals(restored.reset.errorsOf(optional), Nil)
      val replaced = restored.setValue(_.optional, Some(7.0))
      assertEquals(replaced.errorsOf(optional), Nil)
      assertEquals(commandArgs(replaced.submit._2).optional, Some(7.0))

  test("Enter or blur in a number being saved shows no error, and an edit is still checked"):
    for form <- List(initial, initial.clearOnConfirm) do
      val saving = form.submit._1
      for name <- List("blur", "keydown") do
        val left = entered(saving, amount, name, saving.valueOf(amount), key = "Enter")
        assertEquals(left, saving)
      val edited = entered(saving, count, "input", "2.5")
      assertEquals(edited.valueOf(count), "2.5")
      assertEquals(
        entered(edited, count, "blur", "2.5").errorsOf(count).map(_.code.value),
        List("MUST_BE_WHOLE_NUMBER")
      )

  test("native key classification ignores composition and navigation but captures editing"):
    val html = control(initial, optional)
    for key <- List("Backspace", "Delete", "ArrowUp", "ArrowDown", "-") do
      assertEquals(
        observe(html, "keyup", "", true, key),
        NumberInput.Event.Edited(NumberDraft.fromNative("", true))
      )
      assertEquals(
        observe(html, "keyup", "", true, key, isComposing = true),
        NumberInput.Event.Ignored
      )
    assertEquals(observe(html, "keyup", "7", key = "ArrowLeft"), NumberInput.Event.Ignored)
    assertEquals(
      observe(html, "keydown", "7", key = "Enter"),
      NumberInput.Event.Validated(NumberDraft.fromNative("7", false))
    )

  test("a numeric field revealed by a toggle renders and submits with no registration step"):
    def args(effect: PageEffect[?, Any, Unit]): Tracking = effect match
      case PageEffect.Command(_, value: Tracking, _) => value
      case other => fail(s"Expected exact command, got $other")
    def view(form: CommandFormHandle[Any, Unit, Tracking]): Option[Html[NumberInput.Event]] =
      Option.when(form.valueOf(_.isTracked) == "true")(
        FormUi.number(form, _.quantity, onInput = identity[NumberInput.Event])
      )
    val hidden: CommandFormHandle[Any, Unit, Tracking] =
      Configure.form.setValue(_.isTracked, false)
    assertEquals(view(hidden), None)
    assertEquals(args(hidden.submit._2), Tracking(false, None))
    val blocked = hidden.setDraft(_.quantity, "-1").submit._1
    assertEquals(blocked.errorsOf(_.quantity).map(_.code.value), List("MUST_BE_NON_NEGATIVE"))
    val shown = hidden.setValue(_.isTracked, true)
    val html = view(shown).getOrElse(fail("The toggle must reveal the quantity input"))
    val attrs = native(html).data.attrs
    assertEquals(attrs.get("min"), Some(AttrValue.StringAttrValue("0")))
    assertEquals(attrs.get("step"), Some(AttrValue.StringAttrValue("1")))
    val negative = shown.setNumberInput(_.quantity, observe(html, "blur", "-1"))
    assertEquals(negative.errorsOf(_.quantity).map(_.code.value), List("MUST_BE_NON_NEGATIVE"))
    assertEquals(negative.submit._2, PageEffect.None)
    val entered = shown
      .setNumberInput(_.quantity, observe(html, "input", "3"))
      .setNumberInput(_.quantity, observe(html, "blur", "3"))
    assertEquals(entered.errorsOf(_.quantity), Nil)
    assertEquals(args(entered.submit._2), Tracking(true, Some(NonNegativeInt.unsafe(3))))

  test("every numeric schema field renders native hints from its type and constraints"):
    final case class Bounds(
        stock: Option[NonNegativeInt],
        size: PositiveInt,
        serial: PositiveLong,
        rating: BoundedInt[1, 5],
        weight: Double,
        price: Double,
        label: String
    ) derives MarcelCodec
    val save = new CommandSpec[Any, Unit, Bounds, Unit]:
      def access: AccessRule[Any, Unit, Bounds, Unit] = AccessRule.public[Any, Bounds]
      def validate(args: Bounds, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
      def optimisticHint(args: Bounds, db: TypedDb[Any]): List[EventDraft] = Nil
    val derived = FormSchema.fromProduct[Bounds]
    given FormSchema[Bounds] = new FormSchema.Impl[Bounds](
      SchemaForm(
        derived.form.entity.copy(fieldConstraints =
          derived.form.entity.fieldConstraints.updated("price", List(FieldConstraint.Positive))
        )
      ),
      summon[Decoder[Bounds]],
      MarcelValidator.none[Bounds]
    )
    val form = save.form
    def hints(name: String): List[Option[String]] =
      val field = FormPath[Bounds, Any](name)
      val attrs = native(FormUi.numberPath(form, field, onInput = identity)).data.attrs
      List("min", "max", "step").map(attribute =>
        attrs.get(attribute).collect { case AttrValue.StringAttrValue(value) => value }
      )
    assertEquals(hints("stock"), List(Some("0"), None, Some("1")))
    assertEquals(hints("size"), List(Some("1"), None, Some("1")))
    assertEquals(hints("serial"), List(Some("1"), None, Some("1")))
    assertEquals(hints("rating"), List(Some("1"), Some("5"), Some("1")))
    assertEquals(hints("weight"), List(None, None, Some("any")))
    assertEquals(hints("price"), List(None, None, Some("any")))
    assertEquals(
      intercept[IllegalArgumentException](hints("label")).getMessage,
      "Number field required: label"
    )

  test("number events reject a non-numeric field"):
    assertEquals(
      intercept[IllegalArgumentException](
        initial.setNumberInput(_.title, NumberInput.Event.Edited(NumberDraft.Raw("3")))
      ).getMessage,
      "Number field required: title"
    )

  test("blur feedback and submit read a number with the same parser"):
    val underflow = entered(initial, count, "blur", "1e-400")
    assertEquals(underflow.errorsOf(count), Nil)
    assertEquals(commandArgs(underflow.submit._2).count, 0)
    val legacy = entered(initial, optional, "blur", "1d")
    assertEquals(legacy.errorsOf(optional), Nil)
    assertEquals(commandArgs(legacy.submit._2).optional, Some(1.0))
    val bogus = entered(initial, optional, "blur", "bogus")
    assertEquals(bogus.errorsOf(optional).map(_.code.value), List("TYPE_MISMATCH"))
    assertEquals(bogus.submit._1.errorsOf(optional).map(_.code.value), List("TYPE_MISMATCH"))

  test("a slider field submits beside number inputs"):
    val rules = SliderRules(0, 100, 1)
    val range = new SliderRangeEvaluator:
      def nativeDefault(rules: SliderRules): Double = fail("The existing draft must win")
      def normalized(value: Double, current: SliderRules): Double =
        assertEquals(current, rules)
        assertEquals(value, 12.0)
        12.0
    val slider = initial.registerSlider(amount, rules, range)
    assertEquals(
      intercept[IllegalArgumentException](slider.registerSlider(amount, rules, range)).getMessage,
      "requirement failed: Slider already registered for amount"
    )
    assertEquals(
      intercept[IllegalArgumentException](control(slider, amount)).getMessage,
      "requirement failed: Slider already registered for amount"
    )
    assertEquals(
      intercept[IllegalArgumentException](
        slider.setNumberInput(amount, NumberInput.Event.Edited(NumberDraft.Raw("3")))
      ).getMessage,
      "requirement failed: Slider already registered for amount"
    )
    assertEquals(slider.parse, Right(Numbers(12, None, 2147483647, 9007199254740993L, "Proof")))
    assertEquals(
      commandArgs(slider.submit._2),
      Numbers(12, None, 2147483647, 9007199254740993L, "Proof")
    )
    assertEquals(
      commandArgs(slider.submit(None, TypedDb.detached[Any](Map.empty), ())._2),
      Numbers(12, None, 2147483647, 9007199254740993L, "Proof")
    )

  test("a decimal schema constraint reports its own code"):
    val derived = FormSchema.fromProduct[Numbers]
    val schema = new FormSchema.Impl[Numbers](
      SchemaForm(
        derived.form.entity.copy(fieldConstraints =
          derived.form.entity.fieldConstraints.updated("optional", List(FieldConstraint.Positive))
        )
      ),
      summon[Decoder[Numbers]],
      MarcelValidator.none[Numbers]
    )
    val editing = entered(initial(using schema), optional, "input", "-1")(using schema)
    val validated = entered(editing, optional, "blur", "-1")(using schema)
    assertEquals(validated.errorsOf(optional).map(_.code.value), List("MUST_BE_POSITIVE"))
    assertEquals(
      validated.parse(using schema).left.map(_.map(_.code.value)),
      Left(List("MUST_BE_POSITIVE"))
    )
    assertEquals(validated.submit(using schema)._2, PageEffect.None)
    assertEquals(
      validated.submit(None, TypedDb.detached[Any](Map.empty), ())(using schema)._2,
      PageEffect.None
    )
