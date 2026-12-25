package marcel.test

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
import marcel.ui.{FormUi, Input, MoneyInput}
import munit.FunSuite
import scala.scalajs.js
import snabbdom.VNode
import tyrian.runtime.Rendering
import tyrian.{Event as HtmlEvent, *}

class MoneyFormSpec extends FunSuite:
  final case class Price(price: MoneyCents["BRL"], discount: Option[MoneyCents["BRL"]])
      derives MarcelCodec
  object SavePrice extends CommandSpec[Any, Unit, Price, Unit]:
    def access: AccessRule[Any, Unit, Price, Unit] = AccessRule.public[Any, Price]
    def validate(args: Price, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Price, db: TypedDb[Any]): List[EventDraft] = Nil

  private type PriceForm = CommandFormHandle[Any, Unit, Price]
  private def blankForm: PriceForm = SavePrice.form
  private val pricePath: FormPath[Price, MoneyCents["BRL"]] = FormPath("price")
  private val discountPath: FormPath[Price, Option[MoneyCents["BRL"]]] = FormPath("discount")

  private def inPortuguese[A](run: => A): A =
    val installed = I18n.current
    try
      I18n.install(
        Messages.of(
          Locale.PtBr,
          Catalog(
            Locale.PtBr,
            Map(
              "Enter an amount in the format {example}" -> CatalogEntry.Text(
                "Digite um valor no formato {example}"
              ),
              "This field is required" -> CatalogEntry.Text("Este campo é obrigatório")
            ),
            Map.empty
          )
        )
      )
      run
    finally I18n.install(installed)

  private def control(
      form: PriceForm,
      field: FormPath[Price, MoneyCents["BRL"] | Option[MoneyCents["BRL"]]]
  ): Html[Input.Observation] =
    FormUi.moneyPath(form, field, onInput = identity[Input.Observation]).setKey("caller")

  // The event is a browser boundary; supply the target shape Tyrian reads.
  private def observe[M](html: Html[M], raw: String): M =
    def find(element: Elem[M]): Option[HtmlEvent[Tyrian.Event, M]] = element match
      case tag: Tag[M] =>
        tag.attributes
          .collectFirst {
            case handler: HtmlEvent[Tyrian.Event, M] @unchecked if handler.name == "input" =>
              handler
          }
          .orElse(tag.children.iterator.flatMap(find).nextOption())
      case _ => None
    val event =
      js.Dynamic.literal(target = js.Dynamic.literal(value = raw)).asInstanceOf[Tyrian.Event]
    find(html).getOrElse(fail("money control must bind the input event")).msg(event)

  private def editor[M](html: Html[M]): VNode.Element =
    def hasInputChild(element: VNode.Element): Boolean = element.children.toList.exists {
      case child: VNode.Element => child.sel == "input"
      case _ => false
    }
    def find(node: VNode): Option[VNode.Element] = node match
      case element: VNode.Element if hasInputChild(element) => Some(element)
      case element: VNode.Element => element.children.iterator.flatMap(find).nextOption()
      case _ => None
    find(Rendering.toVNode(html.map(_ => ()), (_: Unit) => (), _ => ()))
      .getOrElse(fail("Expected the keyed editor around the native input"))

  private def native[M](html: Html[M]): VNode.Element =
    def find(node: VNode): Option[VNode.Element] = node match
      case element: VNode.Element if element.sel == "input" => Some(element)
      case element: VNode.Element => element.children.iterator.flatMap(find).nextOption()
      case _ => None
    find(Rendering.toVNode(html.map(_ => ()), (_: Unit) => (), _ => ()))
      .getOrElse(fail("expected native money input"))

  private def typeInto(
      form: PriceForm,
      field: FormPath[Price, MoneyCents["BRL"] | Option[MoneyCents["BRL"]]],
      raw: String
  ): PriceForm = form.setInput(field, observe(control(form, field), raw))

  private def submit(form: PriceForm, isAuthorized: Boolean)(using
      FormSchema[Price]
  ): (PriceForm, PageEffect[Nothing, Any, Unit]) =
    if isAuthorized then form.submit(None, TypedDb.detached[Any](Map.empty), ()) else form.submit

  private def assertCommand(
      effect: PageEffect[Nothing, Any, Unit],
      cents: Long,
      discount: Option[Long]
  ): Unit =
    effect match
      case command: PageEffect.Command[?, ?, ?] =>
        assertEquals(
          (command.args: Any),
          Price(MoneyCents.unsafe["BRL"](cents), discount.map(MoneyCents.unsafe["BRL"]))
        )
      case other => fail(s"expected a command, got $other")

  test("required and optional malformed money reaches translated UI and blocks submit"):
    for isAuthorized <- List(false, true) do
      inPortuguese {
        val initial = blankForm
        val malformed = typeInto(typeInto(initial, pricePath, "19.90"), discountPath, "1,234")
        val (rejected, effect) = submit(malformed, isAuthorized)
        assertEquals(effect, PageEffect.None)
        assertEquals(rejected.errorsOf(pricePath).map(_.code.value), List("INVALID_MONEY"))
        assertEquals(rejected.errorsOf(discountPath).map(_.code.value), List("MONEY_PRECISION"))
        val input =
          control(rejected, pricePath).render
        val errors =
          FormUi.fieldErrorsPath[String, Price, MoneyCents["BRL"]](rejected, pricePath).render
        assert(input.contains("value=\"19.90\""), input)
        assert(input.contains("aria-describedby=\"price-error\""), input)
        assert(errors.contains("Digite um valor no formato 19,90"), errors)
        assert(errors.contains("role=\"alert\""), errors)
        val corrected = typeInto(typeInto(rejected, pricePath, "19,90"), discountPath, "")
        assertEquals(corrected.errors, Map.empty[String, List[ValidationError]])
        assertCommand(submit(corrected, isAuthorized)._2, 1990L, None)
      }

  test("empty required is required; empty optional is absent; typed 1990 is major units"):
    for isAuthorized <- List(false, true) do
      inPortuguese {
        val (required, effect) = submit(blankForm, isAuthorized)
        assertEquals(effect, PageEffect.None)
        assertEquals(required.errorsOf(pricePath).map(_.code.value), List("REQUIRED_FIELD_MISSING"))
        val entered = typeInto(typeInto(required, pricePath, "1990"), discountPath, "")
        assertCommand(submit(entered, isAuthorized)._2, 199000L, None)
        assertCommand(
          submit(typeInto(entered, discountPath, "2,50"), isAuthorized)._2,
          199000L,
          Some(250L)
        )
        val invalidOptional = typeInto(entered, discountPath, "19.90")
        assertEquals(
          submit(invalidOptional, isAuthorized)._1.errorsOf(discountPath).map(_.code.value),
          List("INVALID_MONEY")
        )
        assertEquals(submit(invalidOptional, isAuthorized)._2, PageEffect.None)
      }

  test("typed initial values, locale, and submitted drafts survive rejection and reset"):
    inPortuguese {
      val initial =
        blankForm.setValue(_.price, MoneyCents.unsafe["BRL"](1990L)).clearOnConfirm
      assertEquals(initial.valueOf(pricePath), "19,90")
      I18n.install(Messages.source)
      val (pending, effect) = initial.submit
      assertCommand(effect, 1990L, None)
      val reqId = pending.lastReqId.get
      val restored = pending.reject(
        reqId,
        List(
          OperationError.Field(
            "price",
            "REJECTED",
            TestMessages.text("Price rejected")
          )
        )
      )
      assertEquals(restored.valueOf(pricePath), "19,90")
      assertEquals(restored.handle.locale, Locale.PtBr)
      assertEquals(restored.reset.handle.locale, Locale.PtBr)
      assertCommand(restored.submit._2, 1990L, None)
      val confirmed = pending.confirm(reqId)
      assertEquals(confirmed.valueOf(pricePath), "")
      assertEquals(confirmed.handle.locale, Locale.PtBr)
    }

  test("standalone money reports malformed draft and correction removes it"):
    inPortuguese {
      val invalid = MoneyInput[Input.Observation](
        Input.Value.initial("19.90"),
        identity,
        elemId = "standalone"
      ).render
      assert(invalid.contains("Digite um valor no formato 19,90"), invalid)
      assert(invalid.contains("aria-describedby=\"standalone-error\""), invalid)
      val valid = MoneyInput[Input.Observation](
        Input.Value.initial("19,90"),
        identity,
        elemId = "standalone"
      ).render
      assert(valid.contains("value=\"19,90\""), valid)
      assert(!valid.contains("aria-invalid=\"true\""), valid)
      val required = MoneyInput[Input.Observation](
        Input.Value.initial(""),
        identity,
        elemId = "required",
        isRequired = true
      ).render
      assert(required.contains("required"), required)
      assert(!required.contains("aria-invalid=\"true\""), required)
      assert(!required.contains("Este campo é obrigatório"), required)
      val optional =
        MoneyInput[Input.Observation](Input.Value.initial(""), identity, elemId = "optional").render
      assert(!optional.contains("aria-invalid=\"true\""), optional)
    }

  test("eager initial page forms capture served pt-BR before the catalog is installed"):
    val global = js.Dynamic.global.globalThis
    val previousWindow = global.selectDynamic("window")
    val installed = I18n.current
    val querySelector: js.Function1[String, js.Any] = selector =>
      val content = if selector.contains("locale") then "pt-BR" else "a" * 64
      js.Dynamic.literal(getAttribute = ((_: String) => content): js.Function1[String, String])
    try
      global.updateDynamic("window")(
        js.Dynamic.literal(document = js.Dynamic.literal(querySelector = querySelector))
      )
      I18n.install(Messages.source)
      val eagerPageForm = blankForm.setValue(_.price, MoneyCents.unsafe["BRL"](1990L))
      assertEquals(I18n.current.locale, Locale.En)
      assertEquals(eagerPageForm.handle.locale, Locale.PtBr)
      assertEquals(eagerPageForm.valueOf(pricePath), "19,90")
      val standaloneInvalid = MoneyInput[Input.Observation](
        Input.Value.initial("19.90"),
        identity,
        elemId = "standalone"
      ).render
      assert(standaloneInvalid.contains("aria-invalid=\"true\""), standaloneInvalid)
      assert(standaloneInvalid.contains("format 19,90"), standaloneInvalid)
      val standaloneValid = MoneyInput[Input.Observation](
        Input.Value.initial("19,90"),
        identity,
        elemId = "standalone"
      ).render
      assert(!standaloneValid.contains("aria-invalid=\"true\""), standaloneValid)
      assertEquals(I18n.inputLocale, Locale.PtBr)
      I18n.install(Messages.of(Locale.PtBr, Catalog.empty(Locale.PtBr)))
      assertCommand(eagerPageForm.submit._2, 1990L, None)
      val invalid = typeInto(eagerPageForm, pricePath, "19.90").submit
      assertEquals(invalid._1.errorsOf(pricePath).map(_.code.value), List("INVALID_MONEY"))
      assertEquals(invalid._2, PageEffect.None)
    finally
      global.updateDynamic("window")(previousWindow)
      I18n.install(installed)

  test("command factory seeds monetary defaults and resets the original draft"):
    inPortuguese {
      given FormField[MoneyCents["BRL"]] with
        def fieldDef(isRequired: Boolean): FieldDef =
          FieldDef.Money(isRequired, "BRL", Some(1990L))
        def constraints: List[FieldConstraint] = Nil
        def draft(value: MoneyCents["BRL"], locale: Locale): FieldDraft =
          FieldDraft.Text(MoneyText.format(value, locale))
      given FormSchema[Price] = FormSchema.product[Price]
      val initial: PriceForm = SavePrice.form
      assertEquals(initial.valueOf(pricePath), "19,90")
      assertEquals(initial.valueOf(discountPath), "19,90")
      assertCommand(initial.submit._2, 1990L, Some(1990L))
      assertEquals(initial.setDraft(pricePath, "2,50").reset.valueOf(pricePath), "19,90")
    }

  test("command form typed setters reject text, cents and wrong currencies"):
    assert(
      scala.compiletime.testing.typeChecks(
        """blankForm.setValue(_.price, MoneyCents.unsafe["BRL"](1990L))"""
      )
    )
    assert(
      scala.compiletime.testing.typeChecks(
        """blankForm.setValue(pricePath, MoneyCents.unsafe["BRL"](1990L))"""
      )
    )
    assert(
      scala.compiletime.testing.typeChecks(
        """blankForm.setValue(_.discount, Some(MoneyCents.unsafe["BRL"](1990L)))"""
      )
    )
    assert(scala.compiletime.testing.typeChecks("""blankForm.setDraft(_.price, "1990")"""))
    val wrongText =
      scala.compiletime.testing.typeCheckErrors("""blankForm.setValue(_.price, "1990")""")
    val wrongCents =
      scala.compiletime.testing.typeCheckErrors("""blankForm.setValue(pricePath, 1990L)""")
    val wrongCurrency = scala.compiletime.testing.typeCheckErrors(
      """blankForm.setValue(_.discount, Some(MoneyCents.unsafe["USD"](1990L)))"""
    )
    val oldSet = scala.compiletime.testing.typeCheckErrors("""blankForm.set(_.price, "1990")""")
    assert(wrongText.nonEmpty)
    assert(wrongCents.nonEmpty)
    assert(wrongCurrency.nonEmpty)
    assert(oldSet.nonEmpty)

  test("typed command value initialization preserves optional money and clears confirmation"):
    inPortuguese {
      val typed = blankForm
        .setValue(_.price, MoneyCents.unsafe["BRL"](1990L))
        .setValue(discountPath, Some(MoneyCents.unsafe["BRL"](250L)))
      assertEquals(typed.valueOf(pricePath), "19,90")
      assertEquals(typed.valueOf(discountPath), "2,50")
      val (submitted, effect) = typed.submit
      assertCommand(effect, 1990L, Some(250L))
      val confirmed = submitted.confirm(submitted.lastReqId.get)
      assert(confirmed.confirmed)
      val next = confirmed.setValue(_.discount, None)
      assert(!next.confirmed)
      assertEquals(next.valueOf(discountPath), "")
      assertCommand(next.submit._2, 1990L, None)
    }

  test("money editor observations preserve identity and explicit replacements change it"):
    inPortuguese {
      given FormField[MoneyCents["BRL"]] with
        def fieldDef(isRequired: Boolean): FieldDef = FieldDef.Money(isRequired, "BRL", Some(1990L))
        def constraints: List[FieldConstraint] = Nil
        def draft(value: MoneyCents["BRL"], locale: Locale): FieldDraft =
          FieldDraft.Text(MoneyText.format(value, locale))
      given FormSchema[Price] = FormSchema.product[Price]
      val fields: List[FormPath[Price, MoneyCents["BRL"] | Option[MoneyCents["BRL"]]]] =
        List(pricePath, discountPath)
      for field <- fields do
        val initial: PriceForm = SavePrice.form
        val rendered = control(initial, field)
        val edited = typeInto(initial, field, "19,900")
        assertEquals(edited.valueOf(field), "19,900")
        assertEquals(native(rendered).data.key, native(control(edited, field)).data.key)
        val typed =
          if field.name == "price" then edited.setValue(_.price, MoneyCents.unsafe["BRL"](1990L))
          else edited.setValue(_.discount, Some(MoneyCents.unsafe["BRL"](1990L)))
        for replacement <- List(edited.reset, edited.setDraft(field, "19,90"), typed) do
          assertEquals(replacement.valueOf(field), "19,90")
          assertEquals(
            native(control(replacement, field)).data.props.get("value"),
            Some[Any]("19,90")
          )
          assertNotEquals(native(rendered).data.key, native(control(replacement, field)).data.key)
          assertNotEquals(
            native(control(replacement, field)).data.key,
            native(control(replacement.reset, field)).data.key
          )
          for isAuthorized <- List(false, true) do
            assertCommand(submit(replacement, isAuthorized)._2, 1990L, Some(1990L))
        val other = if field.name == "price" then discountPath else pricePath
        assertEquals(
          native(control(initial, other)).data.key,
          native(control(typed, other)).data.key
        )
    }

  test("standalone money uses current editor observations and same-value reset identity"):
    inPortuguese {
      def render(value: Input.Value): Html[Input.Observation] =
        MoneyInput(value, identity[Input.Observation], elemId = "standalone").setKey("caller")
      val initial = Input.Value.initial("19,90")
      val rendered = render(initial)
      val observation = observe(rendered, "19.90")
      val edited = initial.updated(observation)
      assertEquals(edited.value, "19.90")
      assertEquals(editor(rendered).data.key, editor(render(edited)).data.key)
      assert(render(edited).render.contains("Digite um valor no formato 19,90"))
      val restored = edited.reset("19,90")
      assertEquals(restored.value, "19,90")
      assertNotEquals(editor(rendered).data.key, editor(render(restored)).data.key)
      assert(!render(restored).render.contains("aria-invalid=\"true\""))
      assertEquals(restored.updated(observe(rendered, "1990")).value, "1990")
      assertNotEquals(
        editor(render(restored)).data.key,
        editor(render(restored.reset("19,90"))).data.key
      )
      assertEquals(restored.reset().value, "")
    }

  test("money observations retain record and external feedback until that money changes"):
    inPortuguese {
      given MarcelValidator[Price] = MarcelValidator(args =>
        if args.price.value == 1990L then
          List(ValidationError.Field("price", ValidationCode.fromServer("PRICE_RESERVED")))
        else Nil
      )
      given FormSchema[Price] = FormSchema.product[Price]
      val initial = typeInto(blankForm, pricePath, "19,90")
      val record = initial.submit._1
      assertEquals(record.errorsOf(pricePath).map(_.code.value), List("PRICE_RESERVED"))
      val siblingInvalid = typeInto(record, discountPath, "19.90")
      val unchanged = typeInto(siblingInvalid, pricePath, "19,90")
      assertEquals(unchanged.errorsOf(pricePath), record.errorsOf(pricePath))
      assertEquals(
        unchanged.handle.errorOrigins.get("price"),
        record.handle.errorOrigins.get("price")
      )
      val corrected = typeInto(unchanged, pricePath, "20,00")
      assertEquals(corrected.errorsOf(pricePath), Nil)
      for isAuthorized <- List(false, true) do
        assertCommand(submit(typeInto(corrected, discountPath, ""), isAuthorized)._2, 2000L, None)

      val external = initial.withErrors(
        List(
          ValidationError.Field("price", ValidationCode.fromServer("PRICE_UNAVAILABLE")),
          ValidationError.Form(ValidationCode.fromServer("RETRY_LATER"))
        )
      )
      val same = typeInto(external, pricePath, "19,90")
      assertEquals(same.errorsOf(pricePath).map(_.code.value), List("PRICE_UNAVAILABLE"))
      assertEquals(same.formErrors.map(_.code.value), List("RETRY_LATER"))
      assertEquals(same.handle.errorOrigins.get("price"), Some(FormErrorOrigin.External))
      val changed = typeInto(same, pricePath, "20,00")
      assertEquals(changed.errorsOf(pricePath), Nil)
      assertEquals(changed.formErrors, Nil)
    }

  test("observations from an earlier money render update the current confirmed owner"):
    inPortuguese {
      val editing = typeInto(blankForm, pricePath, "19,90")
      val rendered = control(editing, pricePath)
      val (submitted, _) = editing.submit
      val confirmed = submitted.confirm(submitted.lastReqId.get)
      assert(confirmed.confirmed)
      val unchanged = confirmed.setInput(pricePath, observe(rendered, "19,90"))
      assert(unchanged.confirmed)
      val changed = unchanged.setInput(pricePath, observe(rendered, "1990"))
      assert(!changed.confirmed)
      for isAuthorized <- List(false, true) do
        assertCommand(submit(changed, isAuthorized)._2, 199000L, None)
    }
