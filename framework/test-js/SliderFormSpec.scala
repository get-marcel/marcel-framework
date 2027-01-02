package marcel.ui

import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{I18n, Messages, TestMessages}
import munit.FunSuite
import tyrian.render

class SliderFormSpec extends FunSuite:
  final case class Args(quantity: Double) derives MarcelCodec

  final case class MixedArgs(
      quantity: Double,
      optionalQuantity: Option[Double],
      description: String
  ) derives MarcelCodec

  given MarcelValidator[MixedArgs] = MarcelValidator(_ => Nil)

  given MarcelValidator[Args] = MarcelValidator(args =>
    if args.quantity < 10 then
      List(
        ValidationError.Field(
          "quantity",
          ValidationCode.MustBeBetween,
          ValidationCode.MustBeBetween.args("min" -> 10, "max" -> 100)
        )
      )
    else Nil
  )

  object Save extends CommandSpec[Any, Unit, Args, Unit]:
    def access: AccessRule[Any, Unit, Args, Unit] = AccessRule.public[Any, Args]
    def validate(args: Args, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Args, db: TypedDb[Any]): List[EventDraft] = Nil

  object SaveMixed extends CommandSpec[Any, Unit, MixedArgs, Unit]:
    def access: AccessRule[Any, Unit, MixedArgs, Unit] = AccessRule.public[Any, MixedArgs]
    def validate(args: MixedArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: MixedArgs, db: TypedDb[Any]): List[EventDraft] = Nil
    override def whenRejectedShows(args: MixedArgs, rejection: Rejection[MixedArgs]) =
      rejection.at(_.quantity, _.description, _.optionalQuantity)

  private val field = FormPath[Args, Double]("quantity")
  private val mixedQuantity = FormPath[MixedArgs, Double]("quantity")
  private val wide = SliderRules(0, 100, 20)
  private val narrow = SliderRules(0, 15, 1)
  private val unitStep = SliderRules(0, 100, 1)
  private val fixed = SliderRules(39, 39, 1)

  private val range = new SliderRangeEvaluator:
    def nativeDefault(rules: SliderRules): Double =
      if rules == wide then 60.0
      else if rules == unitStep then 50.0
      else if rules == fixed then 39.0
      else fail(s"unrecorded native default: ${rules.min}:${rules.max}:${rules.step}")

    def normalized(value: Double, rules: SliderRules): Double =
      if rules == wide && value == 5.0 then 0.0
      else if rules == wide && (value == 20.0 || value == 60.0) then value
      else if rules == fixed && value == 39.0 then 39.0
      else if rules == narrow && value == 20.0 then 15.0
      else if rules == unitStep && (value == 5.0 || value == 20.0 || value == 60.0) then value
      else fail(s"unrecorded native normalization: $value")

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)
  override def afterEach(context: AfterEach): Unit = I18n.install(Messages.source)

  private def emptyForm: CommandFormHandle[Any, Unit, Args] = Save.form

  private def registered: CommandFormHandle[Any, Unit, Args] =
    emptyForm.registerSlider(field, wide, range)

  private def commandArgs(effect: PageEffect[?, Any, Unit]): Args = effect match
    case PageEffect.Command(_, args: Args, _) => args
    case other => fail(s"expected a command with exact Args, got $other")

  test("first registration captures the native default for parse, reset, and both submit paths"):
    val form = registered
    assertEquals(form.edits, Map.empty[String, String])
    assertEquals(form.handle.defaultDrafts, Map("quantity" -> "60"))
    assertEquals(form.sliderResult(field), Right(60.0))
    assertEquals(form.parse, Right(Args(60.0)))
    assertEquals(form.reset.parse, Right(Args(60.0)))
    assertEquals(commandArgs(form.submit._2), Args(60.0))
    val db = TypedDb.detached[Any](Map.empty)
    assertEquals(commandArgs(form.submit(None, db, ())._2), Args(60.0))

  test("registration is a one-time operation before rules and selection can be read"):
    assertEquals(
      intercept[IllegalArgumentException](emptyForm.withSliderRules(field, wide)).getMessage,
      "Slider not registered for quantity"
    )
    assertEquals(
      intercept[IllegalArgumentException](emptyForm.sliderSelection(field)).getMessage,
      "Slider rules not registered for quantity"
    )
    assertEquals(
      intercept[IllegalArgumentException](registered.registerSlider(field, wide, range)).getMessage,
      "requirement failed: Slider already registered for quantity"
    )

  test("registration rejects a manually constructed field absent from the schema"):
    val missing = FormPath[Args, Double]("missing")
    assertEquals(
      intercept[IllegalArgumentException](
        emptyForm.registerSlider(missing, wide, range)
      ).getMessage,
      "Slider field not found: missing"
    )

  test("registration rejects a manually constructed nonnumeric field"):
    val description = FormPath[MixedArgs, Double]("description")
    assertEquals(
      intercept[IllegalArgumentException](
        SaveMixed.form.registerSlider(description, wide, range)
      ).getMessage,
      "Slider field must be a required number: description"
    )

  test("registration rejects a manually constructed optional number field"):
    val optionalQuantity = FormPath[MixedArgs, Double]("optionalQuantity")
    assertEquals(
      intercept[IllegalArgumentException](
        SaveMixed.form.registerSlider(optionalQuantity, wide, range)
      ).getMessage,
      "Slider field must be a required number: optionalQuantity"
    )

  test("a retained candidate blocks both submit paths after shrink and recovers after grow"):
    val initial = emptyForm.setValue(field, 20.0).registerSlider(field, wide, range)
    val shrunk = initial.withSliderRules(field, narrow)
    assertEquals(shrunk.edits, Map("quantity" -> "20"))
    assertEquals(shrunk.sliderResult(field), Left(SliderError.AboveMaximum))
    assertEquals(shrunk.errorsOf(field), List(SliderError.AboveMaximum.atField("quantity")))
    assertEquals(shrunk.submit._2, PageEffect.None)
    assertEquals(shrunk.submit(None, TypedDb.detached[Any](Map.empty), ())._2, PageEffect.None)
    val grown = shrunk.withSliderRules(field, unitStep)
    assertEquals(grown.parse, Right(Args(20.0)))
    assertEquals(commandArgs(grown.submit._2), Args(20.0))

  test("rejected native input stays invalid until a current-owner correction"):
    val rejected = registered.setSliderInput(field, SliderObservation.Selected("", true))
    assertEquals(rejected.sliderResult(field), Left(SliderError.Invalid))
    assertEquals(rejected.parse, Left(List(SliderError.Invalid.atField("quantity"))))
    assertEquals(rejected.errorsOf(field), List(SliderError.Invalid.atField("quantity")))
    assertEquals(rejected.submit._2, PageEffect.None)
    val corrected = rejected.setSliderInput(field, SliderObservation.Selected("60", false))
    assertEquals(corrected.sliderResult(field), Right(60.0))
    assertEquals(commandArgs(corrected.submit._2), Args(60.0))
    val cleared = corrected.setSliderInput(field, SliderObservation.Selected("", false))
    assertEquals(cleared.sliderResult(field), Left(SliderError.Missing))
    assertEquals(cleared.submit._2, PageEffect.None)

  test("a rejected clearOnConfirm submission without edits restores the submitted default"):
    val (submitted, effect) = registered.clearOnConfirm.submit
    val reqId = effect match
      case PageEffect.Command(_, _, Some(id)) => id
      case other => fail(s"expected a command with a request id, got $other")
    val rejected = submitted
      .setValue(field, 20.0)
      .reject(reqId, List(OperationError.Field("quantity", "TAKEN", TestMessages.text("taken"))))
    assertEquals(rejected.valueOf(field), "60")
    assertEquals(rejected.edits, Map.empty[String, String])
    assertEquals(rejected.parse, Right(Args(60.0)))

  test("first registration captures a prefilled draft for reset without reseeding later clears"):
    val prefilled = emptyForm.setValue(field, 20.0).registerSlider(field, wide, range)
    assertEquals(prefilled.reset.parse, Right(Args(20.0)))
    val cleared = prefilled.setDraft(field, "").withSliderRules(field, unitStep)
    assertEquals(cleared.sliderResult(field), Left(SliderError.Missing))
    assertEquals(cleared.edits, Map("quantity" -> ""))
    assertEquals(cleared.reset.parse, Right(Args(20.0)))

  test("same-value valid selection keeps server feedback and local errors take precedence"):
    val initial = emptyForm.setValue(field, 20.0).registerSlider(field, wide, range)
    val (submitted, effect) = initial.submit
    val reqId = effect match
      case PageEffect.Command(_, _: Args, Some(id)) => id
      case other => fail(s"expected command request, got $other")
    val message = TestMessages.text("That value is unavailable")
    val external = ValidationError.Field(
      "quantity",
      ValidationCode.fromServer("VALUE_UNAVAILABLE"),
      message
    )
    val rejected = submitted.reject(
      reqId,
      List(OperationError.Field("quantity", "VALUE_UNAVAILABLE", message))
    )
    val unchanged = rejected.setSliderInput(field, SliderObservation.Selected("20", false))
    assertEquals(unchanged.errorsOf(field), List(external))
    val invalid = unchanged.withSliderRules(field, narrow)
    assertEquals(invalid.errorsOf(field), List(SliderError.AboveMaximum.atField("quantity")))
    assertEquals(invalid.errors("quantity").map(_.code.value), List("INVALID_SLIDER_VALUE"))
    val (blocked, blockedEffect) = invalid.submit
    assertEquals(blockedEffect, PageEffect.None)
    assertEquals(blocked.withSliderRules(field, wide).errorsOf(field), List(external))
    val (authorizedBlocked, authorizedEffect) =
      invalid.submit(None, TypedDb.detached[Any](Map.empty), ())
    assertEquals(authorizedEffect, PageEffect.None)
    assertEquals(authorizedBlocked.withSliderRules(field, wide).errorsOf(field), List(external))
    val restored = invalid.withSliderRules(field, wide)
    assertEquals(restored.errorsOf(field), List(external))
    assertEquals(restored.errors("quantity").map(_.code.value), List("VALUE_UNAVAILABLE"))

  test("native feedback overlays retained schema feedback until the rules allow the value"):
    val domainError = ValidationError.Field(
      "quantity",
      ValidationCode.MustBeBetween,
      ValidationCode.MustBeBetween.args("min" -> 10, "max" -> 100)
    )
    val started = emptyForm.registerSlider(field, unitStep, range).setValue(field, 5.0).validate
    assertEquals(started.errorsOf(field), List(domainError))
    val nativeInvalid = started.withSliderRules(field, wide)
    assertEquals(nativeInvalid.errorsOf(field), List(SliderError.StepMismatch.atField("quantity")))
    assertEquals(
      nativeInvalid.parse,
      Left(List(SliderError.StepMismatch.atField("quantity"), domainError))
    )
    val revived = nativeInvalid.withSliderRules(field, unitStep)
    assertEquals(revived.errorsOf(field), List(domainError))

  private def refusedMixed: CommandFormHandle[Any, Unit, MixedArgs] =
    val form: CommandFormHandle[Any, Unit, MixedArgs] = SaveMixed.form
      .registerSlider(mixedQuantity, unitStep, range)
      .setValue(mixedQuantity, 5.0)
      .setDraft("description", "Nails")
    val (sent, _) = form.submit
    sent.reject(
      sent.lastReqId.get,
      List(OperationError.Form("FULL", TestMessages.text("Too many.")))
    )

  test("a slider that another field speaks for only describes itself with the message"):
    val refused = refusedMixed
    val form = refused.unshown(refused.fieldRefusal.get, Set("quantity"))
    val html = render(FormUi.sliderPath(form, mixedQuantity, (_: SliderObservation) => ()))
    assert(html.contains("aria-invalid=\"true\""), html)
    assert(html.contains("<p class=\"sr-only\">Too many.</p>"), html)
    assert(!html.contains("role=\"alert\""), html)

  test("a message that the slider's own error hides is said by one of the other fields"):
    def alerts(form: CommandFormHandle[Any, Unit, MixedArgs]) =
      def html[B](field: FormPath[MixedArgs, B]) =
        render(FormUi.fieldErrorsPath[Nothing, MixedArgs, B](form, field))
      List(html(FormPath.select(_.description)), html(FormPath.select(_.optionalQuantity)))
        .map(_.contains("role=\"alert\""))
    assertEquals(alerts(refusedMixed), List(false, false))
    val stricter = refusedMixed.withSliderRules(mixedQuantity, wide)
    assertEquals(
      stricter.errorsOf(mixedQuantity),
      List(SliderError.StepMismatch.atField("quantity"))
    )
    assertEquals(alerts(stricter), List(true, false))

  test("a new submission returns a message from the foot to its fields until it is drawn"):
    val refused = refusedMixed
    val fields = Set("quantity", "description", "optionalQuantity")
    assertEquals(refused.fieldRefusal.map(_.fields), Some(fields))
    val atFoot = refused.unshown(refused.fieldRefusal.get, fields)
    assertEquals(atFoot.formErrors.size, 1)
    val (again, effect) = atFoot.withSliderRules(mixedQuantity, wide).submit
    assertEquals(effect, PageEffect.None)
    assertEquals(again.formErrors, Nil)
    assertEquals(again.fieldRefusal.map(_.fields), Some(fields))

  test("a refused slider that the page does not show needs a notice"):
    val (refused, _) =
      emptyForm.registerSlider(field, fixed, range).setDraft(field, "").submit
    val unshown = FieldRefusals
      .UnshownFields(refused.fieldRefusal.get, Set("quantity"), isFirstDrawing = true)
    assertEquals((unshown.isNoneShown, unshown.hasUncustomized), (true, true))

  test("a fixed thumb can correct a cleared value and the helper renders one linked alert"):
    val form = emptyForm.registerSlider(field, fixed, range).setDraft(field, "")
    assertEquals(form.sliderResult(field), Left(SliderError.Missing))
    val html = render(FormUi.sliderPath(form, field, (_: SliderObservation) => ()))
    assertEquals("id=\"quantity-error\"".r.findAllIn(html).length, 1)
    assert(html.contains("aria-describedby=\"quantity-error\""), html)
    assert(html.contains("role=\"alert\""), html)
    val corrected = form.setSliderInput(field, SliderObservation.Selected("39", false))
    assertEquals(commandArgs(corrected.submit._2), Args(39.0))
