package marcel.ui

import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages, t}
import munit.FunSuite
import tyrian.*

class SliderSpec extends FunSuite:
  enum Msg:
    case Selected(observation: SliderObservation)

  private val range = new SliderRangeEvaluator:
    def nativeDefault(rules: SliderRules): Double =
      if rules == SliderRules(0, 100, 5) then 50.0
      else
        throw new IllegalArgumentException(
          s"Unexpected default: ${rules.min}:${rules.max}:${rules.step}"
        )

    def normalized(value: Double, rules: SliderRules): Double =
      if rules == SliderRules(0, 100, 5) && value == 23.0 then 25.0
      else if rules == SliderRules(0, 100, 5) && (value == 25.0 || value == 50.0) then value
      else if rules == SliderRules(0, 100, 1) && value == 23.0 then 23.0
      else throw new IllegalArgumentException(s"Unexpected normalization: $value")

  override def afterEach(context: AfterEach): Unit = I18n.install(Messages.source)

  test("SliderRules rejects malformed author configuration"):
    assertEquals(
      intercept[IllegalArgumentException](SliderRules(Double.NaN, 100, 1)).getMessage,
      "requirement failed: Slider min must be finite"
    )
    assertEquals(
      intercept[IllegalArgumentException](SliderRules(0, Double.PositiveInfinity, 1)).getMessage,
      "requirement failed: Slider max must be finite"
    )
    assertEquals(
      intercept[IllegalArgumentException](SliderRules(10, 5, 1)).getMessage,
      "requirement failed: Slider min must not exceed max"
    )
    assertEquals(
      intercept[IllegalArgumentException](SliderRules(0, 100, 0)).getMessage,
      "requirement failed: Slider step must be positive and finite"
    )
    assertEquals(
      intercept[IllegalArgumentException](SliderRules(0, 100, Double.NaN)).getMessage,
      "requirement failed: Slider step must be positive and finite"
    )

  test("Slider errors retain literal field codes and messages"):
    val cases = List(
      (SliderError.Missing, "REQUIRED_FIELD_MISSING", "This field is required"),
      (SliderError.Invalid, "TYPE_MISMATCH", "Invalid value"),
      (SliderError.BelowMinimum, "INVALID_SLIDER_VALUE", "Choose a value on the slider scale"),
      (SliderError.AboveMaximum, "INVALID_SLIDER_VALUE", "Choose a value on the slider scale"),
      (SliderError.StepMismatch, "INVALID_SLIDER_VALUE", "Choose a value on the slider scale")
    )
    cases.foreach { (sliderError, code, message) =>
      val failure = sliderError.atField("quantity")
      assertEquals(failure.field, "quantity")
      assertEquals(failure.code.value, code)
      assertEquals(t(failure.message), message)
    }

  test("finite fixed and decimal rules are valid"):
    assertEquals(SliderRules(39, 39, 1).min, 39.0)
    assertEquals(SliderRules(0.10000000000000002, 1, 0.1).step, 0.1)

  test("rendered range owns bounds, step and value"):
    val output = render(
      Slider.render(
        SliderRules(0, 100, 5),
        50,
        Msg.Selected.apply,
        "volume",
        "volume",
        false,
        "",
        Nil
      )
    )
    assert(output.contains("type=\"range\""))
    assert(output.contains("value=\"50\""))
    assert(output.contains("min=\"0\""))
    assert(output.contains("max=\"100\""))
    assert(output.contains("step=\"5\""))

  test("public Slider renders its translated linked alert and requires an element ID"):
    val catalog = Catalog(
      Locale.PtBr,
      Map("Choose a value on the slider scale" -> CatalogEntry.Text("Escolha um valor na escala")),
      Map.empty
    )
    I18n.install(Messages.of(Locale.PtBr, catalog))
    val invalid = SliderSelection.from(23, SliderRules(0, 100, 5), range)
    val invalidHtml =
      render(Slider(invalid, Msg.Selected.apply, elemId = "level", name = "quantity"))
    assert(invalidHtml.contains("id=\"level-error\""), invalidHtml)
    assert(invalidHtml.contains("aria-describedby=\"level-error\""), invalidHtml)
    assert(invalidHtml.contains("aria-invalid=\"true\""), invalidHtml)
    assert(invalidHtml.contains("role=\"alert\""), invalidHtml)
    assert(invalidHtml.contains("Escolha um valor na escala"), invalidHtml)
    val validHtml = render(
      Slider(
        SliderSelection.from(25, SliderRules(0, 100, 5), range),
        Msg.Selected.apply,
        elemId = "level"
      )
    )
    assert(validHtml.contains("type=\"range\""), validHtml)
    assert(validHtml.contains("value=\"25\""), validHtml)
    assert(!validHtml.contains("aria-invalid=\"true\""), validHtml)
    assertEquals(
      intercept[IllegalArgumentException](
        Slider(invalid, Msg.Selected.apply, elemId = "")
      ).getMessage,
      "requirement failed: Slider elemId must be non-empty"
    )

  test("unrelated key observation does not change current selection"):
    val selection = SliderSelection.from(25, SliderRules(), range)
    assertEquals(selection.updated(SliderObservation.Ignored), selection)

  test("selection reports missing, invalid, bounds, and step errors"):
    val rules = SliderRules(0, 100, 5)
    assertEquals(SliderSelection.initial(rules, range).result, Right(50.0))
    val valid = SliderSelection.from(25, rules, range)
    assertEquals(valid.result, Right(25.0))
    assertEquals(
      valid.updated(SliderObservation.Selected("", false)).result,
      Left(SliderError.Missing)
    )
    assertEquals(
      valid.updated(SliderObservation.Selected("", true)).result,
      Left(SliderError.Invalid)
    )
    assertEquals(
      valid.updated(SliderObservation.Selected("abc", false)).result,
      Left(SliderError.Invalid)
    )
    assertEquals(SliderSelection.from(-1, rules, range).result, Left(SliderError.BelowMinimum))
    assertEquals(SliderSelection.from(150, rules, range).result, Left(SliderError.AboveMaximum))
    assertEquals(SliderSelection.from(23, rules, range).result, Left(SliderError.StepMismatch))

  test("selection keeps raw input under new rules and ignores unchanged valid observations"):
    val rules = SliderRules(0, 100, 5)
    val selection = SliderSelection.from(25, rules, range)
    val same = selection.updated(SliderObservation.Selected("25", false))
    assertEquals(same, selection)
    val changed = same.updated(SliderObservation.Selected("23", false))
    assertEquals(changed.result, Left(SliderError.StepMismatch))
    assertEquals(changed.withRules(SliderRules(0, 100, 1)).result, Right(23.0))
    assertEquals(SliderSelection.from(25, rules, range), selection)
    assertEquals(SliderSelection.from(25, rules, range).hashCode, selection.hashCode)
