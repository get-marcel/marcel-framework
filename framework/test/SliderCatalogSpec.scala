package marcel.test

import marcel.forms.ValidationCode
import munit.FunSuite

class SliderCatalogSpec extends FunSuite:
  test("Slider field failure resolves from the shipped Portuguese catalog"):
    FrameworkCatalog.assertRenders(
      ValidationCode.InvalidSliderValue.message,
      "Choose a value on the slider scale",
      "Escolha um valor na escala"
    )
