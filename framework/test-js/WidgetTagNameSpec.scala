package marcel.test

import io.circe.Codec
import marcel.interop.{ImperativeWidget, WidgetCodecs, WidgetTagName}
import marcel.runtime.KebabCase
import munit.FunSuite

class WidgetTagNameSpec extends FunSuite:

  private given Codec[Int] = Codec.from(io.circe.Decoder.decodeInt, io.circe.Encoder.encodeInt)

  private def codecs(companion: String): WidgetCodecs[Int, Int] =
    WidgetCodecs(companion, summon[Codec[Int]], summon[Codec[Int]])

  test("a tag is the marcel prefix plus the kebab-cased companion declaration"):
    assertEquals(
      WidgetTagName.fromCompanionClassName("app.SalesChartWidget$").value,
      "marcel-sales-chart-widget"
    )
    assertEquals(WidgetTagName.Prefix, "marcel-")

  test("nesting is part of the derivation, so an enclosing name cannot be dropped"):
    assertEquals(
      WidgetTagName.fromCompanionClassName("app.Reports$ChartWidget$").value,
      "marcel-reports-chart-widget"
    )
    assertEquals(
      WidgetTagName.fromCompanionClassName("app.Sales$ChartWidget$").value,
      "marcel-sales-chart-widget"
    )

  test("two companions that derive one tag are refused at registration, not silently merged"):
    val first = WidgetTagName.fromCompanionClassName("app.SalesChartWidget$")
    val second = WidgetTagName.fromCompanionClassName("app.Sales$ChartWidget$")
    assertEquals(first.value, second.value)
    ImperativeWidget.registerCodecs(first, codecs("app.SalesChartWidget$"))
    val refusal =
      intercept[IllegalStateException](
        ImperativeWidget.registerCodecs(second, codecs("app.Sales$ChartWidget$"))
      )
    assert(refusal.getMessage.contains("app.SalesChartWidget$"), refusal.getMessage)
    assert(refusal.getMessage.contains("app.Sales$ChartWidget$"), refusal.getMessage)
    assert(refusal.getMessage.contains("marcel-sales-chart-widget"), refusal.getMessage)

  test("a widget's codecs round-trip what crosses the element boundary, and refuse what does not"):
    val widgetCodecs = codecs("app.RoundTripWidget$")
    assertEquals(widgetCodecs.decodeProps("7"), 7)
    assertEquals(widgetCodecs.encodeEvent(7).noSpaces, "7")
    val undecodable = intercept[IllegalStateException](widgetCodecs.decodeProps("\"seven\""))
    assert(undecodable.getMessage.contains("props do not decode"), undecodable.getMessage)

  test("an unregistered tag is a programmer error, not an empty widget"):
    val missing = intercept[IllegalStateException](ImperativeWidget.codecsFor("marcel-absent"))
    assert(missing.getMessage.contains("marcel-absent"), missing.getMessage)

  test("kebab-casing splits acronyms and digits the way a reader would"):
    assertEquals(KebabCase.fromClassName("app.SalesChartWidget$"), "sales-chart-widget")
    assertEquals(KebabCase.fromClassName("app.XMLParser$"), "xml-parser")
    assertEquals(KebabCase.fromClassName("app.Outer$Inner$"), "outer-inner")
    assertEquals(KebabCase.fromClassName("app.Chart2D$"), "chart2-d")
    assertEquals(KebabCase.fromClassName("Plain"), "plain")
