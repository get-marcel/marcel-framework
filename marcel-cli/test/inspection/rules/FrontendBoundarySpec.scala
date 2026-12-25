package marcel.cli.inspection.rules

import marcel.cli.report.*
import munit.FunSuite

class FrontendBoundarySpec extends FunSuite:

  test("page code is every js/ source outside the two escape hatches") {
    assertEquals(FrontendBoundary.classify("js/App.scala"), FrontendSource.Page)
    assertEquals(FrontendBoundary.classify("js/pages/HomePage.scala"), FrontendSource.Page)
    assertEquals(FrontendBoundary.classify("js/pages/widgets/Fake.scala"), FrontendSource.Page)
    assertEquals(FrontendBoundary.classify("js/widgets.scala"), FrontendSource.Page)
  }

  test("the escape hatches are exactly js/widgets/ and js/ports/") {
    assertEquals(
      FrontendBoundary.classify("js/widgets/BarcodeScannerWidget.scala"),
      FrontendSource.EscapeHatch
    )
    assertEquals(
      FrontendBoundary.classify("js/ports/GeolocationPort.scala"),
      FrontendSource.EscapeHatch
    )
    assertEquals(FrontendBoundary.EscapeHatchDirectories, List("js/widgets/", "js/ports/"))
  }

  test("a hatch source is where the contract stops looking for the app's own types") {
    assert(FrontendBoundary.isEscapeHatchSource("js/widgets/SalesChartWidget.scala"))
    assert(FrontendBoundary.isEscapeHatchSource("js/ports/ClipboardPort.scala"))
    assert(!FrontendBoundary.isEscapeHatchSource("js/pages/HomePage.scala"))
    assert(!FrontendBoundary.isEscapeHatchSource("shared/Entities.scala"))
  }

  test("sources outside the Scala.js tree are not the boundary's business") {
    assertEquals(FrontendBoundary.classify("shared/Entities.scala"), FrontendSource.Outside)
    assertEquals(FrontendBoundary.classify("jvm/Handlers.scala"), FrontendSource.Outside)
    assertEquals(FrontendBoundary.classify("test-js/PagesSpec.scala"), FrontendSource.Outside)
  }

  test("dom and js symbols are forbidden, however the package object spells them") {
    assert(FrontendBoundary.isForbiddenSymbol("org.scalajs.dom"))
    assert(FrontendBoundary.isForbiddenSymbol("org.scalajs.dom.package$.document"))
    assert(FrontendBoundary.isForbiddenSymbol("org.scalajs.dom.Document.getElementById"))
    assert(FrontendBoundary.isForbiddenSymbol("org.scalajs.dom.HTMLVideoElement"))
    assert(FrontendBoundary.isForbiddenSymbol("scala.scalajs.js"))
    assert(FrontendBoundary.isForbiddenSymbol("scala.scalajs.js.Dynamic$.global"))
    assert(FrontendBoundary.isForbiddenSymbol("scala.scalajs.js.package$.typeOf"))
    assert(FrontendBoundary.isForbiddenSymbol("scala.scalajs.js.Promise"))
  }

  test("Scala.js annotations stay allowed: App.scala needs JSExportTopLevel") {
    assert(!FrontendBoundary.isForbiddenSymbol("scala.scalajs.js.annotation"))
    assert(!FrontendBoundary.isForbiddenSymbol("scala.scalajs.js.annotation.JSExportTopLevel"))
    assert(!FrontendBoundary.isForbiddenSymbol("scala.scalajs.js.annotation.JSGlobal"))
  }

  test("framework and Tyrian symbols are not the browser") {
    assert(!FrontendBoundary.isForbiddenSymbol("marcel.interop.Widget.apply"))
    assert(!FrontendBoundary.isForbiddenSymbol("tyrian.Html$.div"))
    assert(!FrontendBoundary.isForbiddenSymbol("org.scalajs_dom_lookalike.Thing"))
    assert(!FrontendBoundary.isForbiddenSymbol("scala.scalajs.jsx.Thing"))
  }

  test("Tyrian's href attribute is a string URL, whichever module spelling") {
    assert(FrontendBoundary.isHrefAttribute("tyrian.HtmlAttributes.href"))
    assert(FrontendBoundary.isHrefAttribute("tyrian.HtmlAttributes$.href"))
    assert(!FrontendBoundary.isHrefAttribute("tyrian.HtmlAttributes.hreflang"))
    assert(!FrontendBoundary.isHrefAttribute("tyrian.LocationDetails.href"))
  }

  test("Tyrian's pushUrl and loadUrl navigate by string; back and forward take none") {
    assert(FrontendBoundary.isStringNavigation("tyrian.Nav$.pushUrl"))
    assert(FrontendBoundary.isStringNavigation("tyrian.Nav.loadUrl"))
    assert(!FrontendBoundary.isStringNavigation("tyrian.Nav$.back"))
    assert(!FrontendBoundary.isStringNavigation("tyrian.Nav$.forward"))
    assert(!FrontendBoundary.isStringNavigation("app.Nav$.pushUrl"))
  }

  test("a builder is told the attribute's name by name, by pairs or by a spec") {
    assertEquals(
      FrontendBoundary.attributeNameFormOf("tyrian.AttributeSyntax$.attribute"),
      Some(AttributeNameForm.ByName)
    )
    assertEquals(
      FrontendBoundary.attributeNameFormOf("tyrian.Attribute.<init>"),
      Some(AttributeNameForm.ByName)
    )
    assertEquals(
      FrontendBoundary.attributeNameFormOf("tyrian.AttributeSyntax.attributes"),
      Some(AttributeNameForm.ByPairs)
    )
    assertEquals(
      FrontendBoundary.attributeNameFormOf("tyrian.Property$.fromString"),
      Some(AttributeNameForm.BySpec)
    )
    assertEquals(FrontendBoundary.attributeNameFormOf("tyrian.AttributeSyntax.onEvent"), None)
    assertEquals(FrontendBoundary.attributeNameFormOf("app.Links.attribute"), None)
  }

  test("a pair is written with an arrow or as a tuple, whichever module spelling") {
    assertEquals(FrontendBoundary.pairFormOf("scala.Predef$.ArrowAssoc.->"), Some(PairForm.Arrow))
    assertEquals(FrontendBoundary.pairFormOf("scala.Tuple2$.apply"), Some(PairForm.Tuple))
    assertEquals(FrontendBoundary.pairFormOf("scala.Tuple2.<init>"), Some(PairForm.Tuple))
    assertEquals(FrontendBoundary.pairFormOf("scala.Tuple3$.apply"), None)
    assertEquals(FrontendBoundary.pairFormOf("app.Pairs.->"), None)
  }

  test("a fromString spec sets href only when its name before = is href") {
    assert(FrontendBoundary.isHrefSpec("href=/recipes"))
    assert(FrontendBoundary.isHrefSpec("HREF=#/a=b"))
    assert(!FrontendBoundary.isHrefSpec("href"))
    assert(!FrontendBoundary.isHrefSpec("title=href"))
    assert(!FrontendBoundary.isHrefSpec("hreflang=pt"))
  }

  test("href names the attribute in any letter case, and nothing longer does") {
    assert(FrontendBoundary.isHrefName("href"))
    assert(FrontendBoundary.isHrefName("HREF"))
    assert(!FrontendBoundary.isHrefName("hreflang"))
    assert(!FrontendBoundary.isHrefName("title"))
  }

  test("a normalized name drops the module markers TASTy spells symbols with") {
    assertEquals(
      FrontendBoundary.normalize("app.ClipboardPort$.request"),
      "app.ClipboardPort.request"
    )
    assertEquals(FrontendBoundary.normalize("app.ClipboardPort$"), "app.ClipboardPort")
    assertEquals(FrontendBoundary.normalize("org.scalajs.dom"), "org.scalajs.dom")
  }

  test("every violation names a distinct code and says how to fix it") {
    val codes = FrontendBoundaryViolation.values.map(_.code).toList
    assertEquals(
      codes,
      List(
        InspectionCode.FrontendBoundaryViolation,
        InspectionCode.FrontendHatchPublicMember,
        InspectionCode.FrontendHatchLeak,
        InspectionCode.FrontendStringUrl
      )
    )
    assertEquals(codes.distinct, codes)
    assert(FrontendBoundaryViolation.values.forall(_.hint.nonEmpty))
  }
