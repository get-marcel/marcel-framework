package marcel.cli.inspection.rules

import marcel.cli.inspection.*
import marcel.cli.report.*
import munit.FunSuite

class FrontendBoundaryRuleSpec extends FunSuite:

  private val marcelStub =
    """package marcel.interop {

abstract class ImperativeWidget[Props, WidgetEvent]:
  def mount(props: Props): Unit
  def propsChanged(props: Props): Unit
  def unmount(): Unit
  protected def emit(widgetEvent: WidgetEvent): Unit = ()

abstract class Widget[W]:
  def apply[Props, WidgetEvent, Msg](props: Props, cls: String = "")(
      onWidgetEvent: WidgetEvent => Msg
  ): List[Msg] = Nil

abstract class RequestPort[Command, Reply]:
  protected def handle(command: Command): Reply
  final def request[Msg](command: Command)(toMsg: Reply => Msg): Msg = toMsg(handle(command))

abstract class SubscriptionPort[In]:
  protected def start(emit: In => Unit): Unit
  final def subscribe: List[In] = Nil

}

package marcel {

abstract class Port

}

package marcel.codec {

trait MarcelCodec[A]

object MarcelCodec:
  def derived[A]: MarcelCodec[A] = new MarcelCodec[A] {}

}
"""

  private val domStub =
    """package org.scalajs.dom

class HTMLVideoElement:
  def play(): Unit = ()

object document:
  def getElementById(elementId: String): HTMLVideoElement = HTMLVideoElement()

object window:
  def innerWidth: Int = 0
"""

  private val chartWidget =
    """//> using target.platform scala-js

package app

import marcel.interop.{ImperativeWidget, Widget}
import org.scalajs.dom

final case class Bar(label: String, value: Double)

final case class ChartProps(bars: List[Bar]):
  def total: Double = bars.map(_.value).sum
  def measuredAgain: Int = dom.window.innerWidth

object ChartProps:
  def measure(): ChartProps = ChartProps(List(Bar("now", dom.window.innerWidth.toDouble)))

enum ChartEvent:
  case BarClicked(index: Int)

final class SalesChartWidget extends ImperativeWidget[ChartProps, ChartEvent]:
  private var preview: Option[dom.HTMLVideoElement] = None

  def mount(props: ChartProps): Unit =
    preview = Some(dom.document.getElementById("anything"))
    emit(ChartEvent.BarClicked(props.bars.size))

  def propsChanged(props: ChartProps): Unit = emit(ChartEvent.BarClicked(props.bars.size))

  def unmount(): Unit = preview = None

object SalesChartWidget extends Widget[SalesChartWidget]
"""

  private val clipboardPort =
    """//> using target.platform scala-js

package app

import marcel.interop.RequestPort

enum ClipboardCommand:
  case Read

enum ClipboardReply:
  case Text(value: String)
  case Unavailable

object ClipboardPort extends RequestPort[ClipboardCommand, ClipboardReply]:
  type Outcome = ClipboardReply
  object Limits:
    val maxLength: Int = 1024
  def isSupported: Boolean = BrowserSupport.isSecureContext
  private def isSecure: Boolean = BrowserSupport.isSecureContext
  protected def readNow(): String = "read"
  private[app] def readSoon(): String = "later"

  protected def handle(command: ClipboardCommand): ClipboardReply = command match
    case ClipboardCommand.Read =>
      if isSecure && isSupported then ClipboardReply.Text(readNow() + readSoon())
      else ClipboardReply.Unavailable
"""

  private val statusPort =
    """//> using target.platform scala-js

package app

object StatusPort extends marcel.Port:
  def isOnline: Boolean = true
"""

  private val browserSupport =
    """//> using target.platform scala-js

package app

import scala.scalajs.js

object BrowserSupport:
  def isSecureContext: Boolean = js.typeOf(js.Dynamic.global.isSecureContext) != "undefined"
"""

  private val goodPage =
    """//> using target.platform scala-js

package app

enum Msg:
  case Pasted(reply: ClipboardReply)
  case Charted(event: ChartEvent)

object GoodPage:
  def copyRequest: Msg = ClipboardPort.request(ClipboardCommand.Read)(Msg.Pasted(_))

  def chart: List[Msg] =
    SalesChartWidget(ChartProps(List(Bar("Jan", 1.0))), cls = "block")(Msg.Charted(_))

  def barCount(props: ChartProps): Int = props.bars.size
"""

  private val badPage =
    """//> using target.platform scala-js

package app

import org.scalajs.dom
import scala.scalajs.js

object BadPage:
  def awaitVideo(): Boolean =
    val element = dom.document.getElementById("scanner-video")
    val detector = js.Dynamic.global.BarcodeDetector
    element.play()
    !js.isUndefined(detector)
"""

  private val leakPage =
    """//> using target.platform scala-js

package app

object LeakPage:
  def canPaste: Boolean = BrowserSupport.isSecureContext
  def freshProps: ChartProps = ChartProps.measure()
  def widthNow(props: ChartProps): Int = props.measuredAgain
  def sum(props: ChartProps): Double = props.total
"""

  private val viewportData =
    """//> using target.platform scala-js

package app

import marcel.codec.MarcelCodec
import org.scalajs.dom

final case class SavedView(zoom: Int) derives MarcelCodec

final case class Viewport(width: Int)

object Viewport:
  given current: Viewport = Viewport(dom.window.innerWidth)
"""

  private val appEntrypoint =
    """//> using target.platform scala-js

package app

import scala.scalajs.js.annotation.JSExportTopLevel

object AppEntrypoint:
  @JSExportTopLevel("MarcelApp")
  def launch(): Unit = ()
"""

  private lazy val diagnostics: List[Diagnostic] = inspected._1

  private lazy val contractEnums: List[String] = inspected._2

  private lazy val inspected: (List[Diagnostic], List[String]) =
    AppWorkspace.inspectedScalaJs("marcel-frontend-boundary")(
      "shared/marcel.scala" -> marcelStub,
      "shared/dom.scala" -> domStub,
      "js/widgets/SalesChartWidget.scala" -> chartWidget,
      "js/ports/ClipboardPort.scala" -> clipboardPort,
      "js/ports/BrowserSupport.scala" -> browserSupport,
      "js/ports/StatusPort.scala" -> statusPort,
      "js/ports/ViewportData.scala" -> viewportData,
      "js/pages/GoodPage.scala" -> goodPage,
      "js/pages/BadPage.scala" -> badPage,
      "js/pages/LeakPage.scala" -> leakPage,
      "js/App.scala" -> appEntrypoint
    ) { (_, inspected) =>
      (AppWorkspace.ran(inspected.frontendBoundary), inspected.contract.enums.map(_.ref))
    }

  private def codesIn(file: String): List[DiagnosticCode] =
    diagnostics.filter(_.path == file).map(_.code)

  private def messagesOf(violation: FrontendBoundaryViolation): List[String] =
    diagnostics.filter(_.code == violation.code).map(_.message)

  test("page code reaching for the browser is reported once per line") {
    assertEquals(
      codesIn("js/pages/BadPage.scala"),
      List.fill(4)(FrontendBoundaryViolation.BrowserAccessInPage.code),
      clues(diagnostics)
    )
  }

  test("a hatch object may add only private or protected members of its own, of any kind") {
    assertEquals(
      messagesOf(FrontendBoundaryViolation.PublicHatchMember).map(_.split(' ').last),
      List("Outcome", "Limits", "isSupported", "readSoon"),
      clues(diagnostics)
    )
  }

  test("a public member of a page-visible hatch data type may not reach the browser either") {
    assertEquals(
      codesIn("js/widgets/SalesChartWidget.scala"),
      List.fill(2)(FrontendBoundaryViolation.BrowserAccessInPage.code),
      clues(diagnostics)
    )
    assert(
      messagesOf(FrontendBoundaryViolation.BrowserAccessInPage)
        .exists(_.startsWith("app.ChartProps.measure, which page code can name,")),
      clues(diagnostics)
    )
  }

  test("a given of page-visible hatch data may not reach the browser; a derived codec passes") {
    assertEquals(
      diagnostics
        .filter(_.path == "js/ports/ViewportData.scala")
        .map(finding => (finding.code, finding.message)),
      List(
        (
          FrontendBoundaryViolation.BrowserAccessInPage.code,
          "app.Viewport.current, which page code can name, references org.scalajs.dom.window.innerWidth"
        )
      ),
      clues(diagnostics)
    )
  }

  test("a page naming a hatch directory's helper object is the leak backstop") {
    assertEquals(
      codesIn("js/pages/LeakPage.scala"),
      List(FrontendBoundaryViolation.HatchLeak.code),
      clues(diagnostics)
    )
    assertEquals(
      messagesOf(FrontendBoundaryViolation.HatchLeak),
      List("page code names app.BrowserSupport.isSecureContext from a hatch module"),
      clues(diagnostics)
    )
  }

  test("a widget's and a port's own browser calls are what the hatches are for") {
    assertEquals(
      codesIn("js/ports/ClipboardPort.scala").distinct,
      List(InspectionCode.FrontendHatchPublicMember)
    )
    assertEquals(codesIn("js/ports/BrowserSupport.scala"), Nil, clues(diagnostics))
  }

  test("an ImperativeWidget class and a Port object are not hatch bases, so their members pass") {
    val publicHatchMembers = messagesOf(FrontendBoundaryViolation.PublicHatchMember)
    assert(!publicHatchMembers.exists(_.contains("SalesChartWidget")), clues(diagnostics))
    assertEquals(codesIn("js/ports/StatusPort.scala"), Nil, clues(diagnostics))
  }

  private val mapWidget =
    """//> using target.platform scala-js

package app

import marcel.interop.{ImperativeWidget, Widget}

final class MapWidget extends ImperativeWidget[Int, Int]:
  def mount(props: Int): Unit = ()
  def propsChanged(props: Int): Unit = ()
  def unmount(): Unit = ()

object MapWidget extends Widget[MapWidget]:
  def zoomLevel: Int = 3
"""

  private val tickPort =
    """//> using target.platform scala-js

package app

import marcel.interop.SubscriptionPort

object TickPort extends SubscriptionPort[Int]:
  def intervalMillis: Int = 1000
  protected def start(emit: Int => Unit): Unit = emit(intervalMillis)
"""

  private lazy val hatchBaseDiagnostics: List[Diagnostic] =
    AppWorkspace.inspectedScalaJs("marcel-frontend-hatch-bases")(
      "shared/marcel.scala" -> marcelStub,
      "shared/dom.scala" -> domStub,
      "js/widgets/MapWidget.scala" -> mapWidget,
      "js/ports/TickPort.scala" -> tickPort,
      "js/App.scala" -> appEntrypoint
    )((_, inspected) => AppWorkspace.ran(inspected.frontendBoundary))

  test("a Widget companion and a SubscriptionPort object are hatch bases too") {
    assertEquals(
      hatchBaseDiagnostics
        .filter(_.code == FrontendBoundaryViolation.PublicHatchMember.code)
        .map(diagnostic => diagnostic.path -> diagnostic.message.split(' ').last),
      List(
        "js/ports/TickPort.scala" -> "intervalMillis",
        "js/widgets/MapWidget.scala" -> "zoomLevel"
      ),
      clues(hatchBaseDiagnostics)
    )
  }

  test("a clean page names its channels, its hatch data types and their own members") {
    assertEquals(codesIn("js/pages/GoodPage.scala"), Nil, clues(diagnostics))
  }

  test("the Scala.js export annotation App.scala needs is not browser access") {
    assertEquals(codesIn("js/App.scala"), Nil, clues(diagnostics))
  }

  test("every diagnostic carries the source location and the hint its violation states") {
    assert(diagnostics.nonEmpty)
    diagnostics.foreach { diagnostic =>
      assertEquals(diagnostic.source.map(_.file), Some(diagnostic.path), clues(diagnostic))
      assert(diagnostic.source.exists(_.line > 0), clues(diagnostic))
      assertEquals(diagnostic.severity, Severity.Error, clues(diagnostic))
      assertEquals(
        diagnostic.hint,
        FrontendBoundaryViolation.values.find(_.code == diagnostic.code).map(_.hint),
        clues(diagnostic)
      )
    }
  }

  test("a hatch's own types are transport, not the app's contract") {
    assert(contractEnums.contains("Msg"), clues(contractEnums))
    assertEquals(
      contractEnums.filter(Set("ChartEvent", "ClipboardCommand", "ClipboardReply")),
      Nil,
      clues(contractEnums)
    )
  }

  test("two rules firing on one line are both reported, so one fix does not hide the other") {
    assertEquals(
      diagnostics
        .map(diagnostic => (diagnostic.code, diagnostic.path, diagnostic.source.map(_.line)))
        .distinct
        .size,
      diagnostics.size,
      clues(diagnostics)
    )
  }

  private val stringLinkPage =
    """//> using target.platform scala-js

package app

import tyrian.*
import tyrian.Html.*

object MenuPage:
  private final val linkAttributeName = "href"

  val recipesLink = a(href := "#/recipes")(text("Recipes"))
  val qualifiedLink = tyrian.Html.href := "#/orders"
  val positionalAttribute = attribute("href", "#/recipes")
  val namedAttribute = attribute(name = "href", value = "#/recipes")
  val reorderedAttribute = attribute(value = "#/recipes", name = "href")
  val constantAttribute = attribute(linkAttributeName, "#/recipes")
  val syntaxObjectAttribute = AttributeSyntax.attribute("href", "#/recipes")
  val upperCaseAttribute = Attribute("HREF", "#/orders")
  val constructedAttribute = new Attribute("href", "#/orders")
  val attributeName = attr("href") := "#/orders"
  val propertyLink = property("href", "#/orders")
  val propertyName = prop("href") := "#/orders"
  val propertyString = PropertyString("href", "#/orders")
  val constructedPropertyString = new PropertyString("href", "#/orders")
  val propertyApply = Property("href", "#/orders")
  val constructedAttributeName = new AttributeName("href") := "#/orders"
  val constructedPropertyName = new PropertyName("href") := "#/orders"
  val arrowPairs = a(attributes("href" -> "#/recipes")*)(text("Recipes"))
  val tuplePairs = attributes(("class", "link"), ("href", "#/recipes"))
  val listedPairs = AttributeSyntax.attributes(List("href" -> "#/recipes"))
  val propertyPairs = properties("href" -> "#/orders")
  val attributeSpec = Attribute.fromString("href=#/recipes")
  val propertySpec = Property.fromString("href=#/orders")

  val caption = title := "Recipes"
  val captionByName = attribute("title", "Recipes")
  val captionPairs = attributes("title" -> "Recipes")
  val captionSpec = Attribute.fromString("title=Recipes")
  val captionNamedHref = attributes("title" -> "href")
  val dataKindNamedHref = attributes(("data-kind", "Href"))
  val language = hreflang := "pt-BR"
  val anchorWithoutLink = a(_class := "plain")(text("Recipes"))
"""

  private val linkWidget =
    """//> using target.platform scala-js

package app

import tyrian.Html.*

object MapLinks:
  val openInMaps = href := "https://maps.example.com"
"""

  private val checkoutPage =
    """//> using target.platform scala-js

package app

import cats.effect.IO
import tyrian.Nav
import tyrian.Nav.loadUrl

object CheckoutPage:
  val pushedRecipes = Nav.pushUrl[IO]("/recipes")
  val loadedCheckout = Nav.loadUrl[IO]("https://checkout.example.com")
  val importedLoad = loadUrl[IO]("https://checkout.example.com")
  val qualifiedPush = tyrian.Nav.pushUrl[IO]("/orders")
  val wentBack = Nav.back[IO]
  val wentForward = Nav.forward[IO]
"""

  private val checkoutRedirect =
    """//> using target.platform scala-js

package app

import cats.effect.IO
import tyrian.{Cmd, Nav}

object CheckoutRedirect:
  val toProvider = Nav.loadUrl[IO]("https://checkout.example.com")

object ProviderRedirectPort extends marcel.interop.RequestPort[Unit, Unit]:
  protected def handle(command: Unit): Unit = ()
  given providerRedirect: Cmd[IO, Nothing] = Nav.loadUrl[IO]("https://checkout.example.com")

final case class CheckoutSession(url: String):
  val open = Nav.loadUrl[IO](url)
  given checkoutOpening: Cmd[IO, Nothing] = Nav.loadUrl[IO](url)
"""

  private val tyrianDependency = "//> using dep \"io.indigoengine::tyrian::0.14.0\""

  private lazy val stringUrlDiagnostics: List[Diagnostic] =
    AppWorkspace.inspectedScalaJs("marcel-frontend-string-url", List(tyrianDependency))(
      "shared/marcel.scala" -> marcelStub,
      "shared/Recipe.scala" -> "package app\n\nfinal case class Recipe(name: String)\n",
      "js/pages/MenuPage.scala" -> stringLinkPage,
      "js/pages/CheckoutPage.scala" -> checkoutPage,
      "js/ports/CheckoutRedirect.scala" -> checkoutRedirect,
      "js/widgets/MapLinks.scala" -> linkWidget
    )((_, inspected) => AppWorkspace.ran(inspected.frontendBoundary))

  private def linesDeclaring(source: String, names: Set[String]): List[Int] =
    source.linesIterator.zipWithIndex.collect {
      case (line, index)
          if names.exists(name =>
            line.trim.startsWith(s"val $name ") || line.trim.startsWith(s"given $name:")
          ) =>
        index + 1
    }.toList

  test("page code that sets a link URL as a string is reported by symbol, once per line") {
    val stringUrls =
      stringUrlDiagnostics
        .filter(_.code == FrontendBoundaryViolation.StringUrlInPage.code)
        .filter(_.path == "js/pages/MenuPage.scala")
    val expectedLines = linesDeclaring(
      stringLinkPage,
      Set(
        "recipesLink",
        "qualifiedLink",
        "positionalAttribute",
        "namedAttribute",
        "reorderedAttribute",
        "constantAttribute",
        "syntaxObjectAttribute",
        "upperCaseAttribute",
        "constructedAttribute",
        "attributeName",
        "propertyLink",
        "propertyName",
        "propertyString",
        "constructedPropertyString",
        "propertyApply",
        "constructedAttributeName",
        "constructedPropertyName",
        "arrowPairs",
        "tuplePairs",
        "listedPairs",
        "propertyPairs",
        "attributeSpec",
        "propertySpec"
      )
    )
    assertEquals(stringUrls.flatMap(_.source.map(_.line)), expectedLines, clues(stringUrls))
  }

  test("a string URL finding names how the page set it and the typed forms that replace it") {
    val messages = stringUrlDiagnostics.map(_.message)
    assert(messages.contains("page code sets a link URL as a string with Tyrian's href attribute"))
    assert(messages.contains("page code sets a link URL as a string with attribute(\"href\", ...)"))
    assert(messages.contains("page code sets a link URL as a string with Attribute(\"href\", ...)"))
    assert(
      messages.contains("page code sets a link URL as a string with attributes(\"href\" -> ...)")
    )
    assert(
      messages.contains(
        "page code sets a link URL as a string with Attribute.fromString(\"href=...\")"
      )
    )
    assert(
      stringUrlDiagnostics.forall(
        _.hint.exists(hint =>
          List("urlFor", "UrlString", "StoredFileRef", "DownloadFile").forall(hint.contains)
        )
      )
    )
  }

  test("a widget may still set href itself") {
    assertEquals(
      stringUrlDiagnostics.filter(_.path.startsWith("js/widgets/")),
      Nil,
      clues(stringUrlDiagnostics)
    )
  }

  test("page code that navigates to a string URL through Tyrian's Nav is reported by symbol") {
    val stringNavigations =
      stringUrlDiagnostics.filter(_.path == "js/pages/CheckoutPage.scala")
    assertEquals(
      stringNavigations.flatMap(_.source.map(_.line)),
      linesDeclaring(
        checkoutPage,
        Set("pushedRecipes", "loadedCheckout", "importedLoad", "qualifiedPush")
      ),
      clues(stringNavigations)
    )
    assertEquals(
      stringNavigations.map(_.message).distinct,
      List(
        "page code navigates to a string URL with Nav.pushUrl",
        "page code navigates to a string URL with Nav.loadUrl"
      )
    )
    assert(
      stringNavigations.forall(_.hint.exists(_.contains("PageEffect.Navigate(target)"))),
      clues(stringNavigations)
    )
  }

  test(
    "a port, given members included, may navigate to a string URL; data a page can name may not"
  ) {
    val portFindings = stringUrlDiagnostics.filter(_.path.startsWith("js/ports/"))
    assertEquals(
      portFindings.map(finding => (finding.code, finding.source.map(_.line))),
      linesDeclaring(checkoutRedirect, Set("open", "checkoutOpening")).map(line =>
        (FrontendBoundaryViolation.StringUrlInPage.code, Some(line))
      ),
      clues(portFindings)
    )
    assertEquals(
      portFindings.map(_.message),
      List(
        "app.CheckoutSession.open, which page code can name, navigates to a string URL with Nav.loadUrl",
        "app.CheckoutSession.checkoutOpening, which page code can name, navigates to a string URL with Nav.loadUrl"
      )
    )
  }
