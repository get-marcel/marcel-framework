---
name: "js-integration"
description: "Use when a Tyrian page needs imperative JavaScript: a browser API with a lifetime (camera, microphone, geolocation, audio, canvas loop, observer, WebRTC), a third-party library vendored as a `.min.js` (chart, map, rich-text editor, barcode/QR/PDF decoder, drag-and-drop, date picker), or any Promise-, callback- or handle-based object. Two escape hatches only: a custom imperative widget in `js/widgets/` for anything owning a browser resource or library instance, a port in `js/ports/` for imperative work with no DOM of its own. How to vendor a library under `web/assets/vendor/`; what the app CSP forbids (CDN, ES-module-only builds, eval, WASM)."
---

# js-integration — imperative JavaScript behind one of two escape hatches

Tyrian's loop is pure; a camera stream, a Chart.js instance, an editor, a
geolocation watch are not. Page code sees only Scala values. Everything
imperative goes through one of exactly two hatches, and `marcel
app verify` fails the build when it does not.

Every literal a person reads below stands for `t(Copy.x)` (the `i18n` skill).

## The boundary

| Directory | What lives there |
|---|---|
| `js/widgets/` | **Custom imperative widgets.** A custom element that owns one browser resource or library instance for exactly as long as it is on the page. |
| `js/ports/` | **Ports.** Imperative work with no DOM of its own — clipboard, geolocation, notifications, storage. |
| everywhere else under `js/` | **Page code.** `Model`, `update`, `view`, `subscriptions`, `App.scala`. Only Scala values. |

Inside a hatch, `org.scalajs.dom` and `scala.scalajs.js` are welcome:
`@js.native` facades, `js.Dynamic.literal` options, `IO.fromPromise`, handles,
library instances. None of it crosses out. What crosses out is typed Scala
data — case classes and enums — and nothing else. Never a handle, a
`js.Object`, a `js.Promise`, a `Throwable` or an error string.

Four things the check reports, all blocking:

- **`FRONTEND_BOUNDARY_VIOLATION`** — page code naming `org.scalajs.dom` or
  `scala.scalajs.js`. (`scala.scalajs.js.annotation` is exempt; `App.scala`
  needs `@JSExportTopLevel`.)
- **`FRONTEND_HATCH_PUBLIC_MEMBER`** — a widget companion or port object
  declaring a member of its own that is not `private` or `protected`. A page
  reaches a hatch only through the channels the framework base defines.
  `private[app]` counts as public: every app source is `package app`, so it
  hides nothing.
- **`FRONTEND_HATCH_LEAK`** — a page naming a plain helper object that lives
  in a hatch directory. Two hatches may share such a helper; a page may not
  see it.
- **`FRONTEND_STRING_URL`** — page code linking or navigating by a string URL;
  the spellings and typed targets are in `frontend-tyrian`, "Navigation links".
  Code under `js/widgets/` or `js/ports/` may set its own `href` or load
  another site (`dom.window.location.assign(url)` for an SDK redirect from a
  port); a page of this app is always opened with `PageEffect.Navigate`, since
  only the shell renders it.

A data type declared at the top of a hatch file is page-visible by design — a
page builds props with it and matches events on it — so it is held to the page's
rule too: `FRONTEND_BOUNDARY_VIOLATION` fires on a public member of one that
reaches the browser, and `FRONTEND_STRING_URL` on one that links or navigates by
string. `case class ChartProps(bars: List[Bar]): def total =
bars.map(_.value).sum` is fine; `def width = dom.window.innerWidth` is not.

Run it yourself before you hand the work back:

```console
marcel app verify
```

## Decision rule

**First: has the framework already got it?** These need no hatch at all — the
page names them directly (`frontend-tyrian`):

| The page needs… | Use |
|---|---|
| Focus, blur, scroll into view, select text | `ElementPort.run(ElementCommand.Focus("email"))` |
| Copy to or read the clipboard | `ClipboardPort.run(…)` / `ClipboardPort.request(…)(Msg.Pasted(_))` |
| A global keystroke, or the viewport size | `KeyPressPort.subscribe` / `ViewportResizePort.subscribe` |
| A timer | `Sub.every` |
| Open an external URL | `Link(UrlString("https://..."), attrs = List(target := "_blank"))` — no port |
| Write an email or call a number | `Link(email)` / `Link(phone)` with an `Email` / `PhoneNumber` — no port |
| Download something the page can already render | `Link(DownloadFile(fileName, DownloadContent.Text(csv, TextMediaType.Csv)))` — no port |
| Open or download a stored file | `Link(file)` with a `StoredFileRef` — no port |
| Render Markdown or LaTeX math, such as an LLM reply | `Markdown(content)` (`ui-kit`) — no hatch; vendor `marked` and KaTeX as the `llms` skill lists |

Otherwise it is one of the two hatches:

| The page needs… | Shape |
|---|---|
| **Anything that owns a browser resource or a library instance, or draws** | **A widget in `js/widgets/`** |
| **A one-shot imperative call answered once** (a permission prompt, a native share sheet) | **`RequestPort` in `js/ports/`** |
| **A source that emits over time and must be released** (`watchPosition`, an observer) | **`SubscriptionPort` in `js/ports/`** |

The first question is "does it have DOM of its own?" — if yes it is a widget,
however small. The second is "is it one answer or a stream?" — `RequestPort`
or `SubscriptionPort`. `run` sends a command whose reply the page has nothing
to do with; a failure the page must ACT on is a case of the reply, and acting
on it means `request`.

## Where the JavaScript comes from

**Native browser globals.** Prefer `org.scalajs.dom`'s facades. For an API it
lacks, declare a facade for exactly what you call and feature-detect with
`js.typeOf(js.Dynamic.global.X) != "undefined"` — the one probe that survives
an undeclared global; a bare read throws `ReferenceError`.

**Third-party libraries: vendor an unmodified build.** The app is served with
`Content-Security-Policy: script-src 'self'`. The path, verified end to end:

1. Pick the **UMD / IIFE build** — the file that assigns a global
   (`window.Chart`, `window.ZXing`, `window.L`): `dist/<lib>.umd.min.js`,
   `umd/index.min.js`, `dist/<lib>.min.js`. An `esm/` build cannot load (see
   "Not possible today").
2. Copy it unmodified to **`web/assets/vendor/<lib>@<version>.min.js`**.
   `web/assets/` is the only `web/` subtree the framework serves (as
   `/assets/...`); `web/vendor/` is a 404. The version in the filename is the
   cache key — assets are served `no-cache` with no `?v=`.
3. Load it **before `app.js`** in `web/index.html` (app-editable; classic
   scripts run in document order):
   ```html
   <script src="/assets/vendor/chart.js@4.5.1.umd.min.js"></script>
   <script src="app.js"></script>
   <script src="boot.js"></script>
   ```
4. Declare a typed facade in the hatch module by dotted global path
   (`@JSGlobal("ZXing.MultiFormatReader")`) and feature-detect the root global.
5. Tell the Studio user what was added: name, version, licence, size. The
   whole `web/` tree is checkpointed and ships in the published bundle.

The framework's `Markdown` component reads two files vendored this way,
`marked` and KaTeX; the `llms` skill lists them.

This is the one exception to `frontend-tyrian`'s zero-JavaScript rule: an
unmodified vendored file is a dependency. You still write no `.js`; editing
the file or adding a shim beside it is hand-written JavaScript.

**`js.Dynamic`** is for option literals and a one-off field read. Every call
made more than once gets a facade member with a real signature.

## Converting JS shapes

| JS shape | Inside the hatch |
|---|---|
| `js.Promise[A]` | `IO.fromPromise(IO(call()))`; rejection surfaces as `js.JavaScriptException(underlying)` |
| Sync call that throws | `IO(call()).recover { case js.JavaScriptException(e: LibError) => … }` |
| Callback registration + handle | `SubscriptionPort.start`: register in the `IO`, return `IO(unregister(handle))` |
| Resource with setup after acquire | `runUntilUnmount(open.bracket(use)(close))` inside a widget |
| Library instance on a DOM node | a widget: construct in `mount`, `update()` in `propsChanged`, `destroy()` in `unmount` |
| `DOMException` | `case js.JavaScriptException(e: dom.DOMException)` → switch on `e.name` |
| Library error class | `@JSGlobal("Lib.SomeError") class SomeError extends js.Error`, type-test it |

**Failures are cases of the type that crosses the boundary** — `Event.Failed`,
`Reply.Failed` — parsed once at the edge from `DOMException.name`, an error
code or a library error class, by a pure function with a unit test in
`test-js/`. A raised error is a programmer error, not a page's business.

## Widgets

A widget is a custom element. The browser constructs it when the page renders
the tag and calls it back when it enters and leaves the document, so there is
no element to look up, no readiness polling and no registry of live instances:

<!-- compile-check-js -->
```scala
// js/widgets/GaugeWidget.scala
import marcel.interop.*

final case class GaugeProps(percent: Int) derives MarcelCodec

enum GaugeEvent derives MarcelCodec:
  case Clicked

final class GaugeWidget extends ImperativeWidget[GaugeProps, GaugeEvent]:
  def mount(props: GaugeProps): Unit = ()
  def propsChanged(props: GaugeProps): Unit = ()
  def unmount(): Unit = ()

object GaugeWidget extends Widget[GaugeWidget]
```

- **`Props` and `WidgetEvent` both `derive MarcelCodec`.** Props travel as one
  JSON attribute, events as a `CustomEvent` whose detail is the event's JSON.
  Forgetting it fails the compile on the `object <Name>Widget` line, saying so.
- **The element's own DOM goes in `shadow`**, the open shadow root the base
  attaches. Tyrian's virtual DOM never patches a shadow tree, so the library
  and the framework cannot fight over it.
- **`emit(event)`** sends one typed event to the page. A widget that has left
  the document has no listener, so an `emit` from a fiber that outlived it — or
  from inside `unmount` — does nothing.
- **`runUntilUnmount(effect)`** runs an `IO` in the background and cancels it
  when the element leaves the document — so a `bracket` inside it releases by
  construction. **`cancelRunning()`** cancels it without leaving, which is what
  `propsChanged` wants when new props mean a new session. Cancellation is
  cooperative: `IO.fromPromise` runs to completion before it takes effect, so
  **acquire inside the bracket** and let `unmount` release only what `mount`
  itself owns.
- **Moving the element is not leaving the document.** A re-render that moves
  it (a keyed list reorders, a sibling before it changes) keeps it mounted: no
  `unmount`, no second `mount`, and `runUntilUnmount` effects keep running.
  Only an element still outside the document at the next microtask unmounts.
- **The companion adds nothing public.** Helpers, facades and constants on it
  are `private`.

The tag is derived from the declaration (`SalesChartWidget` →
`marcel-sales-chart-widget`) and registered on the first render. You never call
`customElements.define`.

### Example A — camera, native `BarcodeDetector`, vendored ZXing fallback

`BarcodeDetector` exists on Chrome for Android/macOS; iOS Safari and Firefox
decode through the vendored `web/assets/vendor/zxing-library@0.23.0.min.js`.
The element owns the stream and the decode loop; the fiber is owned by the base.

<!-- compile-check-js -->
```scala
import cats.effect.IO
import marcel.interop.*
import org.scalajs.dom

import scala.concurrent.duration.*
import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal
import scala.util.control.NoStackTrace

enum BarcodeFormat derives MarcelCodec:
  case Ean13, QrCode

final case class ScannerProps(formats: List[BarcodeFormat]) derives MarcelCodec

enum ScannerEngine derives MarcelCodec:
  case Native, Vendored

enum ScannerFailure derives MarcelCodec:
  case Unsupported
  case PermissionDenied
  case DeviceUnavailable
  case DeviceBusy
  case VideoNeverReady
  case Unexpected(name: String)

object ScannerFailure:
  def fromDomExceptionName(name: String): ScannerFailure = name match
    case "NotAllowedError" | "SecurityError" => PermissionDenied
    case "NotFoundError" | "OverconstrainedError" => DeviceUnavailable
    case "NotReadableError" | "AbortError" => DeviceBusy
    case other => Unexpected(other)

enum ScannerEvent derives MarcelCodec:
  case Ready(engine: ScannerEngine)
  case Detected(code: String)
  case Failed(failure: ScannerFailure)

final class BarcodeScannerWidget extends ImperativeWidget[ScannerProps, ScannerEvent]:
  import BarcodeScannerWidget.*

  private val preview: dom.HTMLVideoElement =
    val element = dom.document.createElement("video").asInstanceOf[dom.HTMLVideoElement]
    element.setAttribute("autoplay", "")
    element.setAttribute("muted", "")
    element.setAttribute("playsinline", "")
    shadow.appendChild(element): Unit
    element

  def mount(props: ScannerProps): Unit = runUntilUnmount(session(props))

  def propsChanged(props: ScannerProps): Unit =
    cancelRunning()
    mount(props)

  def unmount(): Unit = ()

  private def session(props: ScannerProps): IO[Unit] =
    nativeDetector(props.formats) match
      case None => IO(emit(ScannerEvent.Failed(ScannerFailure.Unsupported)))
      case Some(detector) =>
        openCamera
          .bracket { stream =>
            attach(stream) *>
              IO(emit(ScannerEvent.Ready(ScannerEngine.Native))) *>
              decodeOnce(detector)
                .flatMap(_.fold(IO.unit)(found => IO(emit(found))))
                .andWait(ScanInterval)
                .foreverM
          }(closeCamera)
          .handleErrorWith(error => IO(emit(ScannerEvent.Failed(failureOf(error)))))

  private def openCamera: IO[dom.MediaStream] =
    IO.fromPromise(IO {
      dom.window.navigator.mediaDevices.getUserMedia(
        new dom.MediaStreamConstraints:
          video = new dom.MediaTrackConstraints:
            facingMode = "environment"
      )
    })

  private def closeCamera(stream: dom.MediaStream): IO[Unit] =
    IO {
      stream.getTracks().foreach(_.stop())
      preview.srcObject = null
    }

  private def attach(stream: dom.MediaStream): IO[Unit] =
    for
      _ <- IO { preview.srcObject = stream }
      _ <- IO.fromPromise(IO(preview.play().getOrElse(js.Promise.resolve[Unit](())))).attempt.void
      _ <- awaitFirstFrame.timeoutTo(
        FirstFrameTimeout,
        IO.raiseError(ScannerException(ScannerFailure.VideoNeverReady))
      )
    yield ()

  private def awaitFirstFrame: IO[Unit] =
    IO(preview.readyState.asInstanceOf[Int] >= HaveCurrentData && preview.videoWidth > 0)
      .flatMap(hasFrame =>
        if hasFrame then IO.unit else IO.sleep(FrameCheckInterval) *> awaitFirstFrame
      )

  private def decodeOnce(detector: BarcodeDetector): IO[Option[ScannerEvent]] =
    IO.fromPromise(IO(detector.detect(preview)))
      .map(_.headOption.map(barcode => ScannerEvent.Detected(barcode.rawValue)))
      .recover {
        case js.JavaScriptException(domError: dom.DOMException)
            if domError.name == "InvalidStateError" =>
          None
      }

  private def failureOf(error: Throwable): ScannerFailure = error match
    case scannerError: ScannerException => scannerError.failure
    case js.JavaScriptException(domError: dom.DOMException) =>
      ScannerFailure.fromDomExceptionName(domError.name)
    case other => ScannerFailure.Unexpected(other.toString)

object BarcodeScannerWidget extends Widget[BarcodeScannerWidget]:

  private val ScanInterval = 150.millis
  private val FrameCheckInterval = 50.millis
  private val FirstFrameTimeout = 10.seconds
  private val HaveCurrentData = 2

  private final class ScannerException(val failure: ScannerFailure)
      extends RuntimeException(failure.toString)
      with NoStackTrace

  @js.native
  @JSGlobal("BarcodeDetector")
  private class BarcodeDetector(@scala.annotation.unused options: js.Object) extends js.Object:
    def detect(source: dom.HTMLVideoElement): js.Promise[js.Array[DetectedBarcode]] = js.native

  @js.native
  private trait DetectedBarcode extends js.Object:
    val rawValue: String = js.native

  private def nativeFormatName(format: BarcodeFormat): String = format match
    case BarcodeFormat.Ean13 => "ean_13"
    case BarcodeFormat.QrCode => "qr_code"

  private def nativeDetector(formats: List[BarcodeFormat]): Option[BarcodeDetector] =
    Option.when(js.typeOf(js.Dynamic.global.BarcodeDetector) != "undefined")(
      new BarcodeDetector(js.Dynamic.literal(formats = js.Array(formats.map(nativeFormatName)*)))
    )
```

The vendored fallback is the same shape with a second decoder case: keep the
decoder itself an app-private enum (`Native(detector)` / `Vendored(reader,
canvas)`), draw the frame into a canvas for ZXing, and recover its
"nothing in this frame" exception to `None` exactly like `InvalidStateError`
above. Everything else — the bracket, the emitted events, the failure
parsing — is unchanged.

### Example B — a vendored library instance (Chart.js)

<!-- compile-check-js -->
```scala
import marcel.interop.*
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal

final case class Bar(label: String, value: Double) derives MarcelCodec

final case class ChartProps(bars: List[Bar]) derives MarcelCodec

enum ChartFailure derives MarcelCodec:
  case LibraryMissing

enum ChartEvent derives MarcelCodec:
  case BarClicked(index: Int)
  case Failed(failure: ChartFailure)

final class SalesChartWidget extends ImperativeWidget[ChartProps, ChartEvent]:
  import SalesChartWidget.*

  private val canvas: dom.HTMLCanvasElement =
    val element = dom.document.createElement("canvas").asInstanceOf[dom.HTMLCanvasElement]
    element.width = 600
    element.height = 300
    shadow.appendChild(element): Unit
    element

  private var chart: Option[Chart] = None

  def mount(props: ChartProps): Unit =
    if js.typeOf(js.Dynamic.global.Chart) == "undefined" then
      emit(ChartEvent.Failed(ChartFailure.LibraryMissing))
    else
      val onClick: js.Function3[js.Any, js.Array[ActiveElement], js.Any, Unit] =
        (_, activeElements, _) =>
          activeElements.headOption.foreach(active => emit(ChartEvent.BarClicked(active.index)))
      chart = Some(
        new Chart(
          canvas,
          js.Dynamic.literal(
            `type` = "bar",
            data = data(props.bars),
            options = js.Dynamic.literal(responsive = false, animation = false, onClick = onClick)
          )
        )
      )

  def propsChanged(props: ChartProps): Unit =
    chart.foreach { instance =>
      instance.data = data(props.bars)
      instance.update()
    }

  def unmount(): Unit =
    chart.foreach(_.destroy())
    chart = None

  private def data(bars: List[Bar]): js.Object =
    js.Dynamic.literal(
      labels = js.Array(bars.map(_.label)*),
      datasets = js.Array(js.Dynamic.literal(label = "Sales", data = js.Array(bars.map(_.value)*)))
    )

object SalesChartWidget extends Widget[SalesChartWidget]:

  @js.native
  @JSGlobal("Chart")
  private class Chart(
      @scala.annotation.unused canvas: dom.HTMLCanvasElement,
      @scala.annotation.unused config: js.Object
  ) extends js.Object:
    var data: js.Object = js.native
    def update(): Unit = js.native
    def destroy(): Unit = js.native

  @js.native
  private trait ActiveElement extends js.Object:
    val index: Int = js.native
```

The same shape fits a map (`L.map(div)` / `setView` / `remove()`, marker clicks
out), a rich-text editor (set the content in `mount` only — the editor owns the
draft and emits `Changed(html)`), a date picker, a drag-and-drop list
(`Dropped(from, to)` out, order in the Model).

### The page renders it

A page applies the companion. There is nothing else to wire: no id, no
`subscriptions` entry, no `Cmd` to push data in.

<!-- compile-check-js -->
```scala
object ChartPage:

  case class Model(
      isChartVisible: Boolean = true,
      bars: List[Bar] = List(Bar("Jan", 12), Bar("Feb", 19), Bar("Mar", 7)),
      selectedLabel: Option[String] = None,
      chartFailure: Option[ChartFailure] = None
  )
  val init: Model = Model()

  enum Msg:
    case ToggleChartClicked
    case Chart(event: ChartEvent)

  def update(
      m: Model,
      @scala.annotation.unused db: Db,
      @scala.annotation.unused viewer: Viewer,
      @scala.annotation.unused authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.ToggleChartClicked =>
      (m.copy(isChartVisible = !m.isChartVisible, chartFailure = None), PageEffect.None)
    // A widget can emit one frame after the model stopped rendering it, so this guard comes first.
    case Msg.Chart(_) if !m.isChartVisible => (m, PageEffect.None)
    case Msg.Chart(ChartEvent.BarClicked(index)) =>
      (m.copy(selectedLabel = m.bars.lift(index).map(_.label)), PageEffect.None)
    case Msg.Chart(ChartEvent.Failed(failure)) =>
      (m.copy(chartFailure = Some(failure)), PageEffect.None)

  def view(
      m: Model,
      @scala.annotation.unused db: Db,
      @scala.annotation.unused viewer: Viewer,
      @scala.annotation.unused authContext: AuthContext
  ): Html[Msg] =
    div(_class := "max-w-2xl mx-auto px-6 py-16 space-y-6")(
      if m.isChartVisible then
        SalesChartWidget(ChartProps(m.bars), cls = "block bg-card rounded-md")(Msg.Chart(_))
      else Html.empty,
      p(text(m.selectedLabel.getOrElse("-"))),
      Button(elemId = "chart-toggle", onClick = Some(Msg.ToggleChartClicked))(text("Toggle"))
    )
```

Rendering the widget only in the states that want it is the whole lifecycle
control a page has, and it is enough: leaving the document runs `unmount` and
cancels whatever `runUntilUnmount` started.

## Ports

A port object is **both** the declaration a page names **and** the handler that
runs. Nothing registers it, and there is no composition root to update: a Scala
object nobody references never initializes, so the object the page names is the
only one that can be the handler. It never sees a page `Model`.

### `RequestPort` — one call, one typed reply

The framework's `ClipboardPort` is this shape; write your own when the browser
API is one the framework does not ship. The Web Share sheet:

<!-- compile-check-js -->
```scala
import cats.effect.IO
import marcel.interop.*
import org.scalajs.dom

import scala.scalajs.js

enum ShareCommand:
  case Link(title: String, url: String)

enum ShareFailure:
  case Cancelled
  case Unsupported

enum ShareReply:
  case Shared
  case Failed(failure: ShareFailure)

object SharePort extends RequestPort[ShareCommand, ShareReply]:

  protected def handle(command: ShareCommand): IO[ShareReply] =
    if js.typeOf(js.Dynamic.global.navigator.share) == "undefined" then
      IO.pure(ShareReply.Failed(ShareFailure.Unsupported))
    else
      val sheet = command match
        case ShareCommand.Link(title, url) => js.Dynamic.literal(title = title, url = url)
      IO.fromPromise(IO(js.Dynamic.global.navigator.share(sheet).asInstanceOf[js.Promise[Unit]]))
        .as[ShareReply](ShareReply.Shared)
        .handleError(error => ShareReply.Failed(failureOf(error)))

  private def failureOf(error: Throwable): ShareFailure = error match
    case js.JavaScriptException(domError: dom.DOMException) if domError.name == "AbortError" =>
      ShareFailure.Cancelled
    case _ => ShareFailure.Unsupported
```

`handle` returns the reply, so it can neither forget to answer nor answer
twice. No codecs: nothing is serialized.

### `SubscriptionPort` — the subscription is the lifetime

<!-- compile-check-js -->
```scala
import cats.effect.IO
import marcel.interop.*
import org.scalajs.dom

enum GeolocationFailure:
  case PermissionDenied
  case Unavailable
  case Timeout

enum GeolocationEvent:
  case PositionChanged(latitude: Double, longitude: Double, accuracyMeters: Double)
  case Failed(failure: GeolocationFailure)

object GeolocationPort extends SubscriptionPort[GeolocationEvent]:

  private val PermissionDeniedCode = 1
  private val PositionUnavailableCode = 2
  private val TimeoutCode = 3

  protected def start(emit: GeolocationEvent => Unit): IO[IO[Unit]] =
    IO {
      val watchId = dom.window.navigator.geolocation.watchPosition(
        position =>
          emit(
            GeolocationEvent.PositionChanged(
              position.coords.latitude,
              position.coords.longitude,
              position.coords.accuracy
            )
          ),
        error => emit(GeolocationEvent.Failed(failureOf(error.code)))
      )
      IO(dom.window.navigator.geolocation.clearWatch(watchId))
    }

  private def failureOf(code: Int): GeolocationFailure = code match
    case PermissionDeniedCode => GeolocationFailure.PermissionDenied
    case PositionUnavailableCode => GeolocationFailure.Unavailable
    case TimeoutCode => GeolocationFailure.Timeout
    case _ => GeolocationFailure.Unavailable
```

`start` acquires and returns its own release. Nothing is sent, so a running
resource can never be left without a listener nor a listener without a
resource.

### The page calls them

<!-- compile-check-js -->
```scala
import cats.effect.IO
import marcel.interop.*

object LocationPage:

  enum Watch:
    case Idle
    case Watching
    case Failed(failure: GeolocationFailure)

  case class Model(watch: Watch = Watch.Idle, lastPosition: Option[String] = None)
  val init: Model = Model()

  enum Msg:
    case StartClicked
    case CopyClicked
    case Location(event: GeolocationEvent)

  // A SubscriptionPort's lifetime is exactly the states that ask for it.
  def subscriptions(m: Model): Sub[IO, Msg] = m.watch match
    case Watch.Watching => GeolocationPort.subscribe.map(Msg.Location(_))
    case Watch.Idle | Watch.Failed(_) => Sub.None

  def update(
      m: Model,
      @scala.annotation.unused db: Db,
      @scala.annotation.unused viewer: Viewer,
      @scala.annotation.unused authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.StartClicked => (m.copy(watch = Watch.Watching), PageEffect.None)
    // A RequestPort needs no subscription, and `run` is for a reply with nothing to act on.
    case Msg.CopyClicked =>
      val text = m.lastPosition.getOrElse("-")
      (m, PageEffect.Run(ClipboardPort.run(ClipboardCommand.Write(text))))
    case Msg.Location(GeolocationEvent.PositionChanged(latitude, longitude, _)) =>
      (m.copy(lastPosition = Some(s"$latitude, $longitude")), PageEffect.None)
    case Msg.Location(GeolocationEvent.Failed(failure)) =>
      (m.copy(watch = Watch.Failed(failure)), PageEffect.None)
```

`ClipboardPort` is the framework's; `GeolocationPort` is the app's. A page
cannot tell them apart, and does not need to. Where the reply IS the point —
the pasted text, a share the user cancelled — `request` names the message it
becomes, as `SharePort` does above.

## A widget can emit after the model stopped rendering it

Tyrian renders on `requestAnimationFrame`. Between `update` returning the state
that stops rendering a widget and the element actually leaving the document,
the widget is still connected, so an in-flight callback can still `emit`. (Once
the element does leave, `emit` is a no-op — this window is the one that stays.)
So **`update` stays state-aware**: put the guard first, as `ChartPage`
does (`case Msg.Chart(_) if !m.isChartVisible`).
Without it a hidden chart can set `selectedLabel` from the last frame's
event. This is a Tyrian scheduling fact, not a widget bug — no release order
prevents it.

## Scala.js pitfalls

- `dom.HTMLMediaElement.readyState` is `js.Any` in scala-js-dom 2.x — cast
  with `.asInstanceOf[Int]`.
- `-Wunused:all` flags a `@js.native` class constructor parameter: annotate it
  `@scala.annotation.unused`. Native classes, traits and objects are members of
  the enclosing object, never local to a method.
- `video.play()` returns `js.UndefOr[js.Promise[Unit]]`; its `AbortError` from
  a superseded load is benign once you wait for a frame, so `.attempt.void` it.
- `js.Dynamic.global` may only stand on the left of a `.` — write
  `js.typeOf(js.Dynamic.global.X)`, never `val g = js.Dynamic.global`.
- A widget's `Props`/`WidgetEvent` cross as JSON, so every field must be
  something `MarcelCodec` derives for. A port's `Command`/`Reply` do not cross
  anything and need no codec.

## Not possible today — say so instead of working around it

- **ES-module-only libraries.** The app links as a classic script, so
  `@JSImport` fails at link time ("module support is disabled") and
  `<script type="module">` cannot hand a global to `app.js`. Pick the UMD/IIFE
  build; a library with none is unusable here.
- **`eval`/`new Function`** (template compilers, expression engines): blocked
  by `script-src 'self'`.
- **WebAssembly** (`zxing-wasm`, `sql.js`, `ffmpeg.wasm`, OCR engines): the CSP
  has no `'wasm-unsafe-eval'`. Pure-JS builds only.
- **CDN `<script>` tags and inline scripts**: blocked by the same CSP; vendor
  the file.
- **Worker scripts** are same-origin only: a library that spawns a worker
  (pdf.js) needs its worker file vendored too and `workerSrc` pointed at
  `/assets/vendor/...`.
- **Light-DOM children in a widget.** A widget's DOM is its shadow root; a page
  cannot pass it Tyrian-rendered children. Pass the data as props instead.
- **Commands to a running `SubscriptionPort`.** There is no send channel. A
  stream that needs different settings is a different subscription: change the
  Model so `subscriptions` asks for the new one.

Emit the typed `Unsupported`/`LibraryMissing` case, render it, and tell the
Studio user what the browser or the platform cannot do.

## Done when

- [ ] `marcel app verify` reports no `FRONTEND_*` diagnostic.
- [ ] Nothing here duplicates a port the framework already ships (clipboard, element focus/scroll, keystrokes, viewport).
- [ ] Every browser call sits in `js/widgets/` or `js/ports/`; the page and `App.scala` name nothing from `org.scalajs.dom` or `scala.scalajs.js`.
- [ ] A widget: `mount`/`propsChanged`/`unmount`, its DOM in `shadow`, its fiber under `runUntilUnmount`, `Props` and `WidgetEvent` deriving `MarcelCodec`.
- [ ] A port: `RequestPort` when one call has one answer, `SubscriptionPort` when the subscription is the lifetime.
- [ ] The companion or port object adds nothing public — helpers and facades are `private`.
- [ ] `Failure` is parsed at the edge from `DOMException.name`, an error code or a library error class, by a pure function with a unit test in `test-js/`.
- [ ] Every failure reaches the page as a case of the event or reply type; nothing is thrown at a page.
- [ ] `update` guards widget events against the state that stopped rendering the widget.
- [ ] Vendored library: UMD build, unmodified, at `web/assets/vendor/<lib>@<version>.min.js`, loaded before `app.js`, root global feature-detected, user told.
- [ ] Every failure case has copy in `Copy.scala`.
