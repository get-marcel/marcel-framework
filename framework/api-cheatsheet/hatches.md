# Framework API cheat-sheet: hatches (GENERATED — do not edit by hand)

_The two escape hatches out of page code: imperative widgets and ports_

Import: `import marcel.interop.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/js/interop/ImperativeWidget.scala`
_ImperativeWidget / Widget — custom imperative widgets (js/widgets/)_

```scala
package marcel.interop

opaque type WidgetTagName
object WidgetTagName:
  extension (tagName: WidgetTagName) def value: String
final class WidgetData[A](private[marcel] val codec: Codec[A])
object WidgetData:
  given [A](using codec: Codec[A]): WidgetData[A]
abstract class ImperativeWidget[Props, WidgetEvent] extends dom.HTMLElement:
  protected val shadow: dom.ShadowRoot = …
  def mount(props: Props): Unit
  def propsChanged(props: Props): Unit
  def unmount(): Unit
  protected final def emit(widgetEvent: WidgetEvent): Unit
  protected final def runUntilUnmount(effect: IO[Unit]): Unit
  protected final def cancelRunning(): Unit
  final def connectedCallback(): Unit
  final def disconnectedCallback(): Unit
  final def attributeChangedCallback(
      name: String,
      @scala.annotation.unused previousValue: String,
      newValue: String
  ): Unit
abstract class Widget[W <: ImperativeWidget[?, ?]](using
    constructorTag: => js.ConstructorTag[W],
    propsData: WidgetData[Widget.PropsOf[W]],
    eventData: WidgetData[Widget.EventOf[W]]
):
  type Props = Widget.PropsOf[W]
  type WidgetEvent = Widget.EventOf[W]
  final val tag: WidgetTagName
  final def apply[Msg](props: Props, cls: String = "")(
      onWidgetEvent: WidgetEvent => Msg
  ): Html[Msg]
object Widget:
  type PropsOf[W] = W match
    case ImperativeWidget[props, ?] => props
  type EventOf[W] = W match
    case ImperativeWidget[?, widgetEvent] => widgetEvent
```

## `framework/js/interop/ports.scala`
_RequestPort / SubscriptionPort — ports (js/ports/)_

```scala
package marcel.interop

opaque type PortName
object PortName:
  extension (portName: PortName) def value: String
abstract class RequestPort[Command, Reply]:
  protected def handle(command: Command): IO[Reply]
  final def request[Msg](command: Command)(toMsg: Reply => Msg): Cmd[IO, Msg]
  final def run(command: Command): Cmd[IO, Nothing]
abstract class SubscriptionPort[PortEvent]:
  final val portName: PortName
  protected def start(emit: PortEvent => Unit): IO[IO[Unit]]
  final def subscribe: Sub[IO, PortEvent]
```

## `framework/js/interop/ClipboardPort.scala`
_ClipboardPort — read and write the system clipboard_

```scala
package marcel.interop

enum ClipboardCommand:
  case Write(text: String)
  case Read
enum ClipboardFailure:
  case Denied
  case Unavailable
enum ClipboardReply:
  case Written
  case Text(value: String)
  case Failed(failure: ClipboardFailure)
object ClipboardPort extends RequestPort[ClipboardCommand, ClipboardReply]
```

## `framework/js/interop/ElementPort.scala`
_ElementPort — focus, blur, scroll into view, select text_

```scala
package marcel.interop

enum ElementCommand(val elemId: String):
  case Focus(override val elemId: String) extends ElementCommand(...)
  case FocusWithin(override val elemId: String, ownerElemId: String) extends ElementCommand(...)
  case Blur(override val elemId: String) extends ElementCommand(...)
  case ScrollIntoView(override val elemId: String) extends ElementCommand(...)
  case SelectText(override val elemId: String) extends ElementCommand(...)
enum ElementReply:
  case Done
  case Missing(elemId: String)
object ElementPort extends RequestPort[ElementCommand, ElementReply]
```

## `framework/js/interop/ViewportResizePort.scala`
_ViewportResizePort — the window's size as it changes_

```scala
package marcel.interop

final case class ViewportSize(widthPx: Int, heightPx: Int)
object ViewportResizePort extends SubscriptionPort[ViewportSize]
```

## `framework/js/interop/KeyPressPort.scala`
_KeyPressPort — every keydown, with its modifiers_

```scala
package marcel.interop

final case class KeyPress(
    key: String,
    isAltDown: Boolean,
    isControlDown: Boolean,
    isMetaDown: Boolean,
    isShiftDown: Boolean
)
object KeyPressPort extends SubscriptionPort[KeyPress]
```

