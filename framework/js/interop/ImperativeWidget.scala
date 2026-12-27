package marcel.interop

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import io.circe.parser.decode
import io.circe.{Codec, Json}
import marcel.platform.PageHost
import marcel.runtime.*
import org.scalajs.dom
import tyrian.Html.{_class, attribute}
import tyrian.{Attr, Html, Tag}

import scala.annotation.implicitNotFound
import scala.collection.mutable
import scala.concurrent.Future
import scala.scalajs.js

opaque type WidgetTagName = String

object WidgetTagName:
  private[marcel] val Prefix = "marcel-"

  private[marcel] def fromCompanionClassName(className: String): WidgetTagName =
    Prefix + KebabCase.fromClassName(className)

  extension (tagName: WidgetTagName) def value: String = tagName

@implicitNotFound(
  "A widget's props and events cross to the element as JSON, so both types need a codec. Add `derives MarcelCodec` to the widget's Props and Event types."
)
final class WidgetData[A](private[marcel] val codec: Codec[A])

object WidgetData:
  given [A](using codec: Codec[A]): WidgetData[A] = WidgetData(codec)

private enum WidgetLifecycle:
  case Unmounted, Mounted, Detaching

/** A custom element that owns one browser resource for as long as it is on the page.
  *
  * `mount` runs when the element enters the document, with the props it was rendered with.
  * `propsChanged` runs for each later props change while it is mounted. `unmount` runs once the
  * element has left the document, after the effects `runUntilUnmount` started are cancelled.
  *
  * Moving the element is not leaving: a re-render that moves it (a keyed list reorders, a sibling
  * before it changes) disconnects and reconnects it in one step, and a reconnect before the next
  * microtask skips `unmount` and the second `mount`, so the widget and its effects keep running.
  * `emit` drops events while the element is outside the document.
  */
abstract class ImperativeWidget[Props, WidgetEvent] extends dom.HTMLElement:

  // Tyrian never patches shadow DOM, so the widget can own its tree.
  protected val shadow: dom.ShadowRoot = attachShadow(
    new dom.ShadowRootInit:
      var mode: dom.ShadowRootMode = dom.ShadowRootMode.open
  )

  private val cancelsOfRunningEffects = mutable.ListBuffer.empty[() => Future[Unit]]

  // Mutated only by custom-element callbacks on the UI thread.
  private var lifecycle = WidgetLifecycle.Unmounted

  def mount(props: Props): Unit

  def propsChanged(props: Props): Unit

  def unmount(): Unit

  protected final def emit(widgetEvent: WidgetEvent): Unit =
    if isConnected then
      val detailJson = registeredCodecs.encodeEvent(widgetEvent).noSpaces
      val _ = dispatchEvent(
        new dom.CustomEvent(
          ImperativeWidget.EventName,
          new dom.CustomEventInit:
            detail = detailJson
        )
      )

  protected final def runUntilUnmount(effect: IO[Unit]): Unit =
    cancelsOfRunningEffects += effect.unsafeRunCancelable()

  protected final def cancelRunning(): Unit =
    val pendingCancels = cancelsOfRunningEffects.toList
    cancelsOfRunningEffects.clear()
    pendingCancels.foreach { cancel =>
      val _ = cancel()
    }

  final def connectedCallback(): Unit =
    lifecycle match
      case WidgetLifecycle.Unmounted =>
        val props = currentProps
        lifecycle = WidgetLifecycle.Mounted
        mount(props)
      case WidgetLifecycle.Detaching => lifecycle = WidgetLifecycle.Mounted
      case WidgetLifecycle.Mounted => ()

  final def disconnectedCallback(): Unit =
    if lifecycle == WidgetLifecycle.Mounted then
      lifecycle = WidgetLifecycle.Detaching
      dom.window.queueMicrotask(() => unmountIfStillDetached())

  final def attributeChangedCallback(
      name: String,
      @scala.annotation.unused previousValue: String,
      newValue: String
  ): Unit =
    if name == ImperativeWidget.PropsAttribute && lifecycle != WidgetLifecycle.Unmounted then
      propsChanged(registeredCodecs.decodeProps(newValue))

  private def unmountIfStillDetached(): Unit =
    if lifecycle == WidgetLifecycle.Detaching then
      lifecycle = WidgetLifecycle.Unmounted
      cancelRunning()
      unmount()

  private def registeredCodecs: WidgetCodecs[Props, WidgetEvent] =
    ImperativeWidget
      .codecsFor(tagName.toLowerCase)
      .asInstanceOf[WidgetCodecs[Props, WidgetEvent]]

  private def currentProps: Props =
    Option(getAttribute(ImperativeWidget.PropsAttribute)) match
      case Some(encoded) => registeredCodecs.decodeProps(encoded)
      case None =>
        throw IllegalStateException(
          s"<$tagName> entered the document without a props attribute; render it through its companion"
        )

private[marcel] final class WidgetCodecs[Props, WidgetEvent](
    declaringCompanion: String,
    propsCodec: Codec[Props],
    eventCodec: Codec[WidgetEvent]
):
  def companion: String = declaringCompanion

  def decodeProps(encoded: String): Props =
    decode(encoded)(using propsCodec) match
      case Right(props) => props
      case Left(failure) =>
        throw IllegalStateException(s"widget props do not decode: ${failure.getMessage}")

  def encodeEvent(widgetEvent: WidgetEvent): Json = eventCodec(widgetEvent)

object ImperativeWidget:
  private[marcel] val PropsAttribute = "props"
  private[marcel] val EventName = "marcel-widget-event"

  // Custom elements take no constructor args, so codecs use this registry.
  private val codecsByTag = mutable.Map.empty[String, WidgetCodecs[?, ?]]

  private[marcel] def codecsFor(tagName: String): WidgetCodecs[?, ?] =
    codecsByTag.getOrElse(
      tagName,
      throw IllegalStateException(s"<$tagName> has no registered widget companion")
    )

  private[marcel] def registerCodecs(tagName: WidgetTagName, codecs: WidgetCodecs[?, ?]): Unit =
    codecsByTag.get(tagName.value).foreach { claimed =>
      throw IllegalStateException(
        s"${claimed.companion} and ${codecs.companion} both render <${tagName.value}>; rename one"
      )
    }
    codecsByTag.update(tagName.value, codecs)

  private[marcel] def define(tagName: WidgetTagName, constructor: js.Dynamic): Unit =
    constructor.updateDynamic("observedAttributes")(js.Array(PropsAttribute))
    // Defining it mounts the elements on the page, which must have listeners.
    PageHost.afterTakeover(dom.window.customElements.define(tagName.value, constructor))

abstract class Widget[W <: ImperativeWidget[?, ?]](using
    constructorTag: => js.ConstructorTag[W],
    propsData: WidgetData[Widget.PropsOf[W]],
    eventData: WidgetData[Widget.EventOf[W]]
):
  type Props = Widget.PropsOf[W]
  type WidgetEvent = Widget.EventOf[W]

  final val tag: WidgetTagName = WidgetTagName.fromCompanionClassName(getClass.getName)

  // `apply` runs per render, but customElements.define accepts each tag once.
  private var isRegistered = false

  final def apply[Msg](props: Props, cls: String = "")(
      onWidgetEvent: WidgetEvent => Msg
  ): Html[Msg] =
    ensureRegistered()
    val attributes: List[Attr[Msg]] = List(
      attribute(ImperativeWidget.PropsAttribute, propsData.codec(props).noSpaces),
      Html
        .onEvent[dom.CustomEvent, Msg](
          ImperativeWidget.EventName,
          browserEvent => onWidgetEvent(decodeDetail(browserEvent))
        )
        .noPreventDefault
        .noStopPropagation
    ) ++ Option.when(cls.nonEmpty)(_class := cls).toList
    Tag(tag.value, attributes, Nil, None)

  private def decodeDetail(browserEvent: dom.CustomEvent): WidgetEvent =
    decode(browserEvent.detail.asInstanceOf[String])(using eventData.codec) match
      case Right(decoded) => decoded
      case Left(failure) =>
        throw IllegalStateException(s"<${tag.value}> event does not decode: ${failure.getMessage}")

  private def ensureRegistered(): Unit =
    if !isRegistered && PageHost.hasElementRegistry then
      val codecs = WidgetCodecs(getClass.getName, propsData.codec, eventData.codec)
      ImperativeWidget.registerCodecs(tag, codecs)
      ImperativeWidget.define(tag, constructorTag.constructor)
      isRegistered = true

object Widget:
  type PropsOf[W] = W match
    case ImperativeWidget[props, ?] => props

  type EventOf[W] = W match
    case ImperativeWidget[?, widgetEvent] => widgetEvent
