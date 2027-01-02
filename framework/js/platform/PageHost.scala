package marcel.platform

import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal
import snabbdom.ServerPage

/** What a view needs from where it runs. */
private[marcel] object PageHost:
  // Specs run views in Node, which has neither.
  def hasDocument: Boolean =
    js.typeOf(js.Dynamic.global.window) != "undefined" &&
      js.typeOf(js.Dynamic.global.window.document) != "undefined"

  def hasElementRegistry: Boolean =
    js.typeOf(js.Dynamic.global.window) != "undefined" &&
      !js.isUndefined(dom.window.customElements)

  /** Whether the document still shows the page that the server wrote. */
  def isServerPage: Boolean = Takeover.isAwaited

  /** Whether the visitor changed a control of the server's page. */
  def hasVisitorEntries: Boolean = Takeover.root.exists(ServerPage.hasVisitorEntries)

  /** Runs `action` once the app's view has replaced the server's page, or now if there is none. */
  def afterTakeover(action: => Unit): Unit =
    if isServerPage then Takeover.onAdopted(action) else action

  // The shell sends each error event of the window to the server.
  def reportFailure(failure: String): Unit =
    if hasDocument then
      val event = js.Dynamic.newInstance(js.Dynamic.global.ErrorEvent)(
        "error",
        js.Dynamic.literal(message = failure)
      )
      val _ = dom.window.dispatchEvent(event.asInstanceOf[dom.ErrorEvent])
    else System.err.println(failure)

  private object Takeover:
    val root: Option[dom.Element] =
      if hasDocument then
        Option(dom.window.document.querySelector(s"[${ServerPage.RootAttribute}]"))
      else None

    var isAwaited: Boolean = root.isDefined

    if isAwaited then onAdopted { isAwaited = false }

    def onAdopted(action: => Unit): Unit =
      dom.window.document.addEventListener(
        ServerPage.AdoptedEvent,
        (_: dom.Event) => action,
        new dom.EventListenerOptions:
          once = true
      )

  /** `html` as the content of its element, closed so that nothing after it joins it. */
  def enclosedHtml(element: String, html: String): String =
    val holder = dom.document.createElement(element)
    holder.innerHTML = html
    holder.innerHTML

  /** Requires the framework UI runtime before evaluating component views. */
  def mergeClasses(classes: String): String = TailwindMerge.merge(classes)

@js.native
@JSGlobal("MarcelTailwindMerge")
private object TailwindMerge extends js.Object:
  def merge(classes: String): String = js.native

/** A value one page render may change. */
private[marcel] final class PageLocal[A](initial: A):
  private var held: A = initial

  def value: A = held

  def value_=(next: A): Unit = held = next
