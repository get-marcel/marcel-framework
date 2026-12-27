package marcel.platform

import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal

/** What a view needs from where it runs. The server's half is in `framework/views`. */
private[marcel] object PageHost:
  // Specs run views in Node, which has neither.
  def hasDocument: Boolean =
    js.typeOf(js.Dynamic.global.window) != "undefined" &&
      js.typeOf(js.Dynamic.global.window.document) != "undefined"

  def hasElementRegistry: Boolean =
    js.typeOf(js.Dynamic.global.window) != "undefined" &&
      !js.isUndefined(dom.window.customElements)

  /** Requires the framework UI runtime before evaluating component views. */
  def mergeClasses(classes: String): String = TailwindMerge.merge(classes)

@js.native
@JSGlobal("MarcelTailwindMerge")
private object TailwindMerge extends js.Object:
  def merge(classes: String): String = js.native

/** A value one page render may change: the browser shows one page, so it holds one value. */
private[marcel] final class PageLocal[A](initial: A):
  private var held: A = initial

  def value: A = held

  def value_=(next: A): Unit = held = next
