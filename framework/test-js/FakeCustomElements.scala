package marcel.test

import marcel.interop.ImperativeWidget
import org.scalajs.dom
import tyrian.{Attribute, Tag}

import scala.scalajs.js

/** A stand-in for the browser's custom elements: `HTMLElement`, `window.customElements` and a
  * microtask queue that runs only when a test calls [[runMicrotasks]].
  */
object FakeCustomElements:

  private val browserGlobals: js.Dynamic = js.Dynamic.global.globalThis

  // ImperativeWidget binds the first HTMLElement it sees; installs reuse one.
  private lazy val fakeWindow: js.Dynamic = js
    .eval(
      """
    ({
      HTMLElement: class {
        constructor() { this.fakeAttributes = new Map(); this.isConnected = false; }
        attachShadow() { return { appendChild: child => child }; }
        getAttribute(name) { return this.fakeAttributes.get(name) ?? null; }
        setAttribute(name, value) {
          const previous = this.getAttribute(name);
          this.fakeAttributes.set(name, value);
          if (this.constructor.observedAttributes?.includes(name))
            this.attributeChangedCallback(name, previous, value);
        }
        remove() {
          if (!this.isConnected) return;
          this.isConnected = false;
          this.disconnectedCallback();
        }
      },
      window: {
        pendingMicrotasks: [],
        queueMicrotask(callback) { this.pendingMicrotasks.push(callback); },
        customElements: {
          defined: new Map(),
          define(tag, constructor) {
            Object.defineProperty(constructor.prototype, "tagName", { value: tag.toUpperCase() });
            this.defined.set(tag, constructor);
          }
        }
      }
    })
    """
    )
    .asInstanceOf[js.Dynamic]

  def install(): Unit =
    browserGlobals.updateDynamic("HTMLElement")(fakeWindow.HTMLElement)
    browserGlobals.updateDynamic("window")(fakeWindow.window)

  def uninstall(): Unit =
    List("HTMLElement", "window").foreach(js.special.delete(browserGlobals, _))

  def installedDuring[A](body: => A): A =
    val keys = List("HTMLElement", "window")
    val saved = keys.map(key => key -> browserGlobals.selectDynamic(key))
    install()
    try body
    finally
      saved.foreach { (key, value) =>
        if js.isUndefined(value) then js.special.delete(browserGlobals, key)
        else browserGlobals.updateDynamic(key)(value)
      }

  /** Creates the element a rendered widget tag stands for, outside the document. */
  def create(widget: Tag[?]): dom.Element =
    val props = widget.attributes.collectFirst {
      case Attribute(ImperativeWidget.PropsAttribute, value) => value
    }
    val constructor = fakeWindow.window.customElements.defined.get(widget.name)
    val element = js.Dynamic.newInstance(constructor)().asInstanceOf[dom.Element]
    element.setAttribute(
      ImperativeWidget.PropsAttribute,
      props.getOrElse(sys.error(s"no props on ${widget.name}"))
    )
    element

  def insert(element: dom.Element): Unit =
    val fakeElement = element.asInstanceOf[js.Dynamic]
    fakeElement.isConnected = true
    val _ = fakeElement.connectedCallback()

  /** Ends the current task: runs queued microtasks, including those they queue. */
  def runMicrotasks(): Unit =
    val pending = fakeWindow.window.pendingMicrotasks.asInstanceOf[js.Array[js.Function0[Unit]]]
    while pending.length > 0 do pending.shift()()
