package marcel.ui

import cats.effect.IO
import marcel.runtime.BrowserListener
import org.scalajs.dom

private[marcel] object BusyButtons:
  // Enter submits a form by clicking its button, so this stops that too.
  def ignoreClicks: IO[IO[Unit]] =
    BrowserListener.on(dom.document, "click", useCapture = true) { event =>
      event.target match
        case element: dom.Element if element.closest(Button.busySelector) != null =>
          event.preventDefault()
          event.stopImmediatePropagation()
        case _ => ()
    }
