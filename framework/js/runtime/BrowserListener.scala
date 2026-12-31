package marcel.runtime

import cats.effect.IO
import org.scalajs.dom

import scala.scalajs.js

private[marcel] object BrowserListener:
  // `removeEventListener` only removes the exact function object that was added, so the release
  // has to close over the one this registered.
  def on(target: dom.EventTarget, name: String, useCapture: Boolean = false)(
      onEvent: dom.Event => Unit
  ): IO[IO[Unit]] =
    IO {
      val listener: js.Function1[dom.Event, Unit] = onEvent(_)
      target.addEventListener(name, listener, useCapture)
      IO(target.removeEventListener(name, listener, useCapture))
    }
