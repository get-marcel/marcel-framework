package marcel.interop

import cats.effect.IO
import marcel.runtime.*
import org.scalajs.dom

final case class KeyPress(
    key: String,
    isAltDown: Boolean,
    isControlDown: Boolean,
    isMetaDown: Boolean,
    isShiftDown: Boolean
)

/** Every keydown on the document, for shortcuts Tyrian's element handlers cannot see because the
  * focus is elsewhere. The page matches the combination it wants, so the port takes no arguments. A
  * key an input already handles belongs on that input.
  */
object KeyPressPort extends SubscriptionPort[KeyPress]:

  protected def start(emit: KeyPress => Unit): IO[IO[Unit]] =
    BrowserListener.on(dom.document, "keydown") { browserEvent =>
      val pressed = browserEvent.asInstanceOf[dom.KeyboardEvent]
      emit(
        KeyPress(pressed.key, pressed.altKey, pressed.ctrlKey, pressed.metaKey, pressed.shiftKey)
      )
    }
