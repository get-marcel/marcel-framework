package marcel.interop

import cats.effect.IO
import marcel.runtime.*
import org.scalajs.dom

final case class ViewportSize(widthPx: Int, heightPx: Int)

/** For the layout decisions CSS cannot make. Prefer a CSS breakpoint; subscribe only when the Model
  * has to branch on the size.
  */
object ViewportResizePort extends SubscriptionPort[ViewportSize]:

  protected def start(emit: ViewportSize => Unit): IO[IO[Unit]] =
    BrowserListener.on(dom.window, "resize")(_ =>
      emit(ViewportSize(dom.window.innerWidth.toInt, dom.window.innerHeight.toInt))
    )
