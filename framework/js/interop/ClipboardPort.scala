package marcel.interop

import cats.effect.IO
import org.scalajs.dom

import scala.scalajs.js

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

/** ```scala
  * case Msg.CopyClicked => (m, PageEffect.Run(ClipboardPort.run(ClipboardCommand.Write(m.code))))
  * case Msg.PasteClicked =>
  *   (m, PageEffect.Run(ClipboardPort.request(ClipboardCommand.Read)(Msg.Pasted(_))))
  * ```
  */
object ClipboardPort extends RequestPort[ClipboardCommand, ClipboardReply]:

  protected def handle(command: ClipboardCommand): IO[ClipboardReply] =
    if js.isUndefined(dom.window.navigator.clipboard) then
      IO.pure(ClipboardReply.Failed(ClipboardFailure.Unavailable))
    else
      val call = command match
        case ClipboardCommand.Write(text) =>
          IO.fromFuture(IO(dom.window.navigator.clipboard.writeText(text).toFuture))
            .as(ClipboardReply.Written)
        case ClipboardCommand.Read =>
          IO.fromFuture(IO(dom.window.navigator.clipboard.readText().toFuture))
            .map(ClipboardReply.Text(_))
      call.handleError(error => ClipboardReply.Failed(failureOf(error)))

  private def failureOf(error: Throwable): ClipboardFailure = error match
    case js.JavaScriptException(domError: dom.DOMException)
        if domError.name == "NotAllowedError" || domError.name == "SecurityError" =>
      ClipboardFailure.Denied
    case _ => ClipboardFailure.Unavailable
