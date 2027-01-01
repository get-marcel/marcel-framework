// http4s shows the WebSocket in a response only to code in its own package.
package org.http4s.marcelbridge

import cats.effect.IO
import fs2.Stream
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.websocket.{WebSocketCombinedPipe, WebSocketFrame, WebSocketSeparatePipe}
import org.http4s.{Headers, Response}

/** A WebSocket as the app built it.
  *
  * @param exchange
  *   runs the app on the client's frames, given how to send the app's own
  */
final case class AppWebSocket(
    headers: Headers,
    onClose: IO[Unit],
    exchange: (
        Stream[IO, WebSocketFrame],
        Stream[IO, WebSocketFrame] => Stream[IO, Nothing]
    ) => Stream[IO, Nothing]
)

object AppWebSocket:
  /** The WebSocket that a response built with `builder` opens, if it opens one. */
  def of(builder: WebSocketBuilder2[IO], response: Response[IO]): Option[AppWebSocket] =
    response.attributes.lookup(builder.webSocketKey).map { context =>
      context.webSocket match
        case WebSocketCombinedPipe(receiveSend, onClose) =>
          AppWebSocket(
            context.headers,
            onClose,
            (received, sendAll) => sendAll(received.through(receiveSend))
          )
        case WebSocketSeparatePipe(send, receive, onClose) =>
          AppWebSocket(
            context.headers,
            onClose,
            (received, sendAll) => received.through(receive).drain.concurrently(sendAll(send))
          )
    }
