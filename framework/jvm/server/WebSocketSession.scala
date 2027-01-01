package marcel.server

import cats.effect.std.AtomicCell
import cats.effect.{Deferred, IO}
import fs2.Stream
import org.http4s.marcelbridge.AppWebSocket
import org.http4s.websocket.WebSocketFrame
import scodec.bits.ByteVector

/** One open WebSocket, which ends once the app or the client ends it. */
private[server] object WebSocketSession:
  private val NormalClose = WebSocketFrame.Close(ByteVector.fromShort(1000))

  def run(connection: HttpConnection, webSocket: AppWebSocket): IO[Unit] =
    val session =
      for
        hasSentClose <- AtomicCell[IO].of(false)
        ended <- Deferred[IO, Either[Throwable, Unit]]
        send = (frame: WebSocketFrame) =>
          hasSentClose.evalUpdate { isClosed =>
            if isClosed then IO.pure(true)
            else connection.writeFrame(frame).as(frame.isInstanceOf[WebSocketFrame.Close])
          }
        received = incoming(connection, send, ended.complete(Right(())).void)
        sendAll = (frames: Stream[IO, WebSocketFrame]) =>
          frames.foreach(send) ++ Stream.exec(send(NormalClose))
        _ <- webSocket.exchange(received, sendAll).interruptWhen(ended).compile.drain
      yield ()
    session.guarantee(webSocket.onClose)

  /** The client's frames, until it closes the WebSocket or its connection. */
  private def incoming(
      connection: HttpConnection,
      send: WebSocketFrame => IO[Unit],
      end: IO[Unit]
  ): Stream[IO, WebSocketFrame] =
    (Stream.repeatEval(connection.nextFrame).unNoneTerminate ++ Stream.exec(end)).evalMapFilter {
      case ping: WebSocketFrame.Ping => send(WebSocketFrame.Pong(ping.data)).as(Some(ping))
      case _: WebSocketFrame.Close => (send(NormalClose) *> end).as(None)
      case frame => IO.pure(Some(frame))
    }
