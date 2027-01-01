package marcel.server

import cats.effect.std.AtomicCell
import cats.effect.{Deferred, IO}
import fs2.Stream
import io.netty.buffer.{ByteBuf, ByteBufUtil, Unpooled}
import io.netty.handler.codec.http.websocketx.{
  BinaryWebSocketFrame,
  CloseWebSocketFrame,
  ContinuationWebSocketFrame,
  PingWebSocketFrame,
  PongWebSocketFrame,
  TextWebSocketFrame,
  WebSocketFrame as NettyFrame
}
import org.http4s.marcelbridge.AppWebSocket
import org.http4s.websocket.WebSocketFrame
import scodec.bits.ByteVector

/** One open WebSocket. It answers pings and the client's close, and closes with status 1000 once
  * the app has nothing more to send.
  */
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
            else connection.write(toNetty(frame)).as(frame.isInstanceOf[WebSocketFrame.Close])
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

  /** A copy of `frame`, which Netty may then release. */
  def fromNetty(frame: NettyFrame): WebSocketFrame =
    val data = ByteVector.view(ByteBufUtil.getBytes(frame.content))
    frame match
      case _: TextWebSocketFrame => WebSocketFrame.Text(data, frame.isFinalFragment)
      case _: ContinuationWebSocketFrame =>
        WebSocketFrame.Continuation(data, frame.isFinalFragment)
      case _: PingWebSocketFrame => WebSocketFrame.Ping(data)
      case _: PongWebSocketFrame => WebSocketFrame.Pong(data)
      case _: CloseWebSocketFrame => WebSocketFrame.Close(data)
      case _ => WebSocketFrame.Binary(data, frame.isFinalFragment)

  private def toNetty(frame: WebSocketFrame): NettyFrame =
    val data: ByteBuf = Unpooled.wrappedBuffer(frame.data.toArrayUnsafe)
    frame match
      case _: WebSocketFrame.Text => TextWebSocketFrame(frame.last, 0, data)
      case _: WebSocketFrame.Continuation => ContinuationWebSocketFrame(frame.last, 0, data)
      case _: WebSocketFrame.Ping => PingWebSocketFrame(data)
      case _: WebSocketFrame.Pong => PongWebSocketFrame(data)
      case _: WebSocketFrame.Close => CloseWebSocketFrame(true, 0, data)
      case _ => BinaryWebSocketFrame(frame.last, 0, data)
