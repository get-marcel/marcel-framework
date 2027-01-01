package marcel.server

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
import org.http4s.websocket.WebSocketFrame
import scodec.bits.ByteVector

/** Converts WebSocket frames between http4s and Netty. */
private[server] object WebSocketFrames:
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

  def toNetty(frame: WebSocketFrame): NettyFrame =
    val data: ByteBuf = Unpooled.wrappedBuffer(frame.data.toArrayUnsafe)
    frame match
      case _: WebSocketFrame.Text => TextWebSocketFrame(frame.last, 0, data)
      case _: WebSocketFrame.Continuation => ContinuationWebSocketFrame(frame.last, 0, data)
      case _: WebSocketFrame.Ping => PingWebSocketFrame(data)
      case _: WebSocketFrame.Pong => PongWebSocketFrame(data)
      case _: WebSocketFrame.Close => CloseWebSocketFrame(true, 0, data)
      case _ => BinaryWebSocketFrame(frame.last, 0, data)
