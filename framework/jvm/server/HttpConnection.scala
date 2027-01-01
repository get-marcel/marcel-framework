package marcel.server

import cats.effect.IO
import com.comcast.ip4s.{IpAddress, SocketAddress}
import io.netty.buffer.{ByteBuf, ByteBufUtil}
import io.netty.channel.socket.SocketChannel
import io.netty.channel.{ChannelFuture, ChannelHandlerContext, ChannelInboundHandlerAdapter}
import io.netty.handler.codec.http.websocketx.{
  WebSocket13FrameDecoder,
  WebSocket13FrameEncoder,
  WebSocketDecoderConfig,
  WebSocketFrame
}
import io.netty.handler.codec.http.{
  FullHttpResponse,
  HttpContent,
  HttpObject,
  HttpRequest,
  HttpUtil,
  LastHttpContent
}
import io.netty.util.ReferenceCountUtil
import io.netty.util.concurrent.ScheduledFuture
import org.http4s.websocket.WebSocketFrame as ReceivedFrame

import java.nio.channels.ClosedChannelException
import java.util.concurrent.TimeUnit.NANOSECONDS
import scala.concurrent.duration.FiniteDuration

/** One client's connection, as `IO`s that one exchange at a time runs. It reads from the socket
  * only while one of them waits.
  */
private[server] final class HttpConnection(
    channel: SocketChannel,
    limits: NettyServer.Limits,
    isServerStopping: () => Boolean
) extends ChannelInboundHandlerAdapter:
  import HttpConnection.*

  val local: SocketAddress[IpAddress] = SocketAddress.fromInetSocketAddress(channel.localAddress)
  val remote: SocketAddress[IpAddress] = SocketAddress.fromInetSocketAddress(channel.remoteAddress)

  // Only the channel's event loop reads or writes these.
  private var reader: Option[Reader] = None
  private var smallBody: Option[SmallBody] = None
  private var headDeadline: Option[ScheduledFuture[?]] = None
  private var isAwaitingHead = true
  private var isBodyOpen = false
  private var readingSince = NotWaiting
  private var writingSince = NotWaiting
  private var unfinishedWrites = 0

  def isStopping: Boolean = isServerStopping()

  /** The next request, or `None` once the connection is closed. */
  val nextRequest: IO[Option[Received]] = receive(() => awaitRequest())

  /** Sends a whole response, then waits for the next request as [[nextRequest]] does. */
  def answerThenNextRequest(response: FullHttpResponse): IO[Option[Received]] =
    receive { () =>
      send(response).addListener((sent: ChannelFuture) =>
        if sent.isSuccess then awaitRequest() else channel.close(): Unit
      ): Unit
    }

  /** The next bytes of a body that did not arrive with its request, or `None` after the last. */
  val nextBodyPart: IO[Option[Array[Byte]]] =
    receive(() => if isBodyOpen then read() else deliver(Some(Received.BodyEnd))).flatMap {
      case Some(Received.BodyPart(bytes)) => IO.pure(Some(bytes))
      case Some(Received.BodyEnd) => IO.none
      case Some(Received.Malformed(cause)) => IO.raiseError(cause)
      case _ => IO.raiseError(ClosedChannelException())
    }

  /** Whether the client may still send bytes of the last request's body. */
  val hasUnreadBody: IO[Boolean] =
    IO.async_(callback => onEventLoop(() => callback(Right(isBodyOpen))))

  /** The next frame, or `None` once the connection is closed. */
  val nextFrame: IO[Option[ReceivedFrame]] = receive(() => read()).map {
    case Some(Received.Frame(frame)) => Some(frame)
    case _ => None
  }

  /** Completes when the system took all of `message`. */
  def write(message: HttpObject | WebSocketFrame): IO[Unit] =
    IO.async_ { callback =>
      onEventLoop { () =>
        send(message).addListener((sent: ChannelFuture) =>
          callback(Option(sent.cause).toLeft(()))
        ): Unit
      }
    }

  /** Sends the handshake response, and speaks WebSocket from there on. */
  def upgrade(handshake: FullHttpResponse): IO[Unit] =
    IO.async_ { callback =>
      onEventLoop { () =>
        val decoderConfig = WebSocketDecoderConfig
          .newBuilder()
          .maxFramePayloadLength(MaxFrameBytes)
          .expectMaskedFrames(true)
          .allowExtensions(false)
          .build()
        channel.pipeline
          .addAfter(HttpCodec, "web-socket-encoder", WebSocket13FrameEncoder(false))
          .addAfter(HttpCodec, "web-socket-decoder", WebSocket13FrameDecoder(decoderConfig))
        send(handshake).addListener { (sent: ChannelFuture) =>
          if sent.isSuccess then channel.pipeline.remove(HttpCodec): Unit
          callback(Option(sent.cause).toLeft(()))
        }: Unit
      }
    }

  val close: IO[Unit] = IO(channel.close(): Unit)

  private def onEventLoop(action: Runnable): Unit =
    if channel.eventLoop.inEventLoop then action.run() else channel.eventLoop.execute(action)

  /** Waits for what `ask` makes the client's next message answer. */
  private def receive(ask: () => Unit): IO[Option[Received]] =
    IO.async { callback =>
      IO {
        val asked = Reader(message => callback(Right(message)))
        onEventLoop { () =>
          reader = Some(asked)
          if channel.isActive then ask() else deliver(None)
        }
        Some(IO(onEventLoop(() => if reader.contains(asked) then reader = None)))
      }
    }

  private def deliver(message: Option[Received]): Unit =
    readingSince = NotWaiting
    val waiting = reader
    reader = None
    waiting.foreach(_.take(message))

  private def awaitRequest(): Unit =
    isAwaitingHead = true
    if isStopping then channel.close(): Unit else read()

  private def read(): Unit =
    readingSince = System.nanoTime()
    channel.read(): Unit

  private def send(message: HttpObject | WebSocketFrame): ChannelFuture =
    unfinishedWrites += 1
    writingSince = System.nanoTime()
    channel
      .writeAndFlush(message)
      .addListener { (_: ChannelFuture) =>
        unfinishedWrites -= 1
        writingSince = if unfinishedWrites == 0 then NotWaiting else System.nanoTime()
      }

  override def channelActive(context: ChannelHandlerContext): Unit =
    closeWithoutHead()
    closeWhenIdle()
    context.fireChannelActive(): Unit

  override def channelRead(context: ChannelHandlerContext, message: Any): Unit =
    try
      message match
        case malformed: HttpObject if malformed.decoderResult.isFailure =>
          isAwaitingHead = false
          smallBody = None
          deliver(Some(Received.Malformed(malformed.decoderResult.cause)))
        case request: HttpRequest => receiveHead(request)
        case content: HttpContent => receiveContent(content)
        case frame: WebSocketFrame =>
          deliver(Some(Received.Frame(WebSocketSession.fromNetty(frame))))
        case _ => ()
    finally ReferenceCountUtil.release(message): Unit

  // A part of a head came, with no head in it yet.
  override def channelReadComplete(context: ChannelHandlerContext): Unit =
    if isAwaitingHead && reader.isDefined then closeWithoutHead()
    context.fireChannelReadComplete(): Unit

  override def channelInactive(context: ChannelHandlerContext): Unit =
    deliver(None)
    context.fireChannelInactive(): Unit

  override def exceptionCaught(context: ChannelHandlerContext, cause: Throwable): Unit =
    context.close(): Unit

  override def userEventTriggered(context: ChannelHandlerContext, event: Any): Unit =
    event match
      case Stopping => if isAwaitingHead && reader.isDefined then context.close(): Unit
      case other => context.fireUserEventTriggered(other): Unit

  private def receiveHead(request: HttpRequest): Unit =
    isAwaitingHead = false
    headDeadline.foreach(_.cancel(false))
    headDeadline = None
    isBodyOpen = true
    val length =
      if HttpUtil.isTransferEncodingChunked(request) then None
      else Some(HttpUtil.getContentLength(request, 0L))
    length.filter(_ <= MaxWholeBytes) match
      case Some(bytes) =>
        smallBody = Some(SmallBody(request, new Array[Byte](bytes.toInt)))
        read()
      case None => deliver(Some(Received.Request(request, None)))

  private def receiveContent(content: HttpContent): Unit =
    val isLast = content.isInstanceOf[LastHttpContent]
    if isLast then isBodyOpen = false
    smallBody match
      case Some(body) =>
        body.add(content.content)
        if isLast then
          smallBody = None
          deliver(Some(Received.Request(body.request, Some(body.bytes))))
        else read()
      case None =>
        val bytes = ByteBufUtil.getBytes(content.content)
        if bytes.nonEmpty then deliver(Some(Received.BodyPart(bytes)))
        else if isLast then deliver(Some(Received.BodyEnd))
        else read()

  private def closeWithoutHead(): Unit =
    if headDeadline.isEmpty then
      headDeadline = Some(after(limits.headTimeout)(() => channel.close(): Unit))

  private def closeWhenIdle(): Unit =
    def isOverdue(since: Long): Boolean =
      since != NotWaiting && System.nanoTime() - since >= limits.idleTimeout.toNanos
    after(limits.idleTimeout / 4) { () =>
      if isOverdue(readingSince) || isOverdue(writingSince) then channel.close(): Unit
      else if channel.isOpen then closeWhenIdle()
    }: Unit

  private def after(delay: FiniteDuration)(action: Runnable): ScheduledFuture[?] =
    channel.eventLoop.schedule(action, delay.toNanos, NANOSECONDS)

private[server] object HttpConnection:
  /** The name of the handler that a WebSocket takes out of the pipeline. */
  val HttpCodec = "http-codec"

  /** Up to this size a body arrives with its request, and leaves with its response. */
  val MaxWholeBytes: Int = 64 * 1024

  // The same as the largest message that http4s puts together from frames.
  private val MaxFrameBytes = 64 * 1024 * 1024

  private val NotWaiting = Long.MinValue

  /** Tells a connection that the server stops: it closes at once if no exchange is open. */
  case object Stopping

  private final class Reader(val take: Option[Received] => Unit)

  private final class SmallBody(val request: HttpRequest, val bytes: Array[Byte]):
    private var size = 0

    def add(part: ByteBuf): Unit =
      val length = part.readableBytes
      part.readBytes(bytes, size, length): Unit
      size += length

/** What a client sent. */
private[server] enum Received:
  /** Without a `body`, its parts are still to come. */
  case Request(head: HttpRequest, body: Option[Array[Byte]])
  case BodyPart(bytes: Array[Byte])
  case BodyEnd
  case Frame(frame: ReceivedFrame)
  case Malformed(cause: Throwable)
