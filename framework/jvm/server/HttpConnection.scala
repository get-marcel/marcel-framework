package marcel.server

import cats.effect.IO
import cats.syntax.all.*
import com.comcast.ip4s.{IpAddress, SocketAddress}
import fs2.{Chunk, Stream}
import io.netty.buffer.{ByteBuf, ByteBufUtil, Unpooled}
import io.netty.channel.socket.{ChannelInputShutdownEvent, SocketChannel}
import io.netty.channel.{ChannelFuture, ChannelHandlerContext, ChannelInboundHandlerAdapter}
import io.netty.handler.codec.ByteToMessageDecoder
import io.netty.handler.codec.http.websocketx.{
  CorruptedWebSocketFrameException,
  WebSocket13FrameDecoder,
  WebSocket13FrameEncoder,
  WebSocketDecoderConfig,
  WebSocketFrame as NettyFrame
}
import io.netty.handler.codec.http.{
  FullHttpResponse,
  HttpContent,
  HttpHeaderNames,
  HttpObject,
  HttpRequest,
  HttpRequestDecoder,
  HttpResponseEncoder,
  HttpUtil,
  LastHttpContent
}
import io.netty.util.ReferenceCountUtil
import io.netty.util.concurrent.ScheduledFuture
import marcel.runtime.MarcelLog
import org.http4s.headers.`Transfer-Encoding`
import org.http4s.websocket.WebSocketFrame
import org.http4s.{EntityBody, TransferCoding}

import java.io.IOException
import java.util.List as JavaList
import java.util.concurrent.TimeUnit.NANOSECONDS
import scala.jdk.CollectionConverters.*
import scala.util.control.NoStackTrace

/** One client's connection, as `IO`s that one exchange at a time runs. */
private[server] final class HttpConnection private (
    channel: SocketChannel,
    limits: NettyServer.Limits
) extends ChannelInboundHandlerAdapter:
  import HttpConnection.*

  val localAddress: SocketAddress[IpAddress] =
    SocketAddress.fromInetSocketAddress(channel.localAddress)
  val remoteAddress: SocketAddress[IpAddress] =
    SocketAddress.fromInetSocketAddress(channel.remoteAddress)

  // A hot path, so mutable: only the channel's event loop may use these.
  private val encoder = HttpResponseEncoder()
  private val requests = Inbox[IncomingRequest]()
  private val frames = Inbox[WebSocketFrame]()
  private var decoder: OnDemandDecoder = RequestDecoder()
  private var arriving = Arriving.BetweenRequests
  private var lastReadAt = System.nanoTime()
  private var writingSince: Option[Long] = None

  def isStopping: Boolean = !channel.parent.isOpen

  /** The next request, or `None` if the connection closed or cannot take one. */
  val nextRequest: IO[Option[IncomingRequest]] = receive(requests)(awaitRequest)

  /** Sends a whole response, and then does what [[nextRequest]] does. */
  def answerThenNextRequest(response: FullHttpResponse): IO[Option[IncomingRequest]] =
    // One `IO`: a second one would cost each request a fiber hop.
    receive(requests) { callback =>
      sendOnEventLoop(response).addListener((sending: ChannelFuture) =>
        outcomeOf(sending).fold(failure => callback(Left(failure)), _ => awaitRequest(callback))
      ): Unit
    }

  /** The next frame, or `None` once the connection is closed. */
  val nextFrame: IO[Option[WebSocketFrame]] = receive(frames)(takeFrom(frames))

  /** Completes when the system took all of `message`. */
  def write(message: HttpObject): IO[Unit] = send(message)

  /** Completes when the system took all of `frame`. Only after [[upgrade]]. */
  def writeFrame(frame: WebSocketFrame): IO[Unit] = send(WebSocketFrames.toNetty(frame))

  private def send(message: HttpObject | NettyFrame): IO[Unit] =
    IO.async_ { callback =>
      onEventLoop { () =>
        sendOnEventLoop(message).addListener((sending: ChannelFuture) =>
          callback(outcomeOf(sending))
        ): Unit
      }
    }

  /** Sends the handshake response, and speaks WebSocket from there on. */
  def upgrade(handshake: FullHttpResponse): IO[Unit] =
    IO.async_ { callback =>
      onEventLoop { () =>
        sendOnEventLoop(handshake).addListener { (sending: ChannelFuture) =>
          if sending.isSuccess then speakWebSocket()
          callback(outcomeOf(sending))
        }: Unit
      }
    }

  val close: IO[Unit] = IO(channel.close(): Unit)

  private def onEventLoop(action: Runnable): Unit =
    if channel.eventLoop.inEventLoop then action.run() else channel.eventLoop.execute(action)

  private def receive[A](inbox: Inbox[A])(ask: Callback[A] => Unit): IO[Option[A]] =
    IO.async { callback =>
      IO {
        // Only the event loop uses it.
        var receivedMessage: Option[A] = None
        val reader: Callback[A] = result =>
          receivedMessage = result.toOption.flatten
          callback(result)
        onEventLoop(() => ask(reader))
        // Runs only if the wait was canceled, so nobody else has the message.
        Some(IO(onEventLoop(() => inbox.forget(reader, receivedMessage))))
      }
    }

  private def takeFrom[A](inbox: Inbox[A])(callback: Callback[A]): Unit =
    inbox.await(callback)
    if inbox.isAwaited then decodeThenRead()

  private def awaitRequest(callback: Callback[IncomingRequest]): Unit =
    requests.await(callback)
    if requests.isAwaited then
      arriving match
        case Arriving.BetweenRequests | Arriving.Head(_) if !isStopping => decodeThenRead()
        case _ => channel.close(): Unit

  private def decodeThenRead(): Unit =
    if decoder.hasBytes then channel.pipeline.fireChannelRead(Unpooled.EMPTY_BUFFER): Unit
    readAhead()

  /** Reads, unless bytes that nobody asked for yet already wait. */
  private def readAhead(): Unit = if isReading || !decoder.hasBytes then read()

  private def read(): Unit =
    lastReadAt = System.nanoTime()
    channel.read(): Unit

  private def sendOnEventLoop(message: HttpObject | NettyFrame): ChannelFuture =
    writingSince = Some(System.nanoTime())
    channel.writeAndFlush(message).addListener((_: ChannelFuture) => writingSince = None)

  private def speakWebSocket(): Unit =
    val pipeline = channel.pipeline
    val requestDecoder = decoder
    decoder = FrameDecoder()
    pipeline.replace(encoder, "web-socket-encoder", WebSocket13FrameEncoder(false)): Unit
    // Netty hands the bytes that came early to the new decoder.
    pipeline.replace(requestDecoder, "web-socket-decoder", decoder): Unit

  override def channelActive(context: ChannelHandlerContext): Unit =
    limitHeadTime()
    closeWhenIdle()
    context.fireChannelActive(): Unit

  override def channelRead(context: ChannelHandlerContext, message: Any): Unit =
    try
      message match
        case malformed: HttpObject if malformed.decoderResult.isFailure =>
          receiveMalformed(malformed.decoderResult.cause)
        case request: HttpRequest => receiveHead(request)
        case content: HttpContent => receiveContent(content)
        case frame: NettyFrame => frames.deliver(WebSocketFrames.fromNetty(frame))
        case _ => ()
    finally ReferenceCountUtil.release(message): Unit

  override def channelReadComplete(context: ChannelHandlerContext): Unit =
    // Also while the app works: else each request changes the selector twice.
    readAhead()
    context.fireChannelReadComplete(): Unit

  override def exceptionCaught(context: ChannelHandlerContext, cause: Throwable): Unit =
    cause match
      // The decoder closes the connection after it sent the reason.
      case _: CorruptedWebSocketFrameException => ()
      case _: IOException => context.close(): Unit
      case failure =>
        MarcelLog.lineSync(None, s"http: ${MarcelLog.describe(failure)}")
        context.close(): Unit

  override def userEventTriggered(context: ChannelHandlerContext, event: Any): Unit =
    event match
      case Stopping =>
        arriving match
          case Arriving.BetweenRequests | Arriving.Head(_) if requests.isAwaited =>
            context.close(): Unit
          case _ => ()
      // The client ended its side, and may still wait for an answer.
      case ChannelInputShutdownEvent.INSTANCE => endInboxes()
      case other => context.fireUserEventTriggered(other): Unit

  private def end(): Unit =
    cancelHeadDeadline()
    endInboxes()
    arriving = Arriving.Ignored

  private def endInboxes(): Unit =
    requests.end(Right(()))
    frames.end(Right(()))
    arriving match
      case Arriving.LargeBody(parts) => parts.end(Left(ConnectionClosed()))
      case _ => ()

  private def isReading: Boolean =
    requests.isAwaited || frames.isAwaited || (arriving match
      case Arriving.LargeBody(parts) => parts.isAwaited
      case _ => false)

  private def receiveHead(request: HttpRequest): Unit =
    cancelHeadDeadline()
    val transferEncodings = request.headers.getAll(HttpHeaderNames.TRANSFER_ENCODING).asScala
    // A client that expects `100 Continue` may wait for the app's answer.
    val isSmall = transferEncodings.isEmpty && !HttpUtil.is100ContinueExpected(request) &&
      HttpUtil.getContentLength(request, 0L) <= MaxWholeBytes
    if !transferEncodings.forall(isOnlyChunked) then receiveMalformed(UnsupportedTransferEncoding())
    else if isSmall then arriving = Arriving.SmallBody(request, Array.emptyByteArray)
    else
      val parts = Inbox[Chunk[Byte]]()
      arriving = Arriving.LargeBody(parts)
      val body = Stream.repeatEval(receive(parts)(takeFrom(parts))).unNoneTerminate.unchunks
      requests.deliver(IncomingRequest.WellFormed(request, IncomingBody.Streamed(body)))

  private def receiveContent(content: HttpContent): Unit =
    val bytes = ByteBufUtil.getBytes(content.content)
    val isLast = content.isInstanceOf[LastHttpContent]
    arriving match
      case Arriving.BetweenRequests | Arriving.Head(_) | Arriving.Ignored => ()
      case Arriving.SmallBody(head, start) =>
        val body = if start.isEmpty then bytes else start ++ bytes
        if isLast then
          arriving = Arriving.BetweenRequests
          val whole = IncomingBody.Whole(Chunk.array(body))
          requests.deliver(IncomingRequest.WellFormed(head, whole))
        else arriving = Arriving.SmallBody(head, body)
      case Arriving.LargeBody(parts) =>
        if bytes.nonEmpty then parts.deliver(Chunk.array(bytes))
        if isLast then
          arriving = Arriving.BetweenRequests
          parts.end(Right(()))

  private def receiveMalformed(cause: Throwable): Unit =
    val before = arriving
    cancelHeadDeadline()
    arriving = Arriving.Ignored
    before match
      case Arriving.LargeBody(parts) => parts.end(Left(MalformedBody(cause)))
      case Arriving.Ignored => ()
      case _ => requests.deliver(IncomingRequest.Malformed(cause))

  private def limitHeadTime(): Unit =
    val close: Runnable = () => channel.close(): Unit
    val deadline = channel.eventLoop.schedule(close, limits.headTimeout.toNanos, NANOSECONDS)
    arriving = Arriving.Head(deadline)

  private def cancelHeadDeadline(): Unit =
    arriving match
      case Arriving.Head(deadline) => deadline.cancel(false): Unit
      case _ => ()

  private def closeWhenIdle(): Unit =
    def isOverdue(since: Long): Boolean =
      System.nanoTime() - since >= limits.idleTimeout.toNanos
    val closeIfIdle: Runnable = () =>
      if (isReading && isOverdue(lastReadAt)) || writingSince.exists(isOverdue) then
        channel.close(): Unit
    val interval = limits.idleTimeout.toNanos / 4
    val checks =
      channel.eventLoop.scheduleWithFixedDelay(closeIfIdle, interval, interval, NANOSECONDS)
    channel.closeFuture.addListener((_: ChannelFuture) => checks.cancel(false): Unit): Unit

  /** Leaves the bytes as they are while nobody waits for what they hold. */
  private trait OnDemandDecoder extends ByteToMessageDecoder:
    def hasBytes: Boolean = super.actualReadableBytes > 0

    abstract override protected def decode(
        context: ChannelHandlerContext,
        bytes: ByteBuf,
        messages: JavaList[Object]
    ): Unit = if isReading then super.decode(context, bytes, messages)

    // Netty's own would read on and on while nothing is decoded.
    override def channelReadComplete(context: ChannelHandlerContext): Unit =
      context.fireChannelReadComplete(): Unit

  private final class RequestDecoder
      extends HttpRequestDecoder(MaxRequestLineBytes, MaxHeadersBytes, MaxReadBytes),
        OnDemandDecoder:
    override protected def decode(
        context: ChannelHandlerContext,
        bytes: ByteBuf,
        messages: JavaList[Object]
    ): Unit =
      super.decode(context, bytes, messages)
      arriving match
        case Arriving.BetweenRequests if requests.isAwaited && messages.isEmpty => limitHeadTime()
        case _ => ()

  private final class FrameDecoder extends WebSocket13FrameDecoder(FrameRules), OnDemandDecoder

private[server] object HttpConnection:
  /** The most bytes of a body that are held together, or leave in one write. */
  val MaxWholeBytes: Int = 64 * 1024

  val MaxReadBytes: Int = 16 * 1024

  private val MaxRequestLineBytes = 40 * 1024
  private val MaxHeadersBytes = 40 * 1024

  // The same as the largest message that http4s puts together from frames.
  private val MaxFrameBytes = 64 * 1024 * 1024

  private val FrameRules = WebSocketDecoderConfig
    .newBuilder()
    .maxFramePayloadLength(MaxFrameBytes)
    .expectMaskedFrames(true)
    .allowExtensions(false)
    .build()

  /** The server stops: a connection with no open exchange closes at once. */
  case object Stopping

  /** Ends an exchange whose connection is gone. */
  final class ConnectionClosed extends IOException("the connection is closed") with NoStackTrace

  /** Ends a request body that breaks the rules of HTTP. */
  final class MalformedBody(cause: Throwable)
      extends IOException("the request body is malformed", cause)
      with NoStackTrace

  private final class UnsupportedTransferEncoding
      extends IOException("the transfer encoding is not chunked")
      with NoStackTrace

  /** Puts a new connection and its codec in the pipeline of `channel`. */
  def open(channel: SocketChannel, limits: NettyServer.Limits): HttpConnection =
    val connection = HttpConnection(channel, limits)
    channel.pipeline.addLast(connection.encoder, connection.decoder, connection): Unit
    channel.closeFuture.addListener((_: ChannelFuture) => connection.end()): Unit
    connection

  private def outcomeOf(sending: ChannelFuture): Either[Throwable, Unit] =
    if sending.isSuccess then Right(())
    else
      sending.cause match
        case _: IOException => Left(ConnectionClosed())
        case failure => Left(failure)

  private def isOnlyChunked(transferEncoding: String): Boolean =
    `Transfer-Encoding`
      .parse(transferEncoding)
      .exists(_.values.forall(_ === TransferCoding.chunked))

  private type Callback[A] = Either[Throwable, Option[A]] => Unit

  /** What the next bytes of the client belong to. */
  private enum Arriving:
    case BetweenRequests
    case Head(deadline: ScheduledFuture[?])
    case SmallBody(head: HttpRequest, start: Array[Byte])
    case LargeBody(parts: Inbox[Chunk[Byte]])

    /** Nothing more is taken: a request was refused, or the connection closed. */
    case Ignored

  /** Hands each message to the waiting reader, or the next if that one left. */
  private final class Inbox[A]:
    private var reader: Option[Callback[A]] = None
    private var unreadMessage: Option[A] = None
    private var ending: Option[Either[Throwable, Unit]] = None

    def isAwaited: Boolean = reader.isDefined

    def deliver(message: A): Unit = answer(Right(Some(message)))

    /** What every reader gets from now on. */
    def end(result: Either[Throwable, Unit]): Unit =
      ending = ending.orElse(Some(result))
      ending.foreach(result => answer(result.as(None)))

    def await(callback: Callback[A]): Unit =
      reader = Some(callback)
      unreadMessage match
        case Some(message) =>
          unreadMessage = None
          deliver(message)
        case None => ending.foreach(result => answer(result.as(None)))

    /** Ends a canceled wait, and gives `receivedMessage` to the next reader. */
    def forget(callback: Callback[A], receivedMessage: Option[A]): Unit =
      if reader.contains(callback) then reader = None
      // After a cancel in the background, the next reader may already wait.
      if isAwaited then receivedMessage.foreach(deliver)
      else unreadMessage = receivedMessage.orElse(unreadMessage)

    private def answer(result: Either[Throwable, Option[A]]): Unit =
      val waiting = reader
      reader = None
      waiting.foreach(_(result))

/** What a client sent where a request was expected. */
private[server] enum IncomingRequest:
  case WellFormed(head: HttpRequest, body: IncomingBody)
  case Malformed(cause: Throwable)

private[server] enum IncomingBody:
  case Whole(bytes: Chunk[Byte])

  /** Still arriving, or too large to hold. */
  case Streamed(body: EntityBody[IO])
