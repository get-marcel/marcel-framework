package marcel.server

import cats.effect.IO
import com.comcast.ip4s.{IpAddress, SocketAddress}
import fs2.{Chunk, Stream}
import io.netty.buffer.{ByteBuf, ByteBufUtil}
import io.netty.channel.socket.{ChannelInputShutdownEvent, SocketChannel}
import io.netty.channel.{ChannelFuture, ChannelHandlerContext, ChannelInboundHandlerAdapter}
import io.netty.handler.codec.http.websocketx.{
  CorruptedWebSocketFrameException,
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
  HttpRequestDecoder,
  HttpResponseEncoder,
  HttpUtil,
  LastHttpContent
}
import io.netty.util.ReferenceCountUtil
import io.netty.util.concurrent.ScheduledFuture
import marcel.runtime.MarcelLog
import org.http4s.websocket.WebSocketFrame as ReceivedFrame
import org.http4s.{EmptyBody, EntityBody}

import java.io.IOException
import java.util.List as JavaList
import java.util.concurrent.TimeUnit.NANOSECONDS
import scala.collection.immutable.Queue
import scala.concurrent.duration.FiniteDuration
import scala.util.control.NoStackTrace

/** One client's connection, as `IO`s that one exchange at a time runs. */
private[server] final class HttpConnection private (
    channel: SocketChannel,
    limits: NettyServer.Limits,
    isServerStopping: () => Boolean
) extends ChannelInboundHandlerAdapter:
  import HttpConnection.*

  val localAddress: SocketAddress[IpAddress] =
    SocketAddress.fromInetSocketAddress(channel.localAddress)
  val remoteAddress: SocketAddress[IpAddress] =
    SocketAddress.fromInetSocketAddress(channel.remoteAddress)

  // Mutable, as a measured hot path: only the channel's event loop uses these.
  private val encoder = HttpResponseEncoder()
  private val decoder = RequestDecoder()
  private val requests = Inbox[Received]()
  private val frames = Inbox[ReceivedFrame]()
  private var arriving = Arriving.Head(None)
  private var lastReadAt = System.nanoTime()
  private var writingSince: Option[Long] = None

  def isStopping: Boolean = isServerStopping()

  /** The next request, or `None` if the connection closed or cannot take one. */
  val nextRequest: IO[Option[Received]] = receive(requests)(awaitRequest)

  /** Sends a whole response, and then does what [[nextRequest]] does. */
  def answerThenNextRequest(response: FullHttpResponse): IO[Option[Received]] =
    receive(requests) { callback =>
      send(response).addListener((sending: ChannelFuture) =>
        outcomeOf(sending).fold(failure => callback(Left(failure)), _ => awaitRequest(callback))
      ): Unit
    }

  /** The next frame, or `None` once the connection is closed. */
  val nextFrame: IO[Option[ReceivedFrame]] = receive(frames)(takeFrom(frames))

  /** Completes when the system took all of `message`. */
  def write(message: HttpObject | WebSocketFrame): IO[Unit] =
    IO.async_ { callback =>
      onEventLoop { () =>
        send(message).addListener((sending: ChannelFuture) => callback(outcomeOf(sending))): Unit
      }
    }

  /** Sends the handshake response, and speaks WebSocket from there on. */
  def upgrade(handshake: FullHttpResponse): IO[Unit] =
    IO.async_ { callback =>
      onEventLoop { () =>
        send(handshake).addListener { (sending: ChannelFuture) =>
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
        onEventLoop(() => ask(callback))
        Some(IO(onEventLoop(() => inbox.forget(callback))))
      }
    }

  private def takeFrom[A](inbox: Inbox[A])(callback: Callback[A]): Unit =
    inbox.take(callback)
    if inbox.isAwaited then read()

  private def awaitRequest(callback: Callback[Received]): Unit =
    requests.take(callback)
    if requests.isAwaited then
      if isStopping || arrivingParts.isDefined then channel.close(): Unit
      else
        limitHeadTime()
        read()

  private def read(): Unit =
    lastReadAt = System.nanoTime()
    channel.read(): Unit

  private def send(message: HttpObject | WebSocketFrame): ChannelFuture =
    writingSince = Some(System.nanoTime())
    channel.writeAndFlush(message).addListener((_: ChannelFuture) => writingSince = None)

  private def speakWebSocket(): Unit =
    val decoderConfig = WebSocketDecoderConfig
      .newBuilder()
      .maxFramePayloadLength(MaxFrameBytes)
      .expectMaskedFrames(true)
      .allowExtensions(false)
      .build()
    val pipeline = channel.pipeline
    pipeline.replace(encoder, "web-socket-encoder", WebSocket13FrameEncoder(false)): Unit
    pipeline.replace(decoder, "web-socket-decoder", WebSocket13FrameDecoder(decoderConfig)): Unit

  override def channelActive(context: ChannelHandlerContext): Unit =
    arriving = Arriving.Head(Some(headDeadline()))
    closeWhenIdle()
    context.fireChannelActive(): Unit

  override def channelRead(context: ChannelHandlerContext, message: Any): Unit =
    try
      message match
        case malformed: HttpObject if malformed.decoderResult.isFailure =>
          receiveMalformed(malformed.decoderResult.cause)
        case request: HttpRequest => receiveHead(request)
        case content: HttpContent => receiveContent(content)
        case frame: WebSocketFrame => frames.add(WebSocketSession.fromNetty(frame))
        case _ => ()
    finally ReferenceCountUtil.release(message): Unit

  override def channelReadComplete(context: ChannelHandlerContext): Unit =
    if requests.isAwaited then limitHeadTime()
    // To read ahead spares two changes of the selector for each request.
    if !hasUnread then read()
    context.fireChannelReadComplete(): Unit

  override def exceptionCaught(context: ChannelHandlerContext, cause: Throwable): Unit =
    cause match
      // The decoder closes the connection after it sent the reason.
      case _: CorruptedWebSocketFrameException => ()
      case _: IOException => context.close(): Unit
      case failure =>
        MarcelLog.lineSync(None, describe(failure))
        context.close(): Unit

  override def userEventTriggered(context: ChannelHandlerContext, event: Any): Unit =
    event match
      case Stopping =>
        arriving match
          case Arriving.Head(_) if requests.isAwaited => context.close(): Unit
          case _ => ()
      // The client ended its side, and may still wait for an answer.
      case ChannelInputShutdownEvent.INSTANCE => endInboxes()
      case other => context.fireUserEventTriggered(other): Unit

  private def endInboxes(): Unit =
    requests.end(Right(None))
    frames.end(Right(None))
    arrivingParts.foreach(_.end(Left(ConnectionClosed())))

  private def arrivingParts: Option[Inbox[Chunk[Byte]]] = arriving match
    case Arriving.LargeBody(parts) => Some(parts)
    case _ => None

  private def isReading: Boolean =
    requests.isAwaited || frames.isAwaited || arrivingParts.exists(_.isAwaited)

  private def hasUnread: Boolean =
    requests.hasUnread || frames.hasUnread || arrivingParts.exists(_.hasUnread)

  private def receiveHead(request: HttpRequest): Unit =
    arriving match
      case Arriving.Head(Some(deadline)) => deadline.cancel(false): Unit
      case _ => ()
    val isSmall = !HttpUtil.isTransferEncodingChunked(request) &&
      HttpUtil.getContentLength(request, 0L) <= MaxWholeBytes
    if isSmall then arriving = Arriving.SmallBody(request, Array.emptyByteArray)
    else
      val parts = Inbox[Chunk[Byte]]()
      arriving = Arriving.LargeBody(parts)
      val body = Stream.repeatEval(receive(parts)(takeFrom(parts))).unNoneTerminate.unchunks
      requests.add(Received.Request(request, body))

  private def receiveContent(content: HttpContent): Unit =
    val bytes = ByteBufUtil.getBytes(content.content)
    val isLast = content.isInstanceOf[LastHttpContent]
    arriving match
      case Arriving.Head(_) => ()
      case Arriving.SmallBody(head, start) =>
        val body = if start.isEmpty then bytes else start ++ bytes
        if isLast then
          arriving = Arriving.Head(None)
          val whole = if body.isEmpty then EmptyBody else Stream.chunk(Chunk.array(body))
          requests.add(Received.Request(head, whole))
        else arriving = Arriving.SmallBody(head, body)
      case Arriving.LargeBody(parts) =>
        if bytes.nonEmpty then parts.add(Chunk.array(bytes))
        if isLast then
          arriving = Arriving.Head(None)
          parts.end(Right(None))

  private def receiveMalformed(cause: Throwable): Unit =
    arrivingParts.fold(requests.add(Received.Malformed(cause)))(_.end(Left(cause)))

  private def limitHeadTime(): Unit =
    arriving match
      case Arriving.Head(None) if decoder.hasPartialMessage =>
        arriving = Arriving.Head(Some(headDeadline()))
      case _ => ()

  private def headDeadline(): ScheduledFuture[?] =
    after(limits.headTimeout)(() => channel.close(): Unit)

  private def closeWhenIdle(): Unit =
    def isOverdue(since: Long): Boolean =
      System.nanoTime() - since >= limits.idleTimeout.toNanos
    after(limits.idleTimeout / 4) { () =>
      if (isReading && isOverdue(lastReadAt)) || writingSince.exists(isOverdue) then
        channel.close(): Unit
      else if channel.isOpen then closeWhenIdle()
    }: Unit

  private def after(delay: FiniteDuration)(action: Runnable): ScheduledFuture[?] =
    channel.eventLoop.schedule(action, delay.toNanos, NANOSECONDS)

private[server] object HttpConnection:
  /** A body of up to this size reaches the app, and the client, whole. */
  val MaxWholeBytes: Int = 64 * 1024

  val MaxReadBytes: Int = 16 * 1024

  private val MaxRequestLineBytes = 40 * 1024
  private val MaxHeadersBytes = 40 * 1024

  // The same as the largest message that http4s puts together from frames.
  private val MaxFrameBytes = 64 * 1024 * 1024

  /** The server stops: a connection with no open exchange closes at once. */
  case object Stopping

  /** Ends an exchange whose connection is gone. */
  final class ConnectionClosed extends IOException("the connection is closed") with NoStackTrace

  /** Puts a new connection and its codec in the pipeline of `channel`. */
  def open(
      channel: SocketChannel,
      limits: NettyServer.Limits,
      isServerStopping: () => Boolean
  ): HttpConnection =
    val connection = HttpConnection(channel, limits, isServerStopping)
    channel.pipeline.addLast(connection.encoder, connection.decoder, connection): Unit
    channel.closeFuture.addListener((_: ChannelFuture) => connection.endInboxes()): Unit
    connection

  private def outcomeOf(sending: ChannelFuture): Either[Throwable, Unit] =
    if sending.isSuccess then Right(())
    else
      sending.cause match
        case _: IOException => Left(ConnectionClosed())
        case failure => Left(failure)

  /** The log line of `failure`, with the start of its stack trace. */
  def describe(failure: Throwable): String =
    (s"http: $failure" :: failure.getStackTrace.take(10).toList).mkString("\n  ")

  private type Callback[A] = Either[Throwable, Option[A]] => Unit

  /** What the client sends at the moment. */
  private enum Arriving:
    case Head(deadline: Option[ScheduledFuture[?]])
    case SmallBody(head: HttpRequest, start: Array[Byte])
    case LargeBody(parts: Inbox[Chunk[Byte]])

  /** Messages in the order they came, for one reader at a time. */
  private final class Inbox[A]:
    private var unread = Queue.empty[A]
    private var reader: Option[Callback[A]] = None
    private var ending: Option[Either[Throwable, Option[A]]] = None

    def isAwaited: Boolean = reader.isDefined

    def hasUnread: Boolean = unread.nonEmpty

    def add(message: A): Unit = reader match
      case Some(callback) =>
        reader = None
        callback(Right(Some(message)))
      case None => unread = unread.enqueue(message)

    /** What every reader gets after the last message. */
    def end(result: Either[Throwable, Option[A]]): Unit =
      ending = ending.orElse(Some(result))
      reader.foreach(_(result))
      reader = None

    def take(callback: Callback[A]): Unit = unread.dequeueOption match
      case Some((message, rest)) =>
        unread = rest
        callback(Right(Some(message)))
      case None => ending.fold { reader = Some(callback) }(callback)

    def forget(callback: Callback[A]): Unit = if reader.contains(callback) then reader = None

  /** Also tells whether the client is in the middle of a message. */
  private final class RequestDecoder
      extends HttpRequestDecoder(MaxRequestLineBytes, MaxHeadersBytes, MaxReadBytes):
    private var isInsideMessage = false

    def hasPartialMessage: Boolean = isInsideMessage

    override protected def decode(
        context: ChannelHandlerContext,
        bytes: ByteBuf,
        messages: JavaList[Object]
    ): Unit =
      val decodedBefore = messages.size
      super.decode(context, bytes, messages)
      isInsideMessage = messages.size == decodedBefore

/** What a client sent where a request was expected. */
private[server] enum Received:
  case Request(head: HttpRequest, body: EntityBody[IO])
  case Malformed(cause: Throwable)
