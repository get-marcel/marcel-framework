package marcel.server

import cats.effect.std.Dispatcher
import cats.effect.{IO, Resource}
import com.comcast.ip4s.{Host, Port}
import io.netty.bootstrap.ServerBootstrap
import io.netty.channel.group.DefaultChannelGroup
import io.netty.channel.nio.NioEventLoopGroup
import io.netty.channel.socket.SocketChannel
import io.netty.channel.socket.nio.NioServerSocketChannel
import io.netty.channel.{
  AdaptiveRecvByteBufAllocator,
  Channel,
  ChannelHandlerContext,
  ChannelInboundHandlerAdapter,
  ChannelInitializer,
  ChannelOption,
  ServerChannelRecvByteBufAllocator
}
import io.netty.util.AttributeKey
import io.netty.util.concurrent.{Future as NettyFuture, GlobalEventExecutor}
import org.http4s.HttpApp
import org.http4s.server.Server
import org.http4s.server.websocket.WebSocketBuilder2

import java.net.InetSocketAddress
import java.util.concurrent.TimeUnit.SECONDS
import scala.concurrent.duration.*
import scala.concurrent.{ExecutionContext, Future}

/** An HTTP/1.1 and WebSocket server that runs an http4s app over Netty. */
private[marcel] object NettyServer:

  /** @param headTimeout
    *   how long the server waits for the first head of a connection, or for the rest of a later one
    * @param idleTimeout
    *   how long a connection may wait for its client to send or to receive. It may close up to a
    *   quarter of this later.
    * @param shutdownTimeout
    *   how long the release waits for open exchanges and WebSockets before it cancels them. It
    *   still waits for code in them that cannot be canceled.
    * @param maxConnections
    *   how many connections are served at once. One counts until its last request ends, even if its
    *   client left before.
    */
  final case class Limits(
      headTimeout: FiniteDuration = 5.seconds,
      idleTimeout: FiniteDuration = 60.seconds,
      shutdownTimeout: FiniteDuration = 30.seconds,
      maxConnections: Int = 1024
  )

  /** Answers requests on `host` and `port`; port 0 takes a free one. */
  def serve(
      host: Host,
      port: Port,
      limits: Limits = Limits(),
      direct: HttpExchanges.Direct = HttpExchanges.Direct((_, _) => None)
  )(
      app: WebSocketBuilder2[IO] => HttpApp[IO]
  ): Resource[IO, Server] =
    for
      webSockets <- Resource.eval(WebSocketBuilder2[IO])
      loops <- Resource.make(
        IO(NioEventLoopGroup(Runtime.getRuntime.availableProcessors))
      )(group => completed(group.shutdownGracefully(0, 5, SECONDS)))
      // Ends the exchanges that outlast the shutdown timeout.
      dispatcher <- Dispatcher.parallel[IO](await = false)
      httpApp = app(webSockets)
      channel <- listen(host, port, limits, loops) { connection =>
        dispatcher.unsafeToFuture(HttpExchanges(connection, httpApp, webSockets, direct).run)
      }
    yield new Server:
      val address: InetSocketAddress = channel.localAddress.asInstanceOf[InetSocketAddress]
      val isSecure: Boolean = false

  private def listen(host: Host, port: Port, limits: Limits, loops: NioEventLoopGroup)(
      startExchanges: HttpConnection => Future[Unit]
  ): Resource[IO, Channel] =
    Resource
      .make(
        IO.defer {
          val openConnections = OpenConnections(limits.maxConnections)
          val connections = DefaultChannelGroup(GlobalEventExecutor.INSTANCE, true)
          val bound = ServerBootstrap()
            .group(loops)
            .channel(classOf[NioServerSocketChannel])
            .handler(openConnections)
            // Otherwise several connections pass the limit at once.
            .option(ChannelOption.RCVBUF_ALLOCATOR, ServerChannelRecvByteBufAllocator())
            // `HttpConnection` asks for each read.
            .childOption(ChannelOption.AUTO_READ, java.lang.Boolean.FALSE)
            // A client may end its side and still wait for the answer.
            .childOption(ChannelOption.ALLOW_HALF_CLOSURE, java.lang.Boolean.TRUE)
            // Nagle's algorithm would hold a small write until a delayed client ACK.
            .childOption(ChannelOption.TCP_NODELAY, java.lang.Boolean.TRUE)
            .childOption(
              ChannelOption.RCVBUF_ALLOCATOR,
              AdaptiveRecvByteBufAllocator(64, 2048, HttpConnection.MaxReadBytes)
            )
            .childHandler(
              new ChannelInitializer[SocketChannel]:
                def initChannel(channel: SocketChannel): Unit =
                  val connection = HttpConnection.open(channel, limits)
                  connections.add(channel)
                  channel.attr(Exchanges).set(startExchanges(connection))
            )
            .bind(host.toString, port.value)
          completed(bound).as((bound.channel, connections, openConnections))
        }
      ) { (channel, connections, openConnections) =>
        completed(channel.close()) *>
          IO(
            connections.forEach(_.pipeline.fireUserEventTriggered(HttpConnection.Stopping): Unit)
          ) *>
          completed(openConnections.allEnded).timeoutTo(limits.shutdownTimeout, IO.unit) *>
          completed(connections.close())
      }
      .map((channel, _, _) => channel)

  /** Starts `future` and waits for it. Only the wait can be canceled. */
  private def completed(future: => NettyFuture[?]): IO[Unit] =
    IO.async { callback =>
      IO {
        future.addListener((done: NettyFuture[Any]) =>
          callback(Option(done.cause).toLeft(()))
        ): Unit
        Some(IO.unit)
      }
    }

  // They may end long after the client closed the connection.
  private val Exchanges: AttributeKey[Future[Unit]] =
    AttributeKey.valueOf(classOf[HttpExchanges], "exchanges")

  /** Takes up to `maximum` connections, each open until its exchanges end. */
  private final class OpenConnections(maximum: Int) extends ChannelInboundHandlerAdapter:
    private val ended = GlobalEventExecutor.INSTANCE.newPromise[Unit]()
    // Only the event loop of the listening channel reads or writes it.
    private var count = 0

    /** Completes when the server no longer listens and no connection is open. */
    def allEnded: NettyFuture[Unit] = ended

    override def channelRead(context: ChannelHandlerContext, message: Any): Unit =
      message match
        case connection: Channel =>
          count += 1
          if count >= maximum then context.channel.config.setAutoRead(false): Unit
          connection.closeFuture.addListener((_: NettyFuture[Any]) =>
            // A connection that could not be set up has none.
            Option(connection.attr(Exchanges).get)
              .getOrElse(Future.unit)
              .onComplete(_ => context.executor.execute(() => release(context)))(using
                ExecutionContext.parasitic
              )
          ): Unit
        case _ => ()
      context.fireChannelRead(message): Unit

    override def channelInactive(context: ChannelHandlerContext): Unit =
      endIfLast(context)
      context.fireChannelInactive(): Unit

    private def release(context: ChannelHandlerContext): Unit =
      count -= 1
      if count < maximum then context.channel.config.setAutoRead(true): Unit
      endIfLast(context)

    private def endIfLast(context: ChannelHandlerContext): Unit =
      if count == 0 && !context.channel.isOpen then ended.trySuccess(()): Unit
