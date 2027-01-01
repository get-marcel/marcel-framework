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
import io.netty.util.concurrent.{Future as NettyFuture, GlobalEventExecutor}
import org.http4s.HttpApp
import org.http4s.server.Server
import org.http4s.server.websocket.WebSocketBuilder2

import java.net.InetSocketAddress
import java.util.concurrent.TimeUnit.SECONDS
import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.duration.*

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
    */
  final case class Limits(
      headTimeout: FiniteDuration = 5.seconds,
      idleTimeout: FiniteDuration = 60.seconds,
      shutdownTimeout: FiniteDuration = 30.seconds,
      maxConnections: Int = 1024
  )

  /** Answers requests on `host` and `port`; port 0 takes a free one. */
  def serve(host: Host, port: Port, limits: Limits = Limits())(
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
        dispatcher.unsafeRunAndForget(HttpExchanges(connection, httpApp, webSockets).run)
      }
    yield new Server:
      val address: InetSocketAddress = channel.localAddress.asInstanceOf[InetSocketAddress]
      val isSecure: Boolean = false

  private def listen(host: Host, port: Port, limits: Limits, loops: NioEventLoopGroup)(
      onConnection: HttpConnection => Unit
  ): Resource[IO, Channel] =
    Resource
      .make(
        IO.defer {
          val isStopping = AtomicBoolean(false)
          val connections = DefaultChannelGroup(GlobalEventExecutor.INSTANCE, true)
          val bound = ServerBootstrap()
            .group(loops)
            .channel(classOf[NioServerSocketChannel])
            .handler(ConnectionLimit(limits.maxConnections))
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
                  val connection = HttpConnection.open(channel, limits, () => isStopping.get)
                  connections.add(channel)
                  onConnection(connection)
            )
            .bind(host.toString, port.value)
          completed(bound).as((bound.channel, connections, isStopping))
        }
      ) { (channel, connections, isStopping) =>
        val connectionsClosed = completed(connections.newCloseFuture())
        completed(channel.close()) *>
          IO(isStopping.set(true)) *>
          IO(
            connections.forEach(_.pipeline.fireUserEventTriggered(HttpConnection.Stopping): Unit)
          ) *>
          connectionsClosed.timeoutTo(limits.shutdownTimeout, IO.unit) *>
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

  /** Accepts no connection while `maximum` of them are open. */
  private final class ConnectionLimit(maximum: Int) extends ChannelInboundHandlerAdapter:
    // Only the event loop of the listening channel reads or writes it.
    private var openConnections = 0

    override def channelRead(context: ChannelHandlerContext, message: Any): Unit =
      message match
        case connection: Channel =>
          openConnections += 1
          if openConnections >= maximum then context.channel.config.setAutoRead(false): Unit
          connection.closeFuture.addListener((_: NettyFuture[Any]) =>
            context.executor.execute { () =>
              openConnections -= 1
              if openConnections < maximum then context.channel.config.setAutoRead(true): Unit
            }
          ): Unit
        case _ => ()
      context.fireChannelRead(message): Unit
