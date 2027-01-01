package marcel.test

import cats.effect.IO
import com.comcast.ip4s.{ipv4, port}
import marcel.server.NettyServer
import org.http4s.{HttpApp, Response, Status}

import scala.concurrent.duration.Duration

/** Loopback servers for tests that need a real socket rather than a direct `HttpRoutes` call.
  *
  * Shutdown is deliberately NOT graceful: an HTTP client can keep its socket alive for seconds
  * after it disconnects, and the server's graceful shutdown waits for it. `f` always completes
  * before the release, so nothing under test is cut short.
  */
object StubServer:

  /** Serve `app` on a loopback ephemeral port and hand its host/port to `f`. */
  def withApp[A](app: HttpApp[IO])(f: (String, Int) => IO[A]): IO[A] =
    NettyServer
      .serve(ipv4"127.0.0.1", port"0", NettyServer.Limits(shutdownTimeout = Duration.Zero))(_ =>
        app
      )
      .use(server => f("127.0.0.1", server.baseUri.authority.flatMap(_.port).get))

  /** A stub answering EVERY request with `status` — an app that either carries the endpoint under
    * test (204), predates it (404), or is simply broken (500).
    */
  def withStatus[A](status: Status)(f: (String, Int) => IO[A]): IO[A] =
    withApp(HttpApp[IO](_ => IO.pure(Response[IO](status))))(f)
