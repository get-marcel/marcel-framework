package marcel.test

import cats.effect.IO
import com.comcast.ip4s.{ipv4, port}
import org.http4s.{HttpApp, Response, Status}
import org.http4s.ember.server.EmberServerBuilder

import scala.concurrent.duration.Duration

/** Loopback Ember servers for tests that need a real socket rather than a direct `HttpRoutes` call
  * — standing in for a guest app that the router probes over HTTP.
  *
  * Shutdown here is deliberately NOT graceful. `AppBootstrap.sendJson` speaks HttpURLConnection,
  * whose keep-alive cache parks the TCP socket for 5-10s after `disconnect()`, and Ember's default
  * graceful shutdown waits that socket out — turning every stub server into a ~10s sleep AFTER its
  * assertions already finished (~56s across the JVM suite before this moved here). A test server
  * owes nobody a drain: `f` always completes before the Resource is released, so cutting the wait
  * can only remove dead time, never truncate work under test.
  */
object StubServer:

  /** Serve `app` on a loopback ephemeral port and hand its host/port to `f`. */
  def withApp[A](app: HttpApp[IO])(f: (String, Int) => IO[A]): IO[A] =
    EmberServerBuilder
      .default[IO]
      .withHost(ipv4"127.0.0.1")
      .withPort(port"0")
      .withHttpApp(app)
      .withShutdownTimeout(Duration.Zero)
      .build
      .use(server => f("127.0.0.1", server.baseUri.authority.flatMap(_.port).get))

  /** A stub answering EVERY request with `status` — a guest app that either carries the endpoint
    * under test (204), predates it (404), or is simply broken (500).
    */
  def withStatus[A](status: Status)(f: (String, Int) => IO[A]): IO[A] =
    withApp(HttpApp[IO](_ => IO.pure(Response[IO](status))))(f)
