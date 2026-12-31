package marcel.server

import cats.effect.{IO, Resource}
import com.comcast.ip4s.{Host, Port}
import org.http4s.HttpApp
import org.http4s.server.Server
import org.http4s.server.websocket.WebSocketBuilder2

/** PROTOTYPE: an HTTP server other than Ember, loaded by the class name in `-Dperf.server`. */
trait ServerBackend:
  def serve(host: Host, port: Port, app: WebSocketBuilder2[IO] => HttpApp[IO]): Resource[IO, Server]

private[marcel] object ServerBackend:
  def fromProperty: Option[ServerBackend] = sys.props
    .get("perf.server")
    .map(name =>
      Class.forName(name).getDeclaredConstructor().newInstance().asInstanceOf[ServerBackend]
    )
