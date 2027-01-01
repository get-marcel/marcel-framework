package marcel.server

import cats.effect.IO
import cats.syntax.all.*
import io.netty.handler.codec.http.websocketx.WebSocketServerHandshaker13.WEBSOCKET_13_ACCEPT_GUID
import org.http4s.headers.{Connection, Upgrade, `Sec-WebSocket-Key`, `Sec-WebSocket-Version`}
import org.http4s.{Headers, Protocol, Request, Status}
import org.typelevel.ci.CIStringSyntax

import java.nio.charset.StandardCharsets.ISO_8859_1
import java.security.MessageDigest
import java.util.Base64

/** Decides whether a request may open a WebSocket (RFC 6455, section 4.2). */
private[server] object WebSocketHandshake:
  enum Refusal(val status: Status, val message: String):
    case NotAnUpgrade
        extends Refusal(Status.UpgradeRequired, "Upgrade required for WebSocket communication.")
    case VersionMissing
        extends Refusal(Status.BadRequest, "Sec-WebSocket-Version header not present.")
    case VersionUnsupported
        extends Refusal(
          Status.UpgradeRequired,
          "This server only supports WebSocket version 13."
        )
    case KeyMissing extends Refusal(Status.BadRequest, "Sec-WebSocket-Key header not present.")

  private val WebSocketProtocol = Protocol(ci"websocket", None)
  private val SupportedVersion = 13L

  /** The headers that accept the handshake. */
  def accept(request: Request[IO]): Either[Refusal, Headers] =
    val headers = request.headers
    val isUpgrade = headers.get[Connection].exists(_.hasUpgrade) &&
      headers.get[Upgrade].exists(_.values.contains_(WebSocketProtocol))
    for
      _ <- Either.cond(isUpgrade, (), Refusal.NotAnUpgrade)
      version <- headers.get[`Sec-WebSocket-Version`].toRight(Refusal.VersionMissing)
      _ <- Either.cond(version.version == SupportedVersion, (), Refusal.VersionUnsupported)
      key <- headers.get[`Sec-WebSocket-Key`].map(_.hashString).toRight(Refusal.KeyMissing)
    yield Headers(
      "Connection" -> "Upgrade",
      "Upgrade" -> "websocket",
      "Sec-WebSocket-Accept" -> acceptFor(key)
    )

  private def acceptFor(key: String): String =
    val digest = MessageDigest
      .getInstance("SHA-1")
      .digest((key + WEBSOCKET_13_ACCEPT_GUID).getBytes(ISO_8859_1))
    Base64.getEncoder.encodeToString(digest)
