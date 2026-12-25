package marcel.server

import cats.data.Kleisli
import cats.effect.{IO, Outcome, Ref, SyncIO}
import cats.syntax.all.*
import org.http4s.headers.{Connection, Upgrade, `Sec-WebSocket-Key`, `Sec-WebSocket-Version`}
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.{Header, Headers, HttpApp, Protocol, Request, Response, Status}
import org.typelevel.ci.{CIString, CIStringSyntax}
import org.typelevel.vault.Key

import java.util.UUID
import java.util.Locale
import scala.concurrent.duration.FiniteDuration
import scala.util.Try

object HttpRequestLogging:
  val MarcelRequestIdHeader: CIString = CIString("X-Marcel-Request-Id")

  final case class ServerName private (value: String)

  object ServerName:
    val App: ServerName = ServerName("app")

    def named(value: String): Option[ServerName] =
      Option.when(value.matches("[a-z][a-z0-9-]{0,31}"))(ServerName(value))

  private enum TerminalOutcome(val value: String):
    case Aborted extends TerminalOutcome("aborted")
    case Error extends TerminalOutcome("error")

  private enum WebSocketHandshake:
    case Accepted
    case Rejected(status: Status)

  private final case class RequestId(value: String)
  private final case class RequestFields(
      serverName: ServerName,
      requestId: RequestId,
      method: String,
      path: String
  ):
    def formatted: String =
      s"server=${serverName.value} request_id=${requestId.value} method=$method path=$path"

  private val WebSocketResponseKey: Key[Unit] = Key.newKey[SyncIO, Unit].unsafeRunSync()
  private val WebSocketProtocol = Protocol(ci"websocket", None)
  private val WebSocketVersion = 13L

  def apply(serverName: ServerName, log: String => IO[Unit])(app: HttpApp[IO]): HttpApp[IO] =
    Kleisli { request =>
      val requestId = requestIdOf(request)
      val method = request.method.name.take(32)
      val path = sanitizedPath(request)
      val requestFields = RequestFields(serverName, requestId, method, path)
      val requestWithId = request.putHeaders(marcelRequestIdHeader(requestId))

      (IO.monotonic, Ref.of[IO, Boolean](false)).tupled.flatMap { (startedAt, hasTerminalLog) =>
        val handle =
          safeLog(log, requestLine(requestFields)).uncancelable *>
            app.run(requestWithId).flatMap { response =>
              IO.monotonic.flatMap { completedAt =>
                safeLogOnce(
                  hasTerminalLog,
                  log,
                  responseLine(
                    requestFields,
                    responseStatus(requestWithId, response),
                    completedAt - startedAt
                  )
                ).uncancelable.as(response.putHeaders(marcelRequestIdHeader(requestId)))
              }
            }

        handle.guaranteeCase {
          case Outcome.Succeeded(_) => IO.unit
          case Outcome.Errored(_) =>
            terminalLog(
              hasTerminalLog,
              log,
              requestFields,
              TerminalOutcome.Error,
              startedAt
            )
          case Outcome.Canceled() =>
            terminalLog(
              hasTerminalLog,
              log,
              requestFields,
              TerminalOutcome.Aborted,
              startedAt
            )
        }
      }
    }

  def webSocketResponse(
      request: Request[IO],
      builder: WebSocketBuilder2[IO]
  )(
      build: WebSocketBuilder2[IO] => IO[Response[IO]]
  ): IO[Response[IO]] =
    val requestId = requestIdOf(request)
    build(builder.withHeaders(Headers(marcelRequestIdHeader(requestId))))
      .map(_.withAttribute(WebSocketResponseKey, ()))

  private[marcel] def webSocketStatus(request: Request[IO]): Status =
    webSocketHandshake(request) match
      case WebSocketHandshake.Accepted => Status.SwitchingProtocols
      case WebSocketHandshake.Rejected(status) => status

  private def webSocketHandshake(request: Request[IO]): WebSocketHandshake =
    // Keep this classification aligned with Ember's clientHandshake.
    val hasConnectionUpgrade = request.headers.get[Connection].exists(_.hasUpgrade)
    val hasWebSocketUpgrade = request.headers
      .get[Upgrade]
      .exists(_.values.contains_(WebSocketProtocol))
    val version = request.headers.get[`Sec-WebSocket-Version`].map(_.version)
    val hasKey = request.headers.get[`Sec-WebSocket-Key`].isDefined

    if !hasConnectionUpgrade || !hasWebSocketUpgrade then
      WebSocketHandshake.Rejected(Status.UpgradeRequired)
    else
      version match
        case Some(WebSocketVersion) if hasKey => WebSocketHandshake.Accepted
        case Some(WebSocketVersion) =>
          WebSocketHandshake.Rejected(Status.BadRequest)
        case Some(_) =>
          WebSocketHandshake.Rejected(Status.UpgradeRequired)
        case None =>
          WebSocketHandshake.Rejected(Status.BadRequest)

  private def requestIdOf(request: Request[IO]): RequestId =
    request.headers
      .get(MarcelRequestIdHeader)
      .flatMap(headers =>
        if headers.tail.isEmpty then canonicalRequestId(headers.head.value) else None
      )
      .getOrElse(RequestId(UUID.randomUUID().toString))

  private def canonicalRequestId(value: String): Option[RequestId] =
    val normalized = value.toLowerCase(Locale.ROOT)
    Try(UUID.fromString(value)).toOption
      .filter(_.toString == normalized)
      .map(uuid => RequestId(uuid.toString))

  private def sanitizedPath(request: Request[IO]): String =
    request.uri.path.renderString
      .map(character => if character >= '!' && character <= '~' then character else '_')
      .take(512)

  private def marcelRequestIdHeader(requestId: RequestId): Header.Raw =
    Header.Raw(MarcelRequestIdHeader, requestId.value)

  private def requestLine(requestFields: RequestFields): String =
    s"in-request ${requestFields.formatted}"

  private def responseLine(
      requestFields: RequestFields,
      status: Status,
      duration: FiniteDuration
  ): String =
    s"in-response ${requestFields.formatted} " +
      s"status=${status.code} duration_ms=${duration.toMillis.max(0L)}"

  private def responseStatus(request: Request[IO], response: Response[IO]): Status =
    if response.attributes.lookup(WebSocketResponseKey).isDefined then webSocketStatus(request)
    else response.status

  private def terminalLog(
      hasTerminalLog: Ref[IO, Boolean],
      log: String => IO[Unit],
      requestFields: RequestFields,
      outcome: TerminalOutcome,
      startedAt: FiniteDuration
  ): IO[Unit] =
    IO.monotonic.flatMap { completedAt =>
      safeLogOnce(
        hasTerminalLog,
        log,
        s"in-response ${requestFields.formatted} outcome=${outcome.value} " +
          s"duration_ms=${(completedAt - startedAt).toMillis.max(0L)}"
      )
    }

  private def safeLog(log: String => IO[Unit], line: String): IO[Unit] =
    IO.defer(log(line)).handleError(_ => ())

  private def safeLogOnce(
      hasTerminalLog: Ref[IO, Boolean],
      log: String => IO[Unit],
      line: String
  ): IO[Unit] =
    hasTerminalLog.modify(hasLogged => (true, hasLogged)).flatMap { hasLogged =>
      if hasLogged then IO.unit else safeLog(log, line)
    }
