package marcel.server

import cats.data.Kleisli
import cats.effect.{IO, Outcome, Ref, SyncIO}
import cats.syntax.all.*
import marcel.core.Exp
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.{Header, Headers, HttpApp, Request, Response, Status}
import org.typelevel.ci.CIString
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

  def apply(serverName: ServerName, log: String => IO[Unit])(app: HttpApp[IO]): HttpApp[IO] =
    val slow = full(serverName, log)(app)
    Kleisli(request =>
      if Exp.on(Exp.Log) then quick(serverName, log, app, request) else slow.run(request)
    )

  private def full(serverName: ServerName, log: String => IO[Unit])(
      app: HttpApp[IO]
  ): HttpApp[IO] =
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

  private def quick(
      serverName: ServerName,
      log: String => IO[Unit],
      app: HttpApp[IO],
      request: Request[IO]
  ): IO[Response[IO]] = IO.defer {
    val requestId = requestIdOf(request)
    val path = request.uri.path.renderString
    val fields =
      s"server=${serverName.value} request_id=${requestId.value} " +
        s"method=${request.method.name.take(32)} path=${visible(path)}"
    val idHeader = marcelRequestIdHeader(requestId) :: Nil
    val startedAt = System.nanoTime()
    def millis = ((System.nanoTime() - startedAt) / 1000000).max(0L)
    val withId = request.withHeaders(FastHttp.put(request.headers, idHeader))
    safeLog(log, s"in-request $fields").uncancelable *>
      app
        .run(withId)
        .onCancel(
          safeLog(log, s"in-response $fields outcome=aborted duration_ms=$millis")
        )
        .redeemWith(
          error =>
            safeLog(log, s"in-response $fields outcome=error duration_ms=$millis") *>
              IO.raiseError(error),
          response =>
            safeLog(
              log,
              s"in-response $fields status=${responseStatus(withId, response).code} " +
                s"duration_ms=$millis"
            ).uncancelable.as(
              response.withHeaders(FastHttp.put(response.headers, idHeader))
            )
        )
  }

  private def visible(path: String): String =
    if path.length <= 512 && path.forall(c => c >= '!' && c <= '~') then path
    else path.map(c => if c >= '!' && c <= '~' then c else '_').take(512)

  // The id only tells log lines apart, so it need not be hard to guess.
  private[server] def randomId: UUID =
    val random = java.util.concurrent.ThreadLocalRandom.current
    UUID(
      (random.nextLong() & 0xffffffffffff0fffL) | 0x4000L,
      (random.nextLong() & 0x3fffffffffffffffL) | 0x8000000000000000L
    )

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
    WebSocketHandshake.accept(request).fold(_.status, _ => Status.SwitchingProtocols)

  private def requestIdOf(request: Request[IO]): RequestId =
    request.headers
      .get(MarcelRequestIdHeader)
      .flatMap(headers =>
        if headers.tail.isEmpty then canonicalRequestId(headers.head.value) else None
      )
      .getOrElse(
        RequestId((if Exp.on(Exp.Log) then randomId else UUID.randomUUID()).toString)
      )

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
