package marcel.server

import cats.effect.IO
import cats.syntax.all.*
import fs2.marcelbridge.StrictBody
import fs2.{Chunk, Pull}
import io.netty.buffer.{ByteBuf, Unpooled}
import io.netty.handler.codec.http.{
  DefaultFullHttpResponse,
  DefaultHttpContent,
  DefaultHttpHeadersFactory,
  DefaultHttpResponse,
  EmptyHttpHeaders,
  FullHttpResponse,
  HttpHeaders,
  HttpRequest,
  HttpResponseStatus,
  HttpVersion as NettyVersion,
  LastHttpContent,
  TooLongHttpHeaderException,
  TooLongHttpLineException
}
import io.netty.handler.codec.DateFormatter
import marcel.core.Exp
import marcel.runtime.MarcelLog
import org.http4s.headers.{Connection, `Content-Length`}
import org.http4s.marcelbridge.AppWebSocket
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.{
  EmptyBody,
  EntityBody,
  Header,
  Headers,
  HttpApp,
  HttpVersion,
  MessageFailure,
  Method,
  ParseResult,
  Request,
  Response,
  Status,
  Uri
}
import org.typelevel.ci.{CIString, CIStringSyntax}
import org.typelevel.vault.Vault

import java.util.Date
import scala.jdk.CollectionConverters.*
import scala.util.control.NoStackTrace

/** Runs the app on the requests of one connection, one after the other. */
private[server] final class HttpExchanges(
    connection: HttpConnection,
    app: HttpApp[IO],
    webSockets: WebSocketBuilder2[IO],
    direct: HttpExchanges.Direct
):
  import HttpExchanges.*

  /** Ends with the connection closed. */
  val run: IO[Unit] =
    connection.nextRequest.flatMap(serve).handleErrorWith(log).guarantee(connection.close)

  private def serve(received: Option[IncomingRequest]): IO[Unit] = received match
    case Some(IncomingRequest.WellFormed(head, body)) =>
      def viaHttp4s =
        requestOf(head, body).fold(_ => refuse(Status.BadRequest), exchange(_).flatMap(serve))
      if !Exp.on(Exp.Direct) || connection.isStopping then viaHttp4s
      else
        StrictBody.of(body).flatMap(direct.answer(head, _)) match
          case None => viaHttp4s
          case Some(answer) => answer.flatMap(connection.answerThenNextRequest).flatMap(serve)
    case Some(IncomingRequest.Malformed(cause)) => refuse(refusalOf(cause))
    case None => IO.unit

  private def refuse(status: Status): IO[Unit] =
    val headers = responseHeaders(Headers.empty, Framing.Sized(0), isKept = false)
    connection.write(wholeResponse(status, headers, Chunk.empty))

  /** Answers `request`, then waits for the next one if the connection stays. */
  private def exchange(request: Request[IO]): IO[Option[IncomingRequest]] =
    app.run(request).handleErrorWith(failed).flatMap { response =>
      AppWebSocket.of(webSockets, response) match
        case Some(webSocket) =>
          WebSocketHandshake.accept(request) match
            case Left(refusal) =>
              val refused = Response[IO](refusal.status).withEntity(refusal.message)
              answer(request, refused.putHeaders("Connection" -> "close"))
            case Right(accepted) =>
              val headers = nettyHeaders(webSocket.headers ++ accepted)
              val handshake = wholeResponse(Status.SwitchingProtocols, headers, Chunk.empty)
              (connection.upgrade(handshake) *> WebSocketSession.run(connection, webSocket))
                .as(None)
        case None => answer(request, response)
    }

  private def answer(request: Request[IO], response: Response[IO]): IO[Option[IncomingRequest]] =
    val framing = Framing.of(request, response)
    val isKept = !connection.isStopping && framing != Framing.UntilClose &&
      asksToKeep(request) && !response.headers.get[Connection].exists(_.hasClose)
    val headers = responseHeaders(response.headers, framing, isKept)
    val next = if isKept then connection.nextRequest else IO.none
    def answerWhole(body: Chunk[Byte]): IO[Option[IncomingRequest]] =
      val message = wholeResponse(response.status, headers, body)
      if isKept then connection.answerThenNextRequest(message)
      else connection.write(message).as(None)
    framing match
      case Framing.NoBody => answerWhole(Chunk.empty)
      case Framing.Sized(length) if length <= HttpConnection.MaxWholeBytes =>
        (if Exp.on(Exp.Body) then StrictBody.of(response.body).filter(_.size == length)
         else None).fold(ofLength(length, response.body).compile.to(Chunk).attempt.flatMap {
          case Right(body) => answerWhole(body)
          case Left(failure) => failed(failure).flatMap(answer(request, _))
        })(answerWhole)
      case Framing.Sized(length) =>
        val parts =
          ofLength(length, response.body).chunkMin(HttpConnection.MaxWholeBytes).unchunks
        stream(response.status, headers, parts) *> next
      case Framing.Chunked | Framing.UntilClose =>
        stream(response.status, headers, response.body) *> next

  private def stream(status: Status, headers: HttpHeaders, body: EntityBody[IO]): IO[Unit] =
    val head = DefaultHttpResponse(NettyVersion.HTTP_1_1, statusOf(status), headers)
    connection.write(head) *>
      body
        .chunkLimit(HttpConnection.MaxWholeBytes)
        .foreach(part => connection.write(DefaultHttpContent(bufferOf(part))))
        .compile
        .drain *>
      connection.write(LastHttpContent.EMPTY_LAST_CONTENT)

  private val connectionInfo = Vault.empty.insert(
    Request.Keys.ConnectionInfo,
    Request.Connection(connection.localAddress, connection.remoteAddress, secure = false)
  )

  private def requestOf(head: HttpRequest, body: EntityBody[IO]): ParseResult[Request[IO]] =
    if Exp.on(Exp.Convert) then
      val target = FastHttp.plainTarget(head.uri)
      (
        Method.fromString(head.method.name),
        if target != null then Right(target) else Uri.requestTarget(head.uri),
        HttpVersion.fromString(head.protocolVersion.text)
      ).mapN((method, uri, version) =>
        Request[IO](method, uri, version, FastHttp.headersOf(head), body, connectionInfo)
      )
    else
      (
        Method.fromString(head.method.name),
        Uri.requestTarget(head.uri),
        HttpVersion.fromString(head.protocolVersion.text)
      ).mapN { (method, uri, version) =>
        Request[IO](
          method,
          uri,
          version,
          Headers(
            head.headers
              .iteratorAsString()
              .asScala
              .map(header => Header.Raw(CIString(header.getKey), header.getValue))
              .toList
          ),
          body,
          Vault.empty.insert(
            Request.Keys.ConnectionInfo,
            Request.Connection(
              connection.localAddress,
              connection.remoteAddress,
              secure = false
            )
          )
        )
      }

private[server] object HttpExchanges:
  final class Direct(val answer: (HttpRequest, Chunk[Byte]) => Option[IO[FullHttpResponse]])

  /** How the client learns where a response ends (RFC 9112, section 6.3). */
  private enum Framing derives CanEqual:
    case NoBody
    case Sized(length: Long)
    case Chunked
    case UntilClose

  private object Framing:
    def of(request: Request[IO], response: Response[IO]): Framing =
      // A client of HTTP/1.0 would take the marks between chunks for content.
      val canChunk = request.httpVersion != HttpVersion.`HTTP/1.0`
      if request.method == Method.HEAD || !response.status.isEntityAllowed then NoBody
      else if response.isChunked && canChunk then Chunked
      else
        response.headers.get[`Content-Length`] match
          case Some(header) => Sized(header.length)
          case None if response.body eq EmptyBody => Sized(0)
          case None => if canChunk then Chunked else UntilClose

  private final class WrongContentLength(declared: Long)
      extends RuntimeException(s"a response body does not have the $declared bytes it declares")
      with NoStackTrace

  /** `body`, which fails where it turns out not to have `length` bytes. */
  private def ofLength(length: Long, body: EntityBody[IO]): EntityBody[IO] =
    def checked(rest: EntityBody[IO], missing: Long): Pull[IO, Byte, Unit] =
      rest.pull.uncons.flatMap {
        case Some((part, later)) if part.size <= missing =>
          Pull.output(part) >> checked(later, missing - part.size)
        case None if missing == 0 => Pull.done
        case _ => Pull.raiseError[IO](WrongContentLength(length))
      }
    checked(body, length).stream

  private def asksToKeep(request: Request[IO]): Boolean =
    val connection = request.headers.get[Connection]
    if request.httpVersion == HttpVersion.`HTTP/1.0` then
      connection.exists(_.values.contains_(ci"keep-alive"))
    else !connection.exists(_.hasClose)

  private def refusalOf(malformed: Throwable): Status = malformed match
    case _: TooLongHttpHeaderException => Status.RequestHeaderFieldsTooLarge
    case _: TooLongHttpLineException => Status.UriTooLong
    case _ => Status.BadRequest

  private def failed(failure: Throwable): IO[Response[IO]] =
    failure match
      case _: HttpConnection.MalformedBody =>
        IO.pure(Response[IO](Status.BadRequest).putHeaders("Connection" -> "close"))
      case _ => log(failure).as(Response[IO](Status.InternalServerError))

  private def log(failure: Throwable): IO[Unit] = failure match
    case _: (HttpConnection.ConnectionClosed | HttpConnection.MalformedBody) => IO.unit
    // What the client sent is at fault, and the message may repeat all of it.
    case _: MessageFailure => IO.unit
    case _ => MarcelLog.line(None, s"http: ${MarcelLog.describe(failure)}")

  private def wholeResponse(
      status: Status,
      headers: HttpHeaders,
      body: Chunk[Byte]
  ): FullHttpResponse =
    DefaultFullHttpResponse(
      NettyVersion.HTTP_1_1,
      statusOf(status),
      bufferOf(body),
      headers,
      EmptyHttpHeaders.INSTANCE
    )

  private def responseHeaders(headers: Headers, framing: Framing, isKept: Boolean): HttpHeaders =
    val converted = nettyHeaders(headers)
      .set("Connection", if isKept then "keep-alive" else "close")
      .remove("Transfer-Encoding")
    framing match
      case Framing.Sized(length) => converted.set("Content-Length", length)
      case Framing.Chunked => converted.set("Transfer-Encoding", "chunked").remove("Content-Length")
      // The app's `Content-Length` stays, as the answer to a HEAD needs it.
      case Framing.NoBody | Framing.UntilClose => converted

  private def nettyHeaders(headers: Headers): HttpHeaders =
    if Exp.on(Exp.Convert) then FastHttp.nettyHeaders(headers) else convertedHeaders(headers)

  private def convertedHeaders(headers: Headers): HttpHeaders =
    // Each value is made safe below, so Netty need not check it again.
    val converted = DefaultHttpHeadersFactory.headersFactory.withValidation(false).newHeaders()
    headers.foreach { header =>
      if header.isNameValid then converted.add(header.name.toString, singleLine(header.value)): Unit
    }
    if !converted.contains("Date") then converted.add("Date", DateFormatter.format(Date())): Unit
    converted

  // A line break in a value would let it add headers of its own.
  private def singleLine(value: String): String =
    value.replace('\r', ' ').replace('\n', ' ').replace('\u0000', ' ')

  private def statusOf(status: Status): HttpResponseStatus =
    HttpResponseStatus.valueOf(status.code, status.reason)

  private def bufferOf(bytes: Chunk[Byte]): ByteBuf =
    val slice = bytes.toArraySlice
    Unpooled.wrappedBuffer(slice.values, slice.offset, slice.length)
