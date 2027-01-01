package marcel.server

import cats.effect.IO
import cats.syntax.all.*
import fs2.{Chunk, Stream}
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

/** Runs the app on the requests of one connection, one after the other. */
private[server] final class HttpExchanges(
    connection: HttpConnection,
    app: HttpApp[IO],
    webSockets: WebSocketBuilder2[IO]
):
  import HttpExchanges.*

  /** Ends with the connection closed. A failure here means that the client is gone. */
  val run: IO[Unit] =
    connection.nextRequest.flatMap(serve).guarantee(connection.close).voidError

  private def serve(received: Option[Received]): IO[Unit] = received match
    case Some(Received.Request(head, body)) =>
      requestOf(head, body).fold(
        _ => connection.write(bodiless(Status.BadRequest)),
        request => exchange(request, isBodyStreamed = body.isEmpty).flatMap(serve)
      )
    case Some(Received.Malformed(cause)) => connection.write(bodiless(refusalOf(cause)))
    case _ => IO.unit

  /** Answers `request`, and waits for the next one if the connection stays open. */
  private def exchange(request: Request[IO], isBodyStreamed: Boolean): IO[Option[Received]] =
    app.run(request).handleError(_ => Response[IO](Status.InternalServerError)).flatMap {
      response =>
        AppWebSocket.of(webSockets, response) match
          case Some(webSocket) =>
            WebSocketHandshake.accept(request) match
              case Left(refusal) =>
                val refused = Response[IO](refusal.status).withEntity(refusal.message)
                answer(request, refused.putHeaders("Connection" -> "close"), isBodyStreamed)
              case Right(accepted) =>
                val head = bodiless(Status.SwitchingProtocols, webSocket.headers ++ accepted)
                val session = WebSocketSession.run(connection, webSocket)
                (connection.upgrade(head) *> session).as(None)
          case None => answer(request, response, isBodyStreamed)
    }

  private def answer(
      request: Request[IO],
      response: Response[IO],
      isBodyStreamed: Boolean
  ): IO[Option[Received]] =
    val canChunk = request.httpVersion != HttpVersion.`HTTP/1.0`
    val framing = Framing.of(request, response, canChunk)
    val isKept = !connection.isStopping && framing != Framing.UntilClose && isKeepAlive(request)
    val headers = headersOf(response.headers, isKept)
    val next = IO.defer {
      if headers.containsValue("Connection", "close", true) then IO.none
      else if !isBodyStreamed then connection.nextRequest
      else connection.hasUnreadBody.ifM(IO.none, connection.nextRequest)
    }
    // A client of HTTP/1.0 would take the marks between chunks for content.
    if !canChunk then headers.remove("Transfer-Encoding"): Unit
    framing match
      case Framing.NoBody => connection.write(full(response.status, headers, Chunk.empty)) *> next
      case Framing.Sized(length) if length <= HttpConnection.MaxWholeBytes =>
        response.body.compile.to(Chunk).flatMap { body =>
          headers.set("Content-Length", body.size): Unit
          val message = full(response.status, headers, body)
          if isBodyStreamed || headers.containsValue("Connection", "close", true) then
            connection.write(message) *> next
          else connection.answerThenNextRequest(message)
        }
      case Framing.Sized(length) =>
        headers.set("Content-Length", length): Unit
        val parts = response.body.chunkMin(HttpConnection.MaxWholeBytes).unchunks
        stream(response.status, headers, parts).flatMap { sent =>
          // The client would take what follows for the rest of this body.
          if sent == length then next else IO.none
        }
      case Framing.Chunked =>
        headers.set("Transfer-Encoding", "chunked").remove("Content-Length"): Unit
        stream(response.status, headers, response.body) *> next
      case Framing.UntilClose => stream(response.status, headers, response.body).as(None)

  /** Returns how many bytes it sent. */
  private def stream(status: Status, headers: HttpHeaders, body: EntityBody[IO]): IO[Long] =
    val head = DefaultHttpResponse(NettyVersion.HTTP_1_1, statusOf(status), headers)
    connection.write(head) *>
      body
        .chunkLimit(HttpConnection.MaxWholeBytes)
        .evalMap(part => connection.write(DefaultHttpContent(bufferOf(part))).as(part.size.toLong))
        .compile
        .foldMonoid <*
      connection.write(LastHttpContent.EMPTY_LAST_CONTENT)

  private def requestOf(
      head: HttpRequest,
      body: Option[Array[Byte]]
  ): ParseResult[Request[IO]] =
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
        body match
          case Some(bytes) if bytes.isEmpty => EmptyBody
          case Some(bytes) => Stream.chunk(Chunk.array(bytes))
          case None => streamedBody
        ,
        Vault.empty.insert(
          Request.Keys.ConnectionInfo,
          Request.Connection(connection.local, connection.remote, secure = false)
        )
      )
    }

  private val streamedBody: EntityBody[IO] =
    Stream.repeatEval(connection.nextBodyPart).unNoneTerminate.map(Chunk.array(_)).unchunks

private[server] object HttpExchanges:
  /** How the client learns where a response ends (RFC 9112, section 6.3). */
  private enum Framing derives CanEqual:
    case NoBody
    case Sized(length: Long)
    case Chunked
    case UntilClose

  private object Framing:
    def of(request: Request[IO], response: Response[IO], canChunk: Boolean): Framing =
      if request.method == Method.HEAD || !response.status.isEntityAllowed then NoBody
      else if response.isChunked && canChunk then Chunked
      else
        response.headers.get[`Content-Length`] match
          case Some(header) => Sized(header.length)
          case None if response.body eq EmptyBody => Sized(0)
          case None => if canChunk then Chunked else UntilClose

  private def isKeepAlive(request: Request[IO]): Boolean =
    val connection = request.headers.get[Connection]
    if request.httpVersion == HttpVersion.`HTTP/1.0` then
      connection.exists(_.values.contains_(ci"keep-alive"))
    else !connection.exists(_.hasClose)

  private def refusalOf(malformed: Throwable): Status = malformed match
    case _: TooLongHttpHeaderException => Status.RequestHeaderFieldsTooLarge
    case _: TooLongHttpLineException => Status.UriTooLong
    case _ => Status.BadRequest

  /** A response without a body, after which the connection closes or changes its protocol. */
  private def bodiless(status: Status, headers: Headers = Headers.empty): FullHttpResponse =
    val sent = headersOf(headers, isKept = false)
    if status != Status.SwitchingProtocols then sent.set("Content-Length", 0): Unit
    full(status, sent, Chunk.empty)

  private def full(status: Status, headers: HttpHeaders, body: Chunk[Byte]): FullHttpResponse =
    DefaultFullHttpResponse(
      NettyVersion.HTTP_1_1,
      statusOf(status),
      bufferOf(body),
      headers,
      EmptyHttpHeaders.INSTANCE
    )

  /** The app's headers win over the ones that the server adds. */
  private def headersOf(headers: Headers, isKept: Boolean): HttpHeaders =
    // Each value is made safe below, so Netty need not check it again.
    val sent = DefaultHttpHeadersFactory.headersFactory.withValidation(false).newHeaders()
    headers.foreach { header =>
      if header.isNameValid then sent.add(header.name.toString, singleLine(header.value)): Unit
    }
    if !sent.contains("Date") then sent.add("Date", DateFormatter.format(Date())): Unit
    if !sent.contains("Connection") then
      sent.add("Connection", if isKept then "keep-alive" else "close"): Unit
    sent

  // A line break in a value would let it add headers of its own.
  private def singleLine(value: String): String =
    value.replace('\r', ' ').replace('\n', ' ').replace('\u0000', ' ')

  private def statusOf(status: Status): HttpResponseStatus =
    HttpResponseStatus.valueOf(status.code, status.reason)

  private def bufferOf(bytes: Chunk[Byte]): ByteBuf =
    val slice = bytes.toArraySlice
    Unpooled.wrappedBuffer(slice.values, slice.offset, slice.length)
