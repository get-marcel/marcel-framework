package marcel.test

import cats.data.Kleisli
import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import com.comcast.ip4s.*
import fs2.Stream
import marcel.boot.{Secret, Secrets}
import marcel.server.HttpRequestLogging
import marcel.webhooks.{WebhookRequest, WebhookVerifier}
import munit.CatsEffectSuite
import org.http4s.{Header, Headers, HttpApp, HttpRoutes, Method, Request, Response, Status, Uri}
import org.http4s.dsl.io.*
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.Server
import org.http4s.websocket.WebSocketFrame
import org.typelevel.ci.CIString

import java.io.{BufferedReader, InputStreamReader, PrintWriter}
import java.net.Socket
import java.nio.charset.StandardCharsets
import java.util.UUID
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec
import scala.concurrent.duration.*

class HttpRequestLoggingSpec extends CatsEffectSuite:
  private val IncomingId = "7a1f0c52-3a0e-4d8b-9a55-0c9f1a2b3c4d"
  private val ExternalRequestIdHeader = CIString("X-Request-Id")
  private val AppRouterServer = HttpRequestLogging.ServerName.named("app-router").get
  private val AppRouterCredentialsServer =
    HttpRequestLogging.ServerName.named("app-router-credentials").get
  private val AppControllerServer = HttpRequestLogging.ServerName.named("app-controller").get
  private final case class RawResponse(
      statusLine: String,
      headers: List[String],
      body: String,
      isClosed: Boolean
  )

  test("server identities accept bounded names owned by consumers"):
    assertEquals(
      HttpRequestLogging.ServerName.named("app-router").map(_.value),
      Some("app-router")
    )
    assertEquals(HttpRequestLogging.ServerName.named("AppRouter"), None)
    assertEquals(HttpRequestLogging.ServerName.named("a" * 33), None)

  private def headerValue(response: Response[IO]): Option[String] =
    response.headers.get(HttpRequestLogging.MarcelRequestIdHeader).map(_.head.value)

  private def withoutDuration(line: String): (String, String) =
    val parts = line.split(" duration_ms=", 2)
    (parts.head, parts.lift(1).getOrElse(""))

  test("a request and response share a canonical incoming id and omit the query"):
    for
      seenId <- Ref.of[IO, Option[String]](None)
      lines <- Ref.of[IO, List[String]](Nil)
      inner: HttpApp[IO] = Kleisli { (request: Request[IO]) =>
        seenId.set(
          request.headers.get(HttpRequestLogging.MarcelRequestIdHeader).map(_.head.value)
        ) *>
          IO.pure(Response[IO](Status.Accepted))
      }
      app = HttpRequestLogging(HttpRequestLogging.ServerName.App, line => lines.update(_ :+ line))(
        inner
      )
      response <- app.run(
        Request[IO](Method.POST, Uri.unsafeFromString("/__marcel/commands/save?token=secret"))
          .putHeaders(
            Header.Raw(HttpRequestLogging.MarcelRequestIdHeader, IncomingId.toUpperCase)
          )
      )
      propagatedId <- seenId.get
      logged <- lines.get
      (responsePrefix, duration) = withoutDuration(logged(1))
    yield
      assertEquals(propagatedId, Some(IncomingId))
      assertEquals(headerValue(response), Some(IncomingId))
      assertEquals(
        logged.head,
        s"in-request server=app request_id=$IncomingId method=POST path=/__marcel/commands/save"
      )
      assertEquals(
        responsePrefix,
        s"in-response server=app request_id=$IncomingId method=POST path=/__marcel/commands/save status=202"
      )
      assert(duration.forall(_.isDigit) && duration.nonEmpty)

  test("missing, malformed, shortened, and duplicate request ids are replaced"):
    val invalidRequests = List(
      Request[IO](Method.GET, Uri.unsafeFromString("/missing")),
      Request[IO](Method.GET, Uri.unsafeFromString("/malformed"))
        .putHeaders(Header.Raw(HttpRequestLogging.MarcelRequestIdHeader, "not-a-uuid")),
      Request[IO](Method.GET, Uri.unsafeFromString("/shortened"))
        .putHeaders(Header.Raw(HttpRequestLogging.MarcelRequestIdHeader, "1-1-1-1-1")),
      Request[IO](Method.GET, Uri.unsafeFromString("/duplicate")).withHeaders(
        Headers(
          Header.Raw(HttpRequestLogging.MarcelRequestIdHeader, IncomingId),
          Header.Raw(
            HttpRequestLogging.MarcelRequestIdHeader,
            "70a2c9ea-a250-4771-a30a-bc09d88e9c31"
          )
        )
      )
    )
    Ref.of[IO, List[String]](Nil).flatMap { lines =>
      val app = HttpRequestLogging(
        AppControllerServer,
        line => lines.update(_ :+ line)
      )(Kleisli(_ => IO.pure(Response[IO](Status.Ok))))
      invalidRequests.traverse(app.run).flatMap { responses =>
        val ids = responses.flatMap(headerValue)
        lines.get.map { logged =>
          assertEquals(ids.size, invalidRequests.size)
          assertEquals(ids.distinct.size, invalidRequests.size)
          assert(ids.forall(id => UUID.fromString(id).toString == id))
          assert(!ids.contains(IncomingId))
          assertEquals(logged.count(_.startsWith("in-request ")), invalidRequests.size)
          assertEquals(logged.count(_.startsWith("in-response ")), invalidRequests.size)
        }
      }
    }

  test("external request IDs and business response IDs stay unchanged"):
    val externalRequestIds = List("req-abc", IncomingId.toUpperCase)
    for
      seenExternalIds <- Ref.of[IO, List[String]](Nil)
      inner: HttpApp[IO] = Kleisli { (request: Request[IO]) =>
        val receivedExternalIds = request.headers.headers
          .filter(_.name == ExternalRequestIdHeader)
          .map(_.value)
        seenExternalIds.set(receivedExternalIds) *>
          IO.pure(
            Response[IO](Status.Ok)
              .putHeaders(Header.Raw(ExternalRequestIdHeader, "business-response-id"))
          )
      }
      app = HttpRequestLogging(HttpRequestLogging.ServerName.App, _ => IO.unit)(inner)
      response <- app.run(
        Request[IO](Method.POST, Uri.unsafeFromString("/webhooks/mercado-pago")).withHeaders(
          Headers(externalRequestIds.map(Header.Raw(ExternalRequestIdHeader, _)))
        )
      )
      receivedExternalIds <- seenExternalIds.get
    yield
      assertEquals(receivedExternalIds, externalRequestIds)
      assertEquals(
        response.headers.get(ExternalRequestIdHeader).map(_.head.value),
        Some("business-response-id")
      )
      assert(headerValue(response).exists(id => UUID.fromString(id).toString == id))

  test("Mercado Pago verification sees the original external request ID"):
    val secret = Secret("HTTP_LOGGING_MP_SECRET", "HTTP logging verifier fixture")
    val signingKey = "mp-request-id-secret"
    val timestampSeconds = System.currentTimeMillis() / 1000
    val manifest = s"id:12345;request-id:req-abc;ts:$timestampSeconds;"
    val signature = hmacHex(signingKey, manifest)
    val previousSecrets = Secrets.keys.flatMap(key => Secrets.get(key).map(key -> _)).toMap
    IO(Secrets.init(Map(secret.name -> signingKey))).bracket { _ =>
      val inner: HttpApp[IO] = Kleisli { (request: Request[IO]) =>
        request.body.compile.to(Array).map { requestBody =>
          val webhookRequest = WebhookRequest.of(
            requestBody,
            request.headers.headers.map(header => header.name.toString -> header.value),
            request.uri.query.params
          )
          val status =
            if WebhookVerifier.mercadoPago(secret).check(webhookRequest).isRight then
              Status.NoContent
            else Status.Unauthorized
          Response[IO](status)
        }
      }
      val app = HttpRequestLogging(HttpRequestLogging.ServerName.App, _ => IO.unit)(inner)
      val request = Request[IO](
        Method.POST,
        Uri.unsafeFromString("/webhooks/mercado-pago?data.id=12345")
      ).withBodyStream(Stream.emits("{\"action\":\"payment.updated\"}".getBytes).covary[IO])
        .putHeaders(
          Header.Raw(ExternalRequestIdHeader, "req-abc"),
          Header.Raw(CIString("X-Signature"), s"ts=$timestampSeconds,v1=$signature")
        )
      app.run(request).map(response => assertEquals(response.status, Status.NoContent))
    }(_ => IO(Secrets.init(previousSecrets)))

  test("404 and rejected responses are logged with their produced statuses"):
    val routes = HttpRoutes.of[IO] { case GET -> Root / "rejected" => Forbidden() }.orNotFound
    for
      lines <- Ref.of[IO, List[String]](Nil)
      app = HttpRequestLogging(
        AppRouterCredentialsServer,
        line => lines.update(_ :+ line)
      )(routes)
      rejected <- app.run(Request[IO](Method.GET, Uri.unsafeFromString("/rejected")))
      missing <- app.run(Request[IO](Method.GET, Uri.unsafeFromString("/missing")))
      logged <- lines.get
    yield
      assertEquals(rejected.status, Status.Forbidden)
      assertEquals(missing.status, Status.NotFound)
      assert(logged.exists(_.contains("path=/rejected status=403 duration_ms=")))
      assert(logged.exists(_.contains("path=/missing status=404 duration_ms=")))

  test("errors and cancellations log typed outcomes without a status"):
    for
      lines <- Ref.of[IO, List[String]](Nil)
      entered <- Deferred[IO, Unit]
      errorApp = HttpRequestLogging(
        AppRouterServer,
        line => lines.update(_ :+ line)
      )(Kleisli(_ => IO.raiseError[Response[IO]](new RuntimeException("secret failure"))))
      canceledApp = HttpRequestLogging(
        AppRouterServer,
        line => lines.update(_ :+ line)
      )(Kleisli(_ => entered.complete(()).void *> IO.never[Response[IO]]))
      errorResult <- errorApp.run(Request[IO](Method.GET, Uri.unsafeFromString("/error"))).attempt
      fiber <- canceledApp.run(Request[IO](Method.GET, Uri.unsafeFromString("/slow"))).start
      _ <- entered.get
      _ <- fiber.cancel
      _ <- fiber.join
      logged <- lines.get
      errorLine = logged.find(_.contains("path=/error outcome=error")).getOrElse("")
      abortedLine = logged.find(_.contains("path=/slow outcome=aborted")).getOrElse("")
    yield
      assert(errorResult.isLeft)
      assert(errorLine.nonEmpty)
      assert(abortedLine.nonEmpty)
      assert(!errorLine.contains("status="))
      assert(!abortedLine.contains("status="))
      assert(!logged.exists(_.contains("secret failure")))

  test("cancellation during the response sink emits one terminal record"):
    for
      lines <- Ref.of[IO, List[String]](Nil)
      responseLogEntered <- Deferred[IO, Unit]
      releaseResponseLog <- Deferred[IO, Unit]
      log = (line: String) =>
        if line.startsWith("in-response ") then
          responseLogEntered.complete(()).void *> releaseResponseLog.get *> lines.update(_ :+ line)
        else lines.update(_ :+ line)
      app = HttpRequestLogging(HttpRequestLogging.ServerName.App, log)(
        Kleisli(_ => IO.pure(Response[IO](Status.Ok)))
      )
      requestFiber <- app.run(Request[IO](Method.GET, Uri.unsafeFromString("/cancel-log"))).start
      _ <- responseLogEntered.get
      cancelFiber <- requestFiber.cancel.start
      _ <- releaseResponseLog.complete(())
      _ <- cancelFiber.join
      _ <- requestFiber.join
      logged <- lines.get
      terminalLogs = logged.filter(_.startsWith("in-response "))
    yield
      assertEquals(terminalLogs.size, 1)
      assert(terminalLogs.head.contains("path=/cancel-log status=200 duration_ms="))
      assert(!terminalLogs.head.contains("outcome=aborted"))

  test("streaming response headers are logged before the body closes"):
    for
      lines <- Ref.of[IO, List[String]](Nil)
      body = Stream.emit[IO, Byte](1) ++ Stream.never[IO]
      inner = Kleisli((_: Request[IO]) => IO.pure(Response[IO](Status.Ok).withBodyStream(body)))
      app = HttpRequestLogging(
        AppControllerServer,
        line => lines.update(_ :+ line)
      )(inner)
      response <- app
        .run(Request[IO](Method.GET, Uri.unsafeFromString("/events")))
        .timeout(1.second)
      logged <- lines.get
    yield
      assertEquals(response.status, Status.Ok)
      assert(logged.exists(_.contains("path=/events status=200 duration_ms=")))

  test("WebSocket classifier matches Ember's success and failure statuses"):
    val base = Request[IO](Method.GET, Uri.unsafeFromString("/ws"))
      .putHeaders(
        Header.Raw(org.typelevel.ci.CIString("Connection"), "Upgrade"),
        Header.Raw(org.typelevel.ci.CIString("Upgrade"), "websocket"),
        Header.Raw(org.typelevel.ci.CIString("Sec-WebSocket-Key"), "dGhlIHNhbXBsZQ==")
      )
    val valid = base.putHeaders(
      Header.Raw(org.typelevel.ci.CIString("Sec-WebSocket-Version"), "13")
    )
    val unsupported = base.putHeaders(
      Header.Raw(org.typelevel.ci.CIString("Sec-WebSocket-Version"), "12")
    )
    assertEquals(HttpRequestLogging.webSocketStatus(valid), Status.SwitchingProtocols)
    assertEquals(HttpRequestLogging.webSocketStatus(base), Status.BadRequest)
    assertEquals(HttpRequestLogging.webSocketStatus(unsupported), Status.UpgradeRequired)
    assertEquals(
      HttpRequestLogging.webSocketStatus(Request[IO](Method.GET, Uri.unsafeFromString("/ws"))),
      Status.UpgradeRequired
    )

  test("real Ember WebSocket handshakes log wire statuses and return the request id"):
    Ref.of[IO, List[String]](Nil).flatMap { lines =>
      val requests = List(
        websocketRequest("13", includeVersion = true, includeKey = true),
        websocketRequest("13", includeVersion = false, includeKey = true),
        websocketRequest("12", includeVersion = true, includeKey = true),
        websocketRequest("13", includeVersion = true, includeKey = false),
        ordinaryRequest
      )
      for
        baseline <- liveWebSocketServer(lines, isLoggingEnabled = false)
          .use(server => requests.traverse(rawRequest(server.address.getPort, _)))
        observed <- liveWebSocketServer(lines, isLoggingEnabled = true)
          .use(server => requests.traverse(rawRequest(server.address.getPort, _)))
        logged <- lines.get
      yield
        val upgraded = observed.head
        val missingVersion = observed(1)
        val unsupported = observed(2)
        val missingKey = observed(3)
        val ordinary = observed(4)
        assert(upgraded.statusLine.contains(" 101 "), upgraded.toString)
        assert(upgraded.headers.exists(_.equalsIgnoreCase(s"X-Marcel-Request-Id: $IncomingId")))
        assert(missingVersion.statusLine.contains(" 400 "), missingVersion.toString)
        assertEquals(missingVersion.body, "Sec-WebSocket-Version header not present.")
        assert(unsupported.statusLine.contains(" 426 "), unsupported.toString)
        assertEquals(unsupported.body, "This server only supports WebSocket version 13.")
        assert(missingKey.statusLine.contains(" 400 "), missingKey.toString)
        assertEquals(missingKey.body, "Sec-WebSocket-Key header not present.")
        assert(ordinary.statusLine.contains(" 426 "), ordinary.toString)
        assertEquals(ordinary.body, "Upgrade required for WebSocket communication.")
        baseline.tail.zip(observed.tail).foreach { case (before, after) =>
          assertEquals(after.statusLine, before.statusLine)
          assertEquals(after.headers, before.headers)
          assertEquals(after.body, before.body)
          assertEquals(after.isClosed, before.isClosed)
          assert(after.isClosed)
        }
        assert(logged.exists(_.contains("path=/ws status=101 duration_ms=")))
        assert(logged.exists(_.contains("path=/ws status=400 duration_ms=")))
        assert(logged.exists(_.contains("path=/ws status=426 duration_ms=")))
    }

  test("logging failures do not change the response"):
    val brokenLog = (_: String) => throw new RuntimeException("sink failed")
    val app = HttpRequestLogging(HttpRequestLogging.ServerName.App, brokenLog)(
      Kleisli(_ => IO.pure(Response[IO](Status.NoContent)))
    )
    app.run(Request[IO](Method.GET, Uri.unsafeFromString("/health"))).map { response =>
      assertEquals(response.status, Status.NoContent)
      assert(headerValue(response).exists(id => UUID.fromString(id).toString == id))
    }

  test("paths are bounded ASCII fields without whitespace"):
    val longPath = "/" + ("a" * 600)
    for
      lines <- Ref.of[IO, List[String]](Nil)
      app = HttpRequestLogging(HttpRequestLogging.ServerName.App, line => lines.update(_ :+ line))(
        Kleisli(_ => IO.pure(Response[IO](Status.Ok)))
      )
      _ <- app.run(Request[IO](Method.GET, Uri.unsafeFromString(longPath + "?password=hunter2")))
      _ <- app.run(
        Request[IO](Method.GET, Uri.unsafeFromString("/safe%0Apath?password=hunter2"))
      )
      logged <- lines.get
      path = logged.head.split(" path=", 2).lift(1).getOrElse("")
      escapedPath = logged(2).split(" path=", 2).lift(1).getOrElse("")
    yield
      assertEquals(path.length, 512)
      assertEquals(path, "/" + ("a" * 511))
      assert(path.forall(character => character >= '!' && character <= '~'))
      assertEquals(escapedPath, "/safe%0Apath")

  test("methods are bounded to 32 characters"):
    val longMethod = Method.fromString("A" * 64).toOption.get
    for
      lines <- Ref.of[IO, List[String]](Nil)
      app = HttpRequestLogging(HttpRequestLogging.ServerName.App, line => lines.update(_ :+ line))(
        Kleisli(_ => IO.pure(Response[IO](Status.Ok)))
      )
      _ <- app.run(Request[IO](longMethod, Uri.unsafeFromString("/bounded-method")))
      logged <- lines.get
    yield assert(logged.forall(_.contains(s"method=${"A" * 32} path=")))

  private def liveWebSocketServer(
      lines: Ref[IO, List[String]],
      isLoggingEnabled: Boolean
  ): cats.effect.Resource[IO, Server] =
    EmberServerBuilder
      .default[IO]
      .withHost(ipv4"127.0.0.1")
      .withPort(port"0")
      .withHttpWebSocketApp { builder =>
        val routes = HttpRoutes.of[IO] { case request @ GET -> Root / "ws" =>
          val build = (selectedBuilder: org.http4s.server.websocket.WebSocketBuilder2[IO]) =>
            selectedBuilder.build(
              send = Stream.never[IO],
              receive = (_: Stream[IO, WebSocketFrame]).drain
            )
          if isLoggingEnabled then HttpRequestLogging.webSocketResponse(request, builder)(build)
          else build(builder)
        }
        if isLoggingEnabled then
          HttpRequestLogging(HttpRequestLogging.ServerName.App, line => lines.update(_ :+ line))(
            routes.orNotFound
          )
        else routes.orNotFound
      }
      .build

  private def websocketRequest(
      version: String,
      includeVersion: Boolean,
      includeKey: Boolean
  ): String =
    val versionHeader = if includeVersion then s"Sec-WebSocket-Version: $version\r\n" else ""
    val keyHeader = if includeKey then "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n" else ""
    s"GET /ws HTTP/1.1\r\n" +
      s"Host: 127.0.0.1\r\n" +
      s"Connection: Upgrade\r\n" +
      s"Upgrade: websocket\r\n" +
      versionHeader +
      keyHeader +
      s"X-Marcel-Request-Id: $IncomingId\r\n" +
      s"X-Request-Id: opaque-provider-id\r\n\r\n"

  private def ordinaryRequest: String =
    s"GET /ws HTTP/1.1\r\nHost: 127.0.0.1\r\n" +
      s"X-Marcel-Request-Id: $IncomingId\r\n" +
      s"X-Request-Id: opaque-provider-id\r\n\r\n"

  private def rawRequest(port: Int, request: String): IO[RawResponse] =
    IO.blocking {
      val socket = new Socket("127.0.0.1", port)
      try
        socket.setSoTimeout(3000)
        val writer = new PrintWriter(socket.getOutputStream)
        writer.print(request)
        writer.flush()
        val reader = new BufferedReader(new InputStreamReader(socket.getInputStream))
        val responseLines =
          Iterator
            .continually(reader.readLine())
            .takeWhile(line => line != null && line.nonEmpty)
            .toList
        val contentLength = responseLines.tail
          .find(_.toLowerCase.startsWith("content-length:"))
          .map(_.dropWhile(_ != ':').drop(1).trim.toInt)
          .getOrElse(0)
        val body = List.fill(contentLength)(reader.read()).takeWhile(_ >= 0).map(_.toChar).mkString
        val isClosed =
          if responseLines.head.contains(" 101 ") then false else reader.read() == -1
        RawResponse(responseLines.head, responseLines.tail, body, isClosed)
      finally socket.close()
    }

  private def hmacHex(key: String, value: String): String =
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(key.getBytes(StandardCharsets.UTF_8), "HmacSHA256"))
    mac.doFinal(value.getBytes(StandardCharsets.UTF_8)).map(byte => f"${byte & 0xff}%02x").mkString
