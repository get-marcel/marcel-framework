package marcel.test

import cats.effect.IO
import cats.syntax.foldable.*
import io.circe.Json
import marcel.server.*
import marcel.auth.AuthMiddleware
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.dsl.io.*
import org.http4s.implicits.*
import org.typelevel.ci.CIString
import sttp.tapir.{endpoint as tapirEndpoint, extractFromRequest, plainBody, stringToPath}
import sttp.tapir.model.ServerRequest
import sttp.tapir.server.http4s.Http4sServerInterpreter

class OriginGuardSpec extends CatsEffectSuite:

  private val appOrigin = WebOrigin.parse("https://victim.getmarcel.app").get
  private val siblingOrigin = "https://evil.getmarcel.app"

  // RequestOrigin — reading the decision's inputs off a request

  private def request(
      method: Method = Method.POST,
      headers: Seq[(String, String)] = Nil
  ): Request[IO] =
    headers.foldLeft(Request[IO](method, uri"/__marcel/commands/do_thing")) {
      case (req, (name, value)) =>
        req.putHeaders(Header.Raw(CIString(name), value))
    }

  test("target origin comes from the forwarded host and proto"):
    assertEquals(
      RequestOrigin.targetOrigin(
        request(
          headers = Seq(
            "Host" -> "127.0.0.1:9001",
            "X-Forwarded-Host" -> "victim.getmarcel.app",
            "X-Forwarded-Proto" -> "https"
          )
        )
      ),
      Some(appOrigin)
    )

  test("target origin falls back to Host for a direct single-app run"):
    assertEquals(
      RequestOrigin.targetOrigin(request(headers = Seq("Host" -> "localhost:9001"))),
      WebOrigin.parse("http://localhost:9001")
    )

  test("a forwarded list keeps the FIRST entry — the host the browser addressed"):
    assertEquals(
      RequestOrigin.targetOrigin(
        request(
          headers = Seq(
            "X-Forwarded-Host" -> "victim.getmarcel.app, inner.local",
            "X-Forwarded-Proto" -> "https, http"
          )
        )
      ),
      Some(appOrigin)
    )

  test("isSecure follows X-Forwarded-Proto, since the in-process hop is plain http"):
    assert(RequestOrigin.isSecure(request(headers = Seq("X-Forwarded-Proto" -> "https"))))
    assert(!RequestOrigin.isSecure(request(headers = Seq("Host" -> "localhost:9001"))))

  test("isSecure reads a Tapir request as it reads the http4s request"):
    val secureProbe = Http4sServerInterpreter[IO]().toRoutes(
      tapirEndpoint.get
        .in("probe")
        .in(extractFromRequest((request: ServerRequest) => RequestOrigin.isSecure(request)))
        .out(plainBody[Boolean])
        .serverLogicSuccess[IO](IO.pure)
    )
    val httpUri = uri"/probe"
    val httpsUri = uri"https://app.test/probe"
    val isSecureByRequest: List[((Uri, Option[String]), Boolean)] = List(
      (httpUri, None) -> false,
      (httpUri, Some("https")) -> true,
      (httpUri, Some("HTTPS")) -> true,
      (httpUri, Some(" https , http")) -> true,
      (httpUri, Some("http, https")) -> false,
      (httpUri, Some("  ")) -> false,
      (httpsUri, None) -> true,
      (httpsUri, Some("  ")) -> true,
      (httpsUri, Some("ftp")) -> true,
      (httpsUri, Some("http")) -> false
    )
    isSecureByRequest.traverse_[IO, Unit] { case ((requestUri, forwardedProto), isSecure) =>
      val http4sRequest = forwardedProto.foldLeft(Request[IO](Method.GET, requestUri))(
        (req, proto) => req.putHeaders(Header.Raw(CIString("X-Forwarded-Proto"), proto))
      )
      val label = s"$requestUri with X-Forwarded-Proto $forwardedProto"
      assertEquals(RequestOrigin.isSecure(http4sRequest), isSecure, label)
      secureProbe
        .orNotFound(http4sRequest)
        .flatMap(_.bodyText.compile.string)
        .map(probed => assertEquals(probed.toBoolean, isSecure, label))
    }

  test("state-changing = non-safe method OR a WebSocket upgrade"):
    assert(RequestOrigin.isStateChanging(request(Method.POST)))
    assert(RequestOrigin.isStateChanging(request(Method.DELETE)))
    assert(!RequestOrigin.isStateChanging(request(Method.GET)))
    assert(!RequestOrigin.isStateChanging(request(Method.HEAD)))
    assert(RequestOrigin.isStateChanging(request(Method.GET, Seq("Upgrade" -> "WebSocket"))))

  test("credential: bearer wins over cookie, cookie over nothing"):
    val withCookie = request().addCookie(AuthMiddleware.SessionCookieName, "jwt")
    assertEquals(RequestOrigin.credential(request()), RequestCredential.Anonymous)
    assertEquals(RequestOrigin.credential(withCookie), RequestCredential.SessionCookie)
    assertEquals(
      RequestOrigin.credential(
        withCookie.putHeaders(Header.Raw(CIString("Authorization"), "Bearer abc"))
      ),
      RequestCredential.BearerToken
    )

  test("check assembles the whole decision input from one request"):
    val req = request(
      Method.POST,
      Seq(
        "Host" -> "127.0.0.1:9001",
        "X-Forwarded-Host" -> "victim.getmarcel.app",
        "X-Forwarded-Proto" -> "https",
        "Origin" -> siblingOrigin,
        "Referer" -> "https://evil.getmarcel.app/attack.html"
      )
    ).addCookie(AuthMiddleware.SessionCookieName, "jwt")
    assertEquals(
      RequestOrigin.check(req),
      OriginCheck(
        isStateChanging = true,
        credential = RequestCredential.SessionCookie,
        origin = Some(siblingOrigin),
        referer = Some("https://evil.getmarcel.app/attack.html"),
        target = Some(appOrigin)
      )
    )

  test("check reports absent headers as absent, not as empty strings"):
    val req = request(Method.GET, Seq("Host" -> "localhost:9001"))
    val assembled = RequestOrigin.check(req)
    assertEquals(assembled.origin, None)
    assertEquals(assembled.referer, None)
    assertEquals(assembled.credential, RequestCredential.Anonymous)
    assertEquals(assembled.isStateChanging, false)

  test("check ignores a blank header value — a present-but-empty Origin is no Origin"):
    val req = request(Method.POST, Seq("Host" -> "localhost:9001", "Origin" -> "   "))
    assertEquals(RequestOrigin.check(req).origin, None)

  // OriginGuard — the middleware

  private val inner: HttpRoutes[IO] = HttpRoutes.of[IO] { case _ =>
    Ok(Json.obj("reached" -> Json.fromBoolean(true)))
  }

  private def guarded(allowed: Set[WebOrigin]): HttpApp[IO] =
    OriginGuard(allowed, Some("spec-app"))(inner).orNotFound

  private def guardedRun(
      method: Method = Method.POST,
      origin: Option[String],
      withCookie: Boolean = true,
      extraHeaders: Seq[(String, String)] = Nil,
      allowed: Set[WebOrigin] = Set.empty
  ): IO[Response[IO]] =
    val base = request(
      method,
      Seq("X-Forwarded-Host" -> "victim.getmarcel.app", "X-Forwarded-Proto" -> "https")
        ++ origin.map("Origin" -> _)
        ++ extraHeaders
    )
    val req = if withCookie then base.addCookie(AuthMiddleware.SessionCookieName, "jwt") else base
    guarded(allowed).run(req)

  test("a cookie POST from a sibling app is refused with a typed 403, never reaching the route"):
    for
      response <- guardedRun(origin = Some(siblingOrigin))
      body <- response.as[Json]
    yield
      assertEquals(response.status, Status.Forbidden)
      assertEquals(body.hcursor.get[String]("error"), Right(OriginGuard.CrossOriginCode))
      assertEquals(body.hcursor.get[Boolean]("reached").toOption, None)

  test("a cookie POST from the app's own origin reaches the route"):
    for
      response <- guardedRun(origin = Some("https://victim.getmarcel.app"))
      body <- response.as[Json]
    yield
      assertEquals(response.status, Status.Ok)
      assertEquals(body.hcursor.get[Boolean]("reached"), Right(true))

  test("a cookie POST with no Origin and no Referer is refused as ORIGIN_REQUIRED"):
    for
      response <- guardedRun(origin = None)
      body <- response.as[Json]
    yield
      assertEquals(response.status, Status.Forbidden)
      assertEquals(body.hcursor.get[String]("error"), Right(OriginGuard.MissingOriginCode))

  test("a bearer POST with no Origin is untouched (non-browser API client)"):
    guardedRun(
      origin = None,
      withCookie = false,
      extraHeaders = Seq("Authorization" -> "Bearer abc")
    ).map(response => assertEquals(response.status, Status.Ok))

  test("an anonymous POST with no Origin is untouched (inbound provider webhook)"):
    guardedRun(origin = None, withCookie = false).map(response =>
      assertEquals(response.status, Status.Ok)
    )

  test("a cookie GET from a sibling app still passes — reads are the same-origin policy's job"):
    guardedRun(method = Method.GET, origin = Some(siblingOrigin)).map(response =>
      assertEquals(response.status, Status.Ok)
    )

  test("the WebSocket upgrade is guarded: a sibling origin cannot hijack the socket"):
    for
      response <- guardedRun(
        method = Method.GET,
        origin = Some(siblingOrigin),
        extraHeaders = Seq("Upgrade" -> "websocket", "Connection" -> "Upgrade")
      )
      body <- response.as[Json]
    yield
      assertEquals(response.status, Status.Forbidden)
      assertEquals(body.hcursor.get[String]("error"), Right(OriginGuard.CrossOriginCode))

  test("the WebSocket upgrade from the app's own origin proceeds"):
    guardedRun(
      method = Method.GET,
      origin = Some("https://victim.getmarcel.app"),
      extraHeaders = Seq("Upgrade" -> "websocket", "Connection" -> "Upgrade")
    ).map(response => assertEquals(response.status, Status.Ok))

  test("MARCEL_ALLOWED_ORIGINS widens the set the guard accepts"):
    val allowed = HttpSecurityEnv
      .parse(Map("MARCEL_ALLOWED_ORIGINS" -> "https://console.example"))
      .allowedOrigins
    guardedRun(origin = Some("https://console.example"), allowed = allowed).map(response =>
      assertEquals(response.status, Status.Ok)
    )

  test("the allowed-origin set is empty unless MARCEL_ALLOWED_ORIGINS says otherwise"):
    val empty = HttpSecurityEnv.parse(Map.empty)
    assertEquals(empty.allowedOrigins, Set.empty[WebOrigin])
    assertEquals(empty.rejectedAllowedOriginEntries, Nil)

  test("a typo in MARCEL_ALLOWED_ORIGINS is dropped from the policy and kept for the boot warning"):
    val parsed =
      HttpSecurityEnv.parse(
        Map("MARCEL_ALLOWED_ORIGINS" -> "https://ok.example, htps://typo.example")
      )
    assertEquals(parsed.allowedOrigins, Set(WebOrigin.parse("https://ok.example").get))
    assertEquals(parsed.rejectedAllowedOriginEntries, List("htps://typo.example"))
