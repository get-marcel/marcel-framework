package marcel.test

import cats.effect.IO
import marcel.server.{HttpSecurityEnv, MarcelServer}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.implicits.*

/** Covers `MarcelServer.secureApp` — the outermost HTTP layers every app response passes through:
  * security headers on every response, CORS off by default (the sanctioned architecture has no
  * cross-origin requests; the Studio iframe and its fetches share App Supervision proxy origin),
  * env-driven overrides for the CSP and the allow-all CORS escape hatch (parsed by
  * `HttpSecurityEnv`, threaded in by `AppRunner`).
  */
class SecurityHeadersSpec extends CatsEffectSuite:

  private val inner: HttpRoutes[IO] = HttpRoutes.of[IO] { case GET -> Root / "ping" =>
    Ok("pong")
  }

  private def get(app: HttpApp[IO], withOrigin: Boolean = false): IO[Response[IO]] =
    val base = Request[IO](Method.GET, uri"/ping")
    val req =
      if withOrigin then base.putHeaders("Origin" -> "http://evil.example") else base
    app.run(req)

  private def header(res: Response[IO], name: String): Option[String] =
    res.headers.get(org.typelevel.ci.CIString(name)).map(_.head.value)

  test("every response carries CSP, nosniff and referrer policy"):
    get(MarcelServer.secureApp(inner, HttpSecurityEnv.parse(Map.empty))).map { res =>
      val csp = header(res, "Content-Security-Policy")
      assert(csp.isDefined, "expected a Content-Security-Policy header")
      assert(csp.get.contains("script-src 'self'"), s"CSP should pin scripts to self: $csp")
      assert(csp.get.contains("frame-ancestors 'self' http://localhost:8081"))
      assertEquals(header(res, "X-Content-Type-Options"), Some("nosniff"))
      assertEquals(header(res, "Referrer-Policy"), Some("no-referrer"))
    }

  test("CORS is off by default: no Access-Control-Allow-Origin even with an Origin header"):
    get(MarcelServer.secureApp(inner, HttpSecurityEnv.parse(Map.empty)), withOrigin = true).map {
      res =>
        assertEquals(header(res, "Access-Control-Allow-Origin"), None)
    }

  test("MARCEL_CORS_ALLOW_ALL=true restores allow-all CORS"):
    val app =
      MarcelServer.secureApp(inner, HttpSecurityEnv.parse(Map("MARCEL_CORS_ALLOW_ALL" -> "true")))
    get(app, withOrigin = true).map { res =>
      assertEquals(header(res, "Access-Control-Allow-Origin"), Some("*"))
    }

  test("MARCEL_CSP_FRAME_ANCESTORS overrides only the frame-ancestors directive"):
    val app = MarcelServer.secureApp(
      inner,
      HttpSecurityEnv.parse(Map("MARCEL_CSP_FRAME_ANCESTORS" -> "'self' https://studio.example"))
    )
    get(app).map { res =>
      val csp = header(res, "Content-Security-Policy").getOrElse("")
      assert(csp.contains("frame-ancestors 'self' https://studio.example"), csp)
      assert(csp.contains("script-src 'self'"), csp)
    }

  test("MARCEL_CSP replaces the whole policy"):
    val app = MarcelServer.secureApp(
      inner,
      HttpSecurityEnv.parse(Map("MARCEL_CSP" -> "default-src 'none'"))
    )
    get(app).map { res =>
      assertEquals(header(res, "Content-Security-Policy"), Some("default-src 'none'"))
    }
