package marcel.test

import marcel.server.*
import munit.FunSuite

class OriginPolicySpec extends FunSuite:

  private val appOrigin = WebOrigin.parse("https://victim.getmarcel.app").get
  private val siblingOrigin = "https://evil.getmarcel.app"

  private def cookieCheck(
      origin: Option[String] = None,
      referer: Option[String] = None,
      credential: RequestCredential = RequestCredential.SessionCookie,
      isStateChanging: Boolean = true,
      target: Option[WebOrigin] = Some(appOrigin)
  ): OriginCheck =
    OriginCheck(isStateChanging, credential, origin, referer, target)

  // WebOrigin

  test("WebOrigin normalizes the scheme's default port away"):
    assertEquals(WebOrigin.parse("https://app.example:443"), WebOrigin.parse("https://app.example"))
    assertEquals(WebOrigin.parse("http://app.example:80"), WebOrigin.parse("http://app.example"))

  test("WebOrigin keeps a non-default port, and a differing port is a different origin"):
    assertNotEquals(WebOrigin.parse("http://localhost:8081"), WebOrigin.parse("http://localhost"))
    assertNotEquals(
      WebOrigin.parse("http://localhost:8081"),
      WebOrigin.parse("http://localhost:8080")
    )

  test("WebOrigin host comparison is case-insensitive, scheme-sensitive"):
    assertEquals(WebOrigin.parse("https://APP.example"), WebOrigin.parse("https://app.example"))
    assertNotEquals(WebOrigin.parse("http://app.example"), WebOrigin.parse("https://app.example"))

  test("WebOrigin accepts only http and https — a browser Origin is never anything else"):
    assert(WebOrigin.parse("http://app.example").isDefined)
    assert(WebOrigin.parse("https://app.example").isDefined)
    // A scheme typo would otherwise sit in the allowlist looking configured while matching nothing.
    assertEquals(WebOrigin.parse("htps://app.example"), None)
    assertEquals(WebOrigin.parse("file:///etc/passwd"), None)
    assertEquals(WebOrigin.parse("ws://app.example"), None)

  test("WebOrigin rejects opaque and userinfo-bearing values"):
    // The literal `null` origin a sandboxed iframe sends must never match anything.
    assertEquals(WebOrigin.parse("null"), None)
    assertEquals(WebOrigin.parse(""), None)
    // `https://victim.example@evil.example` would otherwise read as the victim's own origin.
    assertEquals(WebOrigin.parse("https://victim.getmarcel.app@evil.getmarcel.app"), None)

  test("WebOrigin.render round-trips through parse"):
    assertEquals(
      WebOrigin.parse("http://127.0.0.1:8081").map(_.render),
      Some("http://127.0.0.1:8081")
    )
    assertEquals(
      WebOrigin.parse("https://app.example:443").map(_.render),
      Some("https://app.example")
    )

  test("WebOrigin.of rebuilds an origin from a proxy's scheme and authority"):
    assertEquals(
      WebOrigin.of("https", "victim.getmarcel.app"),
      WebOrigin.parse("https://victim.getmarcel.app")
    )
    assertEquals(WebOrigin.of("http", "localhost:8081"), WebOrigin.parse("http://localhost:8081"))
    // Padding on either half is proxy noise, not part of the host.
    assertEquals(WebOrigin.of(" https ", " app.example "), WebOrigin.parse("https://app.example"))

  test("WebOrigin.of reduces an authority carrying a path to the host, never a host with a slash"):
    assertEquals(WebOrigin.of("https", "evil.example/x"), WebOrigin.parse("https://evil.example"))

  test("WebOrigin.of rejects an authority it cannot make an origin of"):
    assertEquals(WebOrigin.of("https", ""), None)
    assertEquals(WebOrigin.of("gopher", "app.example"), None)

  test("an origin reads the same again, also after many others"):
    val texts = "https://app.example" :: "null" :: List.tabulate(1200)(n => s"https://a$n.example")
    val first = texts.map(WebOrigin.parse)
    assertEquals(first.map(_.map(_.render)), texts.map(text => Option.when(text != "null")(text)))
    assertEquals(texts.map(WebOrigin.parse), first)

  test("WebOrigin.parseList takes the well-formed entries and reports the rest"):
    val parsed = WebOrigin.parseList("https://a.example, not-an-origin ,http://localhost:8081, ")
    assertEquals(
      parsed.accepted,
      Set(WebOrigin.parse("https://a.example").get, WebOrigin.parse("http://localhost:8081").get)
    )
    // Reported, not silently swallowed: `MarcelServer.run` warns at boot, so a typo does not
    // present itself as an unexplained 403 later.
    assertEquals(parsed.rejected, List("not-an-origin"))

  // OriginPolicy — the pure decision

  test("a safe request is never blocked, whatever origin it claims"):
    assertEquals(
      OriginPolicy.decide(
        cookieCheck(origin = Some(siblingOrigin), isStateChanging = false),
        Set.empty
      ),
      OriginDecision.Allow
    )

  test("a bearer-authenticated state change bypasses the check"):
    assertEquals(
      OriginPolicy.decide(
        cookieCheck(origin = Some(siblingOrigin), credential = RequestCredential.BearerToken),
        Set.empty
      ),
      OriginDecision.Allow
    )

  test("an anonymous state change bypasses the check (webhooks, API clients, login)"):
    assertEquals(
      OriginPolicy.decide(
        cookieCheck(origin = None, credential = RequestCredential.Anonymous),
        Set.empty
      ),
      OriginDecision.Allow
    )

  test("a cookie state change from the app's own origin is allowed"):
    assertEquals(
      OriginPolicy.decide(cookieCheck(origin = Some("https://victim.getmarcel.app")), Set.empty),
      OriginDecision.Allow
    )

  test("a cookie state change from a SIBLING subdomain is blocked"):
    assertEquals(
      OriginPolicy.decide(cookieCheck(origin = Some(siblingOrigin)), Set.empty),
      OriginDecision.Deny(OriginDenial.CrossOrigin(siblingOrigin))
    )

  test("a cookie state change from an unrelated site is blocked"):
    assertEquals(
      OriginPolicy.decide(cookieCheck(origin = Some("https://attacker.example")), Set.empty),
      OriginDecision.Deny(OriginDenial.CrossOrigin("https://attacker.example"))
    )

  test("Origin: null is blocked"):
    assertEquals(
      OriginPolicy.decide(cookieCheck(origin = Some("null")), Set.empty),
      OriginDecision.Deny(OriginDenial.CrossOrigin("null"))
    )

  test("no Origin falls back to the Referer's origin"):
    assertEquals(
      OriginPolicy.decide(
        cookieCheck(referer = Some("https://victim.getmarcel.app/orders/17?x=1")),
        Set.empty
      ),
      OriginDecision.Allow
    )
    assertEquals(
      OriginPolicy.decide(
        cookieCheck(referer = Some("https://evil.getmarcel.app/attack.html")),
        Set.empty
      ),
      OriginDecision.Deny(OriginDenial.CrossOrigin("https://evil.getmarcel.app/attack.html"))
    )

  test("Origin is authoritative: a friendly Referer cannot rescue a foreign Origin"):
    assertEquals(
      OriginPolicy.decide(
        cookieCheck(
          origin = Some(siblingOrigin),
          referer = Some("https://victim.getmarcel.app/page")
        ),
        Set.empty
      ),
      OriginDecision.Deny(OriginDenial.CrossOrigin(siblingOrigin))
    )

  test("neither Origin nor Referer on a cookie state change is refused, not waved through"):
    assertEquals(
      OriginPolicy.decide(cookieCheck(), Set.empty),
      OriginDecision.Deny(OriginDenial.MissingOrigin)
    )

  test("an explicitly allowed origin passes even though it is not the app's own"):
    val extra = WebOrigin.parse("https://console.example").get
    assertEquals(
      OriginPolicy.decide(cookieCheck(origin = Some("https://console.example")), Set(extra)),
      OriginDecision.Allow
    )

  test("with no reconstructable target origin, only the configured allowlist can pass"):
    assertEquals(
      OriginPolicy.decide(
        cookieCheck(origin = Some("https://victim.getmarcel.app"), target = None),
        Set.empty
      ),
      OriginDecision.Deny(OriginDenial.CrossOrigin("https://victim.getmarcel.app"))
    )

  test("local dev: a preview iframe's loopback origin is the app's own origin"):
    val devTarget = WebOrigin.parse("http://127.0.0.1:8081")
    assertEquals(
      OriginPolicy.decide(
        cookieCheck(origin = Some("http://127.0.0.1:8081"), target = devTarget),
        Set.empty
      ),
      OriginDecision.Allow
    )
    // The loopback ALIAS is a different origin to the browser, and so it is here.
    assertEquals(
      OriginPolicy.decide(
        cookieCheck(origin = Some("http://localhost:8081"), target = devTarget),
        Set.empty
      ),
      OriginDecision.Deny(OriginDenial.CrossOrigin("http://localhost:8081"))
    )
