package marcel.test

import java.time.Instant

import cats.effect.{IO, Ref}
import marcel.auth.{AuthConfig, AuthMiddleware, JwtCodec, Session}
import marcel.appaccess.{AppMembership, MembershipStatus, RemovedFrom}
import marcel.testkit.{TestDb, row}
import marcel.core.{EntityInstance, EntityName, RawDb, RefTo}
import marcel.entity.User
import marcel.policy.PermissionScopes
import marcel.read.TypedDb
import marcel.values.Email
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.implicits.*

import scala.concurrent.duration.*

/** Covers the http4s middleware that resolves the actor from `Authorization: Bearer <jwt>` or the
  * `marcel-jwt` httpOnly cookie (the browser transport for both HTTP and WS). There is no `?token=`
  * query transport. The middleware never rejects on its own — gating is each route's job — so these
  * tests assert the attribute is set/unset correctly under each input.
  *
  * The "downstream route" is a tiny probe that responds 200 with the resolved actor's ref string
  * (or "anon" when missing), so the test can read the body to know what the middleware did.
  */
class AuthMiddlewareSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 10.seconds

  private val secret: Array[Byte] =
    val b = new Array[Byte](64)
    new java.security.SecureRandom().nextBytes(b)
    b

  private val cfg: AuthConfig = AuthConfig(secret = secret)

  private val userId: RefTo[User] = RefTo[User]("019e2188-aaaa-7000-8000-000000000099")

  /** Probe route: returns the actor (or "anon") so tests can read what the middleware injected. */
  private val probe: HttpRoutes[IO] =
    import org.http4s.dsl.io.*
    HttpRoutes.of[IO] { case req @ GET -> Root / "whoami" =>
      val who = AuthMiddleware.session(req).actor.map(_.value).getOrElse("anon")
      Ok(who)
    }

  private val headerUserId = RefTo[User]("019e2188-aaaa-7000-8000-from-header")
  private val cookieUserId = RefTo[User]("019e2188-aaaa-7000-8000-from-cookie")
  private val removedUserId = RefTo[User]("019e2188-aaaa-7000-8000-removed0001")

  private def userRow(id: RefTo[User]): User =
    User(
      id,
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      Email.unsafe(s"${id.value.takeRight(8)}@x.com"),
      true,
      PermissionScopes.empty
    )

  private def membershipOf(id: RefTo[User], status: MembershipStatus): AppMembership =
    AppMembership(
      RefTo(s"membership-${id.value}"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      None,
      status,
      Some(id)
    )

  private val state: RawDb =
    val members = List(userId, headerUserId, cookieUserId)
    TestDb
      .of[EmptyTuple](
        (members.flatMap(id =>
          List(row(userRow(id)), row(membershipOf(id, MembershipStatus.Active)))
        ) ++ List(
          row(userRow(removedUserId)),
          row(membershipOf(removedUserId, MembershipStatus.Removed(RemovedFrom.Active)))
        ))*
      )
      .rawDb

  private val app: HttpApp[IO] =
    AuthMiddleware(cfg, IO.pure(TypedDb.detached[Any](state)))(probe).orNotFound

  test("no Authorization header → actor remains None (probe returns 'anon')"):
    for
      resp <- app.run(Request[IO](Method.GET, uri"/whoami"))
      body <- resp.as[String]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, "anon")

  test("valid Bearer token → actor populated with the token's userId"):
    val token =
      JwtCodec.sign(secret, userId, Instant.now(), 1.hour)
    val req = Request[IO](Method.GET, uri"/whoami")
      .withHeaders(Headers("Authorization" -> s"Bearer $token"))
    for
      resp <- app.run(req)
      body <- resp.as[String]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, userId.value)

  test("malformed Bearer token → actor remains None (middleware swallows the error)"):
    val req = Request[IO](Method.GET, uri"/whoami")
      .withHeaders(Headers("Authorization" -> "Bearer not-a-jwt"))
    for
      resp <- app.run(req)
      body <- resp.as[String]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, "anon")

  test("Bearer token signed with a different secret → actor remains None (BadSignature swallowed)"):
    val otherSecret = new Array[Byte](64)
    new java.security.SecureRandom().nextBytes(otherSecret)
    val token =
      JwtCodec.sign(otherSecret, userId, Instant.now(), 1.hour)
    val req = Request[IO](Method.GET, uri"/whoami")
      .withHeaders(Headers("Authorization" -> s"Bearer $token"))
    for
      resp <- app.run(req)
      body <- resp.as[String]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, "anon")

  test("valid token of a User whose membership is Removed → actor remains None"):
    val token =
      JwtCodec.sign(secret, removedUserId, Instant.now(), 1.hour)
    val req = Request[IO](Method.GET, uri"/whoami")
      .withHeaders(Headers("Authorization" -> s"Bearer $token"))
    for
      resp <- app.run(req)
      body <- resp.as[String]
    yield assertEquals(body, "anon")

  test("valid token of a User with no row at all → actor remains None"):
    val ghost = RefTo[User]("019e2188-aaaa-7000-8000-ghost0000001")
    val token =
      JwtCodec.sign(secret, ghost, Instant.now(), 1.hour)
    val req = Request[IO](Method.GET, uri"/whoami")
      .withHeaders(Headers("Authorization" -> s"Bearer $token"))
    app.run(req).flatMap(_.as[String]).map(body => assertEquals(body, "anon"))

  private def sessionOf(subject: Option[RefTo[User]], current: RawDb = state): IO[Session] =
    val request = subject.fold(Request[IO](Method.GET, uri"/session"))(id =>
      val token =
        JwtCodec.sign(secret, id, Instant.now(), 1.hour)
      Request[IO](Method.GET, uri"/session").withHeaders(
        Headers("Authorization" -> s"Bearer $token")
      )
    )
    Ref.of[IO, Session](Session.Anonymous).flatMap { seen =>
      val recording = HttpRoutes.of[IO] { case req =>
        seen.set(AuthMiddleware.session(req)).as(Response[IO]())
      }
      AuthMiddleware(cfg, IO.pure(TypedDb.detached[Any](current)))(recording).orNotFound
        .run(request) *> seen.get
    }

  test("a request reads no user unless its route asks who sent it"):
    val unreadable = TypedDb.detached[Any](new scala.collection.immutable.AbstractMap:
      def get(entity: EntityName) = fail(s"read ${entity.value}")
      def iterator = fail("read every entity")
      def updated[V >: Map[marcel.core.Ref, EntityInstance]](entity: EntityName, rows: V) =
        fail("write")
      def removed(entity: EntityName) = fail("write"))
    val request = Request[IO](Method.GET, uri"/file")
      .addCookie(
        AuthMiddleware.SessionCookieName,
        JwtCodec.sign(secret, userId, Instant.now(), 1.hour)
      )
    val silent = HttpRoutes.of[IO] { case _ => IO.pure(Response[IO]()) }
    AuthMiddleware(cfg, IO.pure(unreadable))(silent).orNotFound
      .run(request)
      .map(response => assertEquals(response.status, Status.Ok))

  test("a request without a token has an Anonymous session"):
    sessionOf(None).map(assertEquals(_, Session.Anonymous))

  test("a request whose token belongs to an Active member has an Admitted session"):
    sessionOf(Some(userId)).map(assertEquals(_, Session.Admitted(userId)))

  test("sessions preserve membership after an email change and do not admit the email's new owner"):
    val renamed = userRow(userId).copy(email = Email.unsafe("changed@x.com"))
    val successor = userRow(headerUserId).copy(email = userRow(userId).email)
    val current = TestDb
      .of[EmptyTuple](
        row(renamed),
        row(successor),
        row(membershipOf(userId, MembershipStatus.Active))
      )
      .rawDb
    for
      original <- sessionOf(Some(userId), current)
      other <- sessionOf(Some(successor.id), current)
    yield
      assertEquals(original, Session.Admitted(userId))
      assertEquals(other, Session.Unadmitted(successor.id))

  test("a removed User's token keeps its subject as an Unadmitted session"):
    sessionOf(Some(removedUserId)).map(assertEquals(_, Session.Unadmitted(removedUserId)))

  test("a token whose User row is missing is an Unadmitted session"):
    val ghost = RefTo[User]("019e2188-aaaa-7000-8000-ghost0000002")
    sessionOf(Some(ghost)).map(assertEquals(_, Session.Unadmitted(ghost)))

  test("only an Admitted session exposes an actor, and every verified one a subject"):
    assertEquals(Session.Anonymous.actor, None)
    assertEquals(Session.Anonymous.subject, None)
    assertEquals(Session.Unadmitted(userId).actor, None)
    assertEquals(Session.Unadmitted(userId).subject, Some(userId))
    assertEquals(Session.Admitted(userId).actor, Some(userId))
    assertEquals(Session.Admitted(userId).subject, Some(userId))

  test("a request that bypassed the middleware has an Anonymous session"):
    assertEquals(AuthMiddleware.session(Request[IO](Method.GET, uri"/x")), Session.Anonymous)

  test("the supervisor's internal-admin subject needs no User or membership"):
    val internal = RefTo[User](AuthMiddleware.InternalAdminSubject)
    val token =
      JwtCodec.sign(secret, internal, Instant.now(), 1.hour)
    val req = Request[IO](Method.GET, uri"/whoami")
      .withHeaders(Headers("Authorization" -> s"Bearer $token"))
    app.run(req).flatMap(_.as[String]).map(body => assertEquals(body, internal.value))

  test("expired Bearer token → actor remains None"):
    val expired =
      JwtCodec.sign(
        secret,
        userId,
        Instant.ofEpochMilli(System.currentTimeMillis() - 1.hour.toMillis),
        1.minute
      )
    val req = Request[IO](Method.GET, uri"/whoami")
      .withHeaders(Headers("Authorization" -> s"Bearer $expired"))
    for
      resp <- app.run(req)
      body <- resp.as[String]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, "anon")

  test("marcel-jwt cookie → actor populated (browser transport, HTTP and WS upgrade alike)"):
    val token =
      JwtCodec.sign(secret, userId, Instant.now(), 1.hour)
    val req = Request[IO](Method.GET, uri"/whoami")
      .addCookie(AuthMiddleware.SessionCookieName, token)
    for
      resp <- app.run(req)
      body <- resp.as[String]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, userId.value)

  test("?token= query param is NOT honored → actor remains None (no query transport)"):
    // The query transport was removed: a token in the URL leaks into access/proxy logs + history.
    val token =
      JwtCodec.sign(secret, userId, Instant.now(), 1.hour)
    val uri = Uri.unsafeFromString(s"/whoami?token=$token")
    for
      resp <- app.run(Request[IO](Method.GET, uri))
      body <- resp.as[String]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, "anon")

  test("Bearer header takes precedence over the cookie when both set"):
    val now = System.currentTimeMillis()
    val headerToken = JwtCodec.sign(secret, headerUserId, Instant.ofEpochMilli(now), 1.hour)
    val cookieToken = JwtCodec.sign(secret, cookieUserId, Instant.ofEpochMilli(now), 1.hour)
    val req = Request[IO](Method.GET, uri"/whoami")
      .addCookie(AuthMiddleware.SessionCookieName, cookieToken)
      .withHeaders(Headers("Authorization" -> s"Bearer $headerToken"))
    for
      resp <- app.run(req)
      body <- resp.as[String]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, headerUserId.value)

  test("cookiePresent is false on a request carrying no cookie at all"):
    assertEquals(
      AuthMiddleware.cookiePresent(Request[IO](Method.POST, uri"/__marcel/auth/logout")),
      false
    )

  test("cookiePresent is false when only unrelated cookies ride along"):
    val req = Request[IO](Method.POST, uri"/__marcel/auth/logout")
      .addCookie("session", "abc")
      .addCookie("__Host-marcel-admin-refresh", "xyz")
    assertEquals(AuthMiddleware.cookiePresent(req), false)

  test("cookiePresent is true for a session cookie holding a garbage value"):
    // Presence, not validity: an expired or forged token still means there IS a session to clear.
    val req = Request[IO](Method.POST, uri"/__marcel/auth/logout")
      .addCookie(AuthMiddleware.SessionCookieName, "not-a-jwt")
    assertEquals(AuthMiddleware.cookiePresent(req), true)

  test("cookiePresent is true for an empty session cookie, unlike token extraction"):
    // `cookieToken` filters an empty value out (no token), but the cookie still exists in the
    // browser jar, so logout must still clear it.
    val req = Request[IO](Method.POST, uri"/__marcel/auth/logout")
      .addCookie(AuthMiddleware.SessionCookieName, "")
    assertEquals(AuthMiddleware.cookiePresent(req), true)

  test("cookiePresent matches the session cookie name case-sensitively"):
    val req =
      Request[IO](Method.POST, uri"/__marcel/auth/logout").addCookie("Marcel-JWT", "whatever")
    assertEquals(AuthMiddleware.cookiePresent(req), false)

  test("cookiePresent ignores a Bearer header — only the cookie counts"):
    val token =
      JwtCodec.sign(secret, userId, Instant.now(), 1.hour)
    val req = Request[IO](Method.POST, uri"/__marcel/auth/logout")
      .withHeaders(Headers("Authorization" -> s"Bearer $token"))
    assertEquals(AuthMiddleware.cookiePresent(req), false)

  // requireActor — the short-circuit routes use when a logged-in actor is
  // mandatory. It reads the attribute the middleware set; it never re-verifies.

  test("requireActor returns the actor the middleware attached"):
    val req =
      AuthMiddleware.withSession(Request[IO](Method.GET, uri"/me"), Session.Admitted(userId))
    assertEquals(AuthMiddleware.requireActor(req), Right(userId))

  test("requireActor rejects an unauthenticated request with 401 REQUIRES_LOGIN"):
    AuthMiddleware.requireActor(Request[IO](Method.GET, uri"/me")) match
      case Right(actor) => fail(s"expected a 401, got actor $actor")
      case Left(response) =>
        assertEquals(response.status, Status.Unauthorized)
        response.as[String].map(body => assertEquals(body, """{"error":"REQUIRES_LOGIN"}"""))

  test("requireActor ignores a Bearer header the middleware never resolved"):
    // The attribute is the ONLY source of truth — a route must not become reachable by attaching
    // a token to a request that bypassed the middleware.
    val token =
      JwtCodec.sign(secret, userId, Instant.now(), 1.hour)
    val req = Request[IO](Method.GET, uri"/me")
      .withHeaders(Headers("Authorization" -> s"Bearer $token"))
    assert(AuthMiddleware.requireActor(req).isLeft)

  test("requireActor returns the internal-admin actor when the supervisor token resolved to it"):
    val req = AuthMiddleware.withSession(
      Request[IO](Method.GET, uri"/__marcel/admin/jobs"),
      Session.Admitted(AuthMiddleware.InternalAdminActor)
    )
    assertEquals(AuthMiddleware.requireActor(req), Right(AuthMiddleware.InternalAdminActor))

  test("requireVerifiedSubject returns the verified subject even without an actor"):
    val req = AuthMiddleware.withSession(
      Request[IO](Method.GET, uri"/__marcel/auth/membership"),
      Session.Unadmitted(userId)
    )
    assertEquals(AuthMiddleware.requireVerifiedSubject(req), Right(userId))

  test("requireVerifiedSubject rejects a request the middleware verified no subject for"):
    val token =
      JwtCodec.sign(secret, userId, Instant.now(), 1.hour)
    val req = Request[IO](Method.GET, uri"/__marcel/auth/membership")
      .withHeaders(Headers("Authorization" -> s"Bearer $token"))
    assertEquals(
      AuthMiddleware.requireVerifiedSubject(req).left.map(_.status),
      Left(Status.Unauthorized)
    )
