package marcel.auth

import cats.data.{Kleisli, OptionT}
import cats.effect.IO
import cats.syntax.all.*
import marcel.appaccess.AdmittedUsers
import marcel.contracts.{AdminAccessContract, RequiresLoginResponse}
import marcel.core.{Exp, RefTo}
import marcel.entity.User
import marcel.read.TypedDb
import org.http4s.headers.Authorization
import org.http4s.{AuthScheme, Credentials, HttpRoutes, Request, Response}
import org.typelevel.vault.Key

/** Who a request's verified token speaks for. Only `Admitted` may act. */
enum Session:
  case Anonymous
  case Unadmitted(verifiedSubject: RefTo[User])
  case Admitted(admittedActor: RefTo[User])

  def actor: Option[RefTo[User]] = this match
    case Admitted(admittedActor) => Some(admittedActor)
    case Anonymous | Unadmitted(_) => None

  def subject: Option[RefTo[User]] = this match
    case Admitted(admittedActor) => Some(admittedActor)
    case Unadmitted(verifiedSubject) => Some(verifiedSubject)
    case Anonymous => None

/** Only `AuthMiddleware.supervisorProof` mints one, for the supervisor's own token. */
final class SupervisorProof private[auth] ()

/** Never rejects a request: routes gate on the session. */
object AuthMiddleware:

  /** Name of the httpOnly session cookie the browser carries. Set by `AuthRoutes` on
    * login/register/bootstrap; read here on every request (including the WS upgrade, which is an
    * HTTP GET and so carries cookies automatically).
    */
  val SessionCookieName: String = "marcel-jwt"

  /** Reserved JWT subject for the supervisor's internal-admin token, signed with the app's auth
    * secret. It passes every `marcel:admin` check under `/__marcel/admin/` without a real app
    * `User`: `requireAdminScope` grants on this subject directly.
    */
  val InternalAdminSubject: String = "__marcel_admin__"

  /** Stable, log-facing principal that `requireAdminScope` returns for supervisor-mediated admin
    * actions. Deliberately distinct from [[InternalAdminSubject]] (the wire/JWT subject): durable
    * artefacts written from the resolved actor — e.g. a `JobCancelled.reason` of `admin:studio` —
    * stay readable and rename-proof even if the internal subject constant is ever changed. Never
    * resolves to a real `User` row (no UUIDv7 collision).
    */
  val InternalAdminActor: RefTo[User] = FrameworkPrincipal.SupervisorAdmin

  private val SessionKey: Key[Session] = Key
    .newKey[IO, Session]
    .unsafeRunSync()(using
      cats.effect.unsafe.implicits.global
    )

  /** Pass only a subject verified from the request token, never one from input. */
  def supervisorProof(actor: RefTo[User]): Option[SupervisorProof] =
    Option.when(actor.value == InternalAdminSubject)(SupervisorProof())

  def session(req: Request[IO]): Session =
    if Exp.on(Exp.Session) then
      req.attributes
        .lookup(SessionKey)
        .orElse(req.attributes.lookup(LazyKey).map(_.session))
        .getOrElse(Session.Anonymous)
    else req.attributes.lookup(SessionKey).getOrElse(Session.Anonymous)

  private final class LazySession(resolve: => Session):
    lazy val session: Session = resolve

  private val LazyKey: Key[LazySession] = Key
    .newKey[IO, LazySession]
    .unsafeRunSync()(using cats.effect.unsafe.implicits.global)

  private val verifiedTokens =
    java.util.concurrent.ConcurrentHashMap[String, JwtCodec.Claims]()

  // A signature stays valid; only the expiry can change the answer.
  private[marcel] def verifiedOnce(cfg: AuthConfig, token: String): Option[JwtCodec.Claims] =
    val known = verifiedTokens.get(token)
    if known != null && known.exp.exists(_.isAfter(java.time.Instant.now())) then Some(known)
    else
      JwtCodec.verify(cfg.secret, token).toOption.map { claims =>
        if verifiedTokens.size >= 1000 then verifiedTokens.clear()
        verifiedTokens.put(token, claims): Unit
        claims
      }

  private[marcel] def sessionFor(
      cfg: AuthConfig,
      db: TypedDb[Any],
      token: Option[String]
  ): Session =
    token.flatMap(verifiedOnce(cfg, _)).fold(Session.Anonymous) { claims =>
      if supervisorProof(claims.userId).isDefined then Session.Admitted(claims.userId)
      else
        given TypedDb[Any] = db
        AdmittedUsers
          .find(claims.userId)
          .fold(Session.Unadmitted(claims.userId))(user => Session.Admitted(user.id))
    }

  def withSession(req: Request[IO], session: Session): Request[IO] =
    req.withAttribute(SessionKey, session)

  def apply(cfg: AuthConfig, currentDb: IO[TypedDb[Any]])(routes: HttpRoutes[IO]): HttpRoutes[IO] =
    val eager = resolvingAtOnce(cfg, currentDb)(routes)
    Kleisli { (req: Request[IO]) =>
      if Exp.on(Exp.Session) then
        OptionT(currentDb.flatMap { db =>
          routes(
            req.withAttribute(LazyKey, LazySession(sessionFor(cfg, db, extractToken(req))))
          ).value
        })
      else eager(req)
    }

  private def resolvingAtOnce(cfg: AuthConfig, currentDb: IO[TypedDb[Any]])(
      routes: HttpRoutes[IO]
  ): HttpRoutes[IO] =
    Kleisli { (req: Request[IO]) =>
      val verified = extractToken(req).map(JwtCodec.verify(cfg.secret, _))
      val tokenSubject: Option[RefTo[User]] = verified.flatMap(_.toOption.map(_.userId))
      OptionT
        .liftF(tokenSubject.traverse(sessionOf(currentDb, _)))
        .flatMap(resolved => routes(withSession(req, resolved.getOrElse(Session.Anonymous))))
    }

  private def sessionOf(currentDb: IO[TypedDb[Any]], subject: RefTo[User]): IO[Session] =
    if supervisorProof(subject).isDefined then IO.pure(Session.Admitted(subject))
    else
      currentDb.map { db =>
        given TypedDb[Any] = db
        AdmittedUsers
          .find(subject)
          .fold(Session.Unadmitted(subject))(user => Session.Admitted(user.id))
      }

  /** Two transports:
    *   - the `marcel-jwt` httpOnly cookie — how the browser authenticates every request, HTTP and
    *     WS alike (the WS upgrade is an HTTP GET, so the cookie rides on it; browsers can't set a
    *     custom `Authorization` header on a WS connect, which is why the cookie — not a header — is
    *     the browser transport).
    *   - `Authorization: Bearer <jwt>` — for non-browser API clients and the supervisor's
    *     internal-admin token. Takes precedence over the cookie when both are present.
    *
    * There is deliberately NO `?token=` query transport: a token in the URL leaks into access logs,
    * proxy logs, and browser history. The cookie makes it unnecessary.
    */
  private def extractToken(req: Request[IO]): Option[String] =
    bearerHeader(req).orElse(cookieToken(req))

  private def bearerHeader(req: Request[IO]): Option[String] =
    req.headers.get[Authorization].collect {
      case Authorization(Credentials.Token(AuthScheme.Bearer, t)) => t
    }

  private val CookieName = org.typelevel.ci.CIString("Cookie")
  private val SimpleToken = (1 to 127)
    .map(c => c.toChar.isLetterOrDigit || c == '.' || c == '-' || c == '_')
    .toArray

  /** The one session cookie in `raw`; `null` when only the full parser can tell. */
  private[marcel] def simpleCookie(raw: String): Option[String] | Null =
    val at = raw.indexOf("marcel-jwt=")
    if at < 0 then if raw.contains("marcel-jwt") then null else None
    else if raw.indexOf("marcel-jwt", at + 1) >= 0 then null
    else if at > 0 && !(raw.charAt(at - 1) == ' ' && at > 1 && raw.charAt(at - 2) == ';') then null
    else
      val start = at + "marcel-jwt=".length
      val end = raw.indexOf(';', start) match
        case -1 => raw.length
        case found => found
      var i = start
      while i < end && { val c = raw.charAt(i); c > 0 && c < 128 && SimpleToken(c - 1) } do i += 1
      if i < end || end == start then null else Some(raw.substring(start, end))

  private def onlyCookie(req: Request[IO]): Option[String] | Null =
    req.headers.headers.filter(_.name == CookieName) match
      case Nil => None
      case List(one) => simpleCookie(one.value)
      case _ => null

  private def cookieToken(req: Request[IO]): Option[String] =
    val simple = if Exp.on(Exp.Session) then onlyCookie(req) else null
    if simple != null then simple else parsedCookieToken(req)

  private def parsedCookieToken(req: Request[IO]): Option[String] =
    req.cookies
      .find(_.name == SessionCookieName)
      .map(_.content)
      .filter(_.nonEmpty)

  /** Whether the request carries the session cookie at all (any value). `/__marcel/auth/logout`
    * clears the cookie only then, so a cross-site POST without it cannot force a logout.
    */
  def cookiePresent(req: Request[IO]): Boolean =
    val simple = if Exp.on(Exp.Session) then onlyCookie(req) else null
    if simple != null then simple.isDefined else req.cookies.exists(_.name == SessionCookieName)

  /** For routes that answer people who are signed in but cannot act yet. */
  def requireVerifiedSubject(req: Request[IO]): Either[Response[IO], RefTo[User]] =
    session(req).subject
      .toRight(AdminAccessContract.errorResponse(RequiresLoginResponse.Value))

  /** Convenience for routes that REQUIRE a logged-in actor. Returns the actor from the request
    * attribute or short-circuits to a 401 response.
    */
  def requireActor(
      req: Request[IO]
  ): Either[Response[IO], RefTo[User]] =
    session(req).actor
      .toRight(AdminAccessContract.errorResponse(RequiresLoginResponse.Value))
