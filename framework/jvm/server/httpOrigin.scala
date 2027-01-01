package marcel.server

import marcel.codec.*
import marcel.core.Exp
import marcel.runtime.*

import cats.data.{Kleisli, OptionT}
import cats.effect.IO
import io.circe.syntax.*
import org.http4s.circe.CirceEntityCodec.circeEntityEncoder
import org.http4s.headers.Authorization
import org.http4s.{AuthScheme, Credentials, HttpRoutes, Method, Request, Response, Status, Uri}
import org.typelevel.ci.CIString
import sttp.tapir.model.ServerRequest

final case class WebOrigin(scheme: Uri.Scheme, host: Uri.Host, port: Option[Int]):
  def render: String =
    val authority = Uri.Authority(host = host, port = port)
    s"${scheme.value}://${authority.renderString}"

object WebOrigin:
  private val parsed = java.util.concurrent.ConcurrentHashMap[String, Option[WebOrigin]]()

  def parse(raw: String): Option[WebOrigin] =
    if !Exp.on(Exp.Origin) then parseAgain(raw)
    else
      val known = parsed.get(raw)
      if known != null then known
      else
        val origin = parseAgain(raw)
        // Clients choose the text, so the map must not grow with it.
        if raw.length < 200 then
          if parsed.size >= 500 then parsed.clear()
          parsed.put(raw, origin): Unit
        origin

  private def parseAgain(raw: String): Option[WebOrigin] =
    Uri.fromString(raw.trim).toOption.flatMap(fromUri)

  def of(scheme: String, hostPort: String): Option[WebOrigin] =
    parse(s"${scheme.trim}://${hostPort.trim}")

  def parseList(raw: String): AllowedOriginList =
    val (accepted, rejected) = raw
      .split(',')
      .iterator
      .map(_.trim)
      .filter(_.nonEmpty)
      .foldLeft((Set.empty[WebOrigin], List.empty[String])) { case ((ok, bad), entry) =>
        parse(entry) match
          case Some(origin) => (ok + origin, bad)
          case None => (ok, bad :+ entry)
      }
    AllowedOriginList(accepted, rejected)

  private def fromUri(uri: Uri): Option[WebOrigin] =
    for
      scheme <- uri.scheme
      if isWebScheme(scheme)
      authority <- uri.authority
      // Reject userinfo so `good.example@evil.example` cannot look trusted.
      if authority.userInfo.isEmpty
      if authority.host.renderString.nonEmpty
    yield WebOrigin(scheme, authority.host, normalizedPort(scheme, authority.port))

  private def isWebScheme(scheme: Uri.Scheme): Boolean =
    defaultPort(scheme).isDefined

  private def normalizedPort(scheme: Uri.Scheme, port: Option[Int]): Option[Int] =
    port.filterNot(p => defaultPort(scheme).contains(p))

  private def defaultPort(scheme: Uri.Scheme): Option[Int] =
    scheme.value.toLowerCase match
      case "http" => Some(80)
      case "https" => Some(443)
      case _ => None

final case class AllowedOriginList(accepted: Set[WebOrigin], rejected: List[String])

// Only session cookies are ambient credentials and need origin checks.
enum RequestCredential:
  case SessionCookie
  case BearerToken
  case Anonymous

enum OriginDenial:
  case CrossOrigin(claimed: String)

  case MissingOrigin

enum OriginDecision:
  case Allow
  case Deny(reason: OriginDenial)

final case class OriginCheck(
    isStateChanging: Boolean,
    credential: RequestCredential,
    origin: Option[String],
    referer: Option[String],
    target: Option[WebOrigin]
)

// Sibling apps share SameSite cookies; check mutations' origins.
object OriginPolicy:
  def decide(check: OriginCheck, allowed: Set[WebOrigin]): OriginDecision =
    if !check.isStateChanging then OriginDecision.Allow
    else
      check.credential match
        case RequestCredential.BearerToken | RequestCredential.Anonymous => OriginDecision.Allow
        case RequestCredential.SessionCookie =>
          val allowedSet = allowed ++ check.target
          check.origin match
            // Origin wins when present; Referer only fills absence.
            case Some(raw) => verdict(raw, WebOrigin.parse(raw), allowedSet)
            case None =>
              check.referer match
                case Some(raw) => verdict(raw, WebOrigin.parse(raw), allowedSet)
                case None => OriginDecision.Deny(OriginDenial.MissingOrigin)

  private def verdict(
      raw: String,
      parsed: Option[WebOrigin],
      allowed: Set[WebOrigin]
  ): OriginDecision =
    if parsed.exists(allowed.contains) then OriginDecision.Allow
    else OriginDecision.Deny(OriginDenial.CrossOrigin(raw))

object RequestOrigin:
  private val XForwardedProto = CIString("X-Forwarded-Proto")
  private val XForwardedHost = CIString("X-Forwarded-Host")
  private val OriginHeader = CIString("Origin")
  private val RefererHeader = CIString("Referer")
  private val UpgradeHeader = CIString("Upgrade")

  def isSecure(req: Request[IO]): Boolean = scheme(req) == "https"

  def isSecure(request: ServerRequest): Boolean =
    schemeOf(
      request.header(XForwardedProto.toString).map(_.trim).filter(_.nonEmpty),
      isHttpsUri = request.uri.scheme.contains(Uri.Scheme.https.value)
    ) == "https"

  // Cross-origin browsers cannot add X-Forwarded-Host without a CORS preflight.
  def targetOrigin(req: Request[IO]): Option[WebOrigin] =
    hostAuthority(req).flatMap(authority => WebOrigin.of(scheme(req), authority))

  // Check WebSocket GETs; they expose authenticated state.
  def isStateChanging(req: Request[IO]): Boolean =
    !isSafeMethod(req.method) || isWebSocketUpgrade(req)

  def credential(req: Request[IO]): RequestCredential =
    if req.headers.get[Authorization].exists {
        case Authorization(Credentials.Token(AuthScheme.Bearer, _)) => true
        case _ => false
      }
    then RequestCredential.BearerToken
    else if marcel.auth.AuthMiddleware.cookiePresent(req) then RequestCredential.SessionCookie
    else RequestCredential.Anonymous

  def check(req: Request[IO]): OriginCheck =
    OriginCheck(
      isStateChanging = isStateChanging(req),
      credential = credential(req),
      origin = firstHeader(req, OriginHeader),
      referer = firstHeader(req, RefererHeader),
      target = targetOrigin(req)
    )

  private def isSafeMethod(method: Method): Boolean =
    method == Method.GET || method == Method.HEAD || method == Method.OPTIONS ||
      method == Method.TRACE

  private def isWebSocketUpgrade(req: Request[IO]): Boolean =
    firstHeader(req, UpgradeHeader).exists(_.equalsIgnoreCase("websocket"))

  private def scheme(req: Request[IO]): String =
    schemeOf(
      firstHeader(req, XForwardedProto),
      isHttpsUri = req.uri.scheme.contains(Uri.Scheme.https)
    )

  private def schemeOf(forwardedProto: Option[String], isHttpsUri: Boolean): String =
    forwardedProto.map(firstListEntry) match
      case Some(forwarded) if forwarded.equalsIgnoreCase("https") => "https"
      case Some(forwarded) if forwarded.equalsIgnoreCase("http") => "http"
      case _ => if isHttpsUri then "https" else "http"

  private def hostAuthority(req: Request[IO]): Option[String] =
    firstHeader(req, XForwardedHost)
      .map(firstListEntry)
      .orElse(req.headers.get[org.http4s.headers.Host].map { host =>
        host.port.fold(host.host)(port => s"${host.host}:$port")
      })
      .orElse(req.uri.authority.map(_.renderString))
      .map(_.trim)
      .filter(_.nonEmpty)

  // Proxies append to this header; its first entry is the browser-facing host.
  private def firstListEntry(value: String): String =
    value.split(',').headOption.map(_.trim).getOrElse(value)

  private def firstHeader(req: Request[IO], name: CIString): Option[String] =
    req.headers.get(name).map(_.head.value).map(_.trim).filter(_.nonEmpty)

final case class OriginRejectedResponse(error: String, message: String) derives MarcelCodec

object OriginGuard:
  val CrossOriginCode: String = "CROSS_ORIGIN_BLOCKED"
  val MissingOriginCode: String = "ORIGIN_REQUIRED"

  def apply(allowed: Set[WebOrigin], appName: Option[String])(
      routes: HttpRoutes[IO]
  ): HttpRoutes[IO] =
    Kleisli { (req: Request[IO]) =>
      if Exp.on(Exp.Origin) &&
        (!RequestOrigin.isStateChanging(req) ||
          RequestOrigin.credential(req) != RequestCredential.SessionCookie)
      then routes(req)
      else
        OriginPolicy.decide(RequestOrigin.check(req), allowed) match
          case OriginDecision.Allow => routes(req)
          case OriginDecision.Deny(reason) => OptionT.liftF(rejected(req, reason, appName))
    }

  private def rejected(
      req: Request[IO],
      reason: OriginDenial,
      appName: Option[String]
  ): IO[Response[IO]] =
    val (code, message, claimed) = reason match
      case OriginDenial.CrossOrigin(origin) =>
        (
          CrossOriginCode,
          "This request came from another site and was blocked.",
          origin
        )
      case OriginDenial.MissingOrigin =>
        (
          MissingOriginCode,
          "This request carried no Origin and was blocked. " +
            "Non-browser clients should authenticate with an Authorization: Bearer token.",
          "-"
        )
    MarcelLog.line(
      appName,
      s"origin.blocked $code ${req.method} ${req.uri.path} claimed=$claimed " +
        s"target=${RequestOrigin.targetOrigin(req).map(_.render).getOrElse("-")}"
    ) *>
      IO.pure(
        Response[IO](Status.Forbidden).withEntity(OriginRejectedResponse(code, message).asJson)
      )
