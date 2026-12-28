package marcel.cli.cloud

import io.circe.Decoder
import io.circe.parser.decode
import io.circe.syntax.*

import java.io.IOException
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.net.http.HttpRequest.BodyPublishers
import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import java.time.Duration

enum LoginPoll:
  case Granted(token: CloudToken)
  case Pending, SlowDown

final class CloudClient(address: CloudAddress, http: HttpClient):
  import CloudClient.*

  def startLogin(deviceName: String): Either[CloudFailure, DeviceLogin] =
    send(form("/oauth/device_authorization", "device_name" -> deviceName.take(MaxDeviceNameLength)))
      .flatMap(read[DeviceLogin])

  def pollLogin(login: DeviceLogin): Either[CloudFailure, LoginPoll] =
    val request =
      form("/oauth/token", "grant_type" -> DeviceCodeGrant, "device_code" -> login.deviceCode)
    send(request).flatMap { answer =>
      if answer.isSuccess then
        read[GrantedToken](answer).map(granted => LoginPoll.Granted(granted.accessToken))
      else
        answer.errorCode match
          case Some("authorization_pending") => Right(LoginPoll.Pending)
          case Some("slow_down") => Right(LoginPoll.SlowDown)
          case Some("access_denied") => Left(CloudFailure.LoginDenied)
          case Some("expired_token" | "invalid_grant") => Left(CloudFailure.LoginExpired)
          case _ => Left(failureOf(answer))
    }

  def access(bearer: BearerToken): Either[CloudFailure, CloudAccess] =
    sendAs(bearer, request("/api/access").GET()).flatMap(read[CloudAccess])

  def revokeOwn(bearer: BearerToken): Either[CloudFailure, Unit] =
    sendAs(bearer, request("/api/access").DELETE()).flatMap(accepted)

  def apps(bearer: BearerToken): Either[CloudFailure, List[CloudApp]] =
    sendAs(bearer, request("/api/apps").GET()).flatMap(read[AppList]).map(_.apps)

  def tokens(bearer: BearerToken): Either[CloudFailure, List[TokenSummary]] =
    sendAs(bearer, request("/api/tokens").GET()).flatMap(read[TokenList]).map(_.tokens)

  def createToken(newToken: NewToken, bearer: BearerToken): Either[CloudFailure, CreatedToken] =
    val creation = request("/api/tokens")
      .header("Content-Type", "application/json")
      .POST(BodyPublishers.ofString(newToken.asJson.noSpaces))
    sendAs(bearer, creation).flatMap { answer =>
      (answer.errorCode, newToken.scope) match
        case (Some("APP_NOT_FOUND"), TokenScope.App(app, _)) => Left(CloudFailure.AppNotFound(app))
        case _ => read[CreatedToken](answer)
    }

  def revoke(id: CloudTokenId, bearer: BearerToken): Either[CloudFailure, Unit] =
    sendAs(bearer, request(s"/api/tokens/${encoded(id.value)}").DELETE()).flatMap { answer =>
      if answer.errorCode.contains("TOKEN_NOT_FOUND") then Left(CloudFailure.TokenNotFound(id))
      else accepted(answer)
    }

  private def form(path: String, fields: (String, String)*): HttpRequest.Builder =
    val body = (("client_id" -> ClientId) +: fields)
      .map((name, value) => s"${encoded(name)}=${encoded(value)}")
      .mkString("&")
    request(path)
      .header("Content-Type", "application/x-www-form-urlencoded")
      .POST(BodyPublishers.ofString(body))

  private def sendAs(
      bearer: BearerToken,
      request: HttpRequest.Builder
  ): Either[CloudFailure, Answer] =
    send(request.header("Authorization", s"Bearer ${bearer.token.value}"))
      .filterOrElse(
        !_.errorCode.contains("INVALID_TOKEN"),
        CloudFailure.InvalidToken(bearer.source)
      )

  private def request(path: String): HttpRequest.Builder =
    HttpRequest.newBuilder(address.resolve(path)).timeout(RequestTimeout)

  private def send(request: HttpRequest.Builder): Either[CloudFailure, Answer] =
    try
      val response = http.send(request.build(), HttpResponse.BodyHandlers.ofString())
      Right(Answer(response.statusCode(), response.body()))
    catch
      case error: IOException =>
        val detail = Option(error.getMessage).getOrElse(error.getClass.getSimpleName)
        Left(CloudFailure.Unreachable(address, detail))

object CloudClient:
  private val ClientId = "marcel-cli"
  private val DeviceCodeGrant = "urn:ietf:params:oauth:grant-type:device_code"
  private val MaxDeviceNameLength = 100
  private val MomentaryStatuses = Set(429, 502, 503, 504)
  private val RequestTimeout = Duration.ofSeconds(30)

  private final case class Answer(status: Int, body: String):
    def isSuccess: Boolean = status / 100 == 2
    lazy val error: Option[ErrorAnswer] =
      if isSuccess then None else decode[ErrorAnswer](body).toOption
    def errorCode: Option[String] = error.map(_.error)

  private def accepted(answer: Answer): Either[CloudFailure, Unit] =
    if answer.isSuccess then Right(()) else Left(failureOf(answer))

  private def read[A: Decoder](answer: Answer): Either[CloudFailure, A] =
    accepted(answer).flatMap(_ =>
      decode[A](answer.body).left.map(_ => CloudFailure.UnexpectedAnswer(answer.status))
    )

  private def failureOf(answer: Answer): CloudFailure =
    answer.errorCode match
      case Some("LOGIN_REQUIRED") => CloudFailure.LoginRequired
      case Some("INVALID_REQUEST") =>
        CloudFailure.InvalidRequest(answer.error.flatMap(_.detail).getOrElse("invalid request"))
      case _ if MomentaryStatuses.contains(answer.status) =>
        CloudFailure.Unavailable(answer.status)
      case _ => CloudFailure.UnexpectedAnswer(answer.status)

  private def encoded(text: String): String = URLEncoder.encode(text, StandardCharsets.UTF_8)
