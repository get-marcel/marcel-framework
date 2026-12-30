package marcel.cli.cloud

import io.circe.{Decoder, Encoder, Json, JsonObject}
import io.circe.parser.parse
import io.circe.syntax.*

import java.io.IOException
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.net.http.HttpRequest.BodyPublishers
import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import java.util.concurrent.{ExecutionException, TimeoutException}
import scala.concurrent.duration.*

enum LoginPoll:
  case Granted(token: CloudToken)
  case Pending, SlowDown

/** `answerLimit` bounds each request, except a bundle's, until its whole answer is here. */
final class CloudClient(
    val address: CloudAddress,
    http: HttpClient,
    answerLimit: FiniteDuration = 30.seconds
):
  import CloudClient.*

  def startLogin(deviceName: String): Either[CloudFailure, DeviceLogin] =
    send(form("/oauth/device_authorization", "device_name" -> deviceName.take(MaxDeviceNameLength)))
      .flatMap(read[DeviceLogin])

  def pollLogin(login: DeviceLogin): Either[CloudFailure, LoginPoll] =
    val request =
      form("/oauth/token", "grant_type" -> DeviceCodeGrant, "device_code" -> login.deviceCode.value)
    send(request).flatMap { answer =>
      if answer.isSuccess then
        read[GrantedToken](answer).map(granted => LoginPoll.Granted(granted.accessToken))
      else
        answer.errorCode match
          case Some("authorization_pending") => Right(LoginPoll.Pending)
          case Some("slow_down") => Right(LoginPoll.SlowDown)
          case Some("access_denied") => Left(CloudFailure.LoginDenied)
          case Some("expired_token") => Left(CloudFailure.LoginExpired)
          // Marcel Cloud answers this too once the code has given its token.
          case Some("invalid_grant") => Left(CloudFailure.LoginUnconfirmed(address))
          case _ => Left(failureOf(answer))
    }

  def access(bearer: BearerToken): Either[CloudFailure, CloudAccess] =
    sendAs(bearer, request("/api/access").GET()).flatMap(read[CloudAccess])

  def revokeOwn(bearer: BearerToken): Either[CloudFailure, Unit] =
    sendAs(bearer, request("/api/access").DELETE()).flatMap(accepted)

  def apps(bearer: BearerToken): Either[CloudFailure, List[CloudApp]] =
    sendAs(bearer, request("/api/apps").GET()).flatMap(read[AppList]).map(_.apps)

  def createApp(slug: CloudAppSlug, bearer: BearerToken): Either[CloudFailure, CloudApp] =
    sendAs(bearer, jsonRequest("/api/apps").POST(json(NewApp(slug)))).flatMap { answer =>
      answer.errorCode match
        case Some("APP_NAME_TAKEN") => Left(CloudFailure.AppNameTaken(slug))
        case _ => read[CreatedApp](answer).map(_.app)
    }

  def requestDeployment(
      app: CloudAppSlug,
      deployment: NewDeployment,
      bearer: BearerToken
  ): Either[CloudFailure, Deployment] =
    sendAs(bearer, jsonRequest(deploymentsOf(app)).POST(json(deployment))).flatMap { answer =>
      answer.errorCode match
        case Some("APP_NOT_FOUND") => Left(CloudFailure.AppNotFound(app))
        case Some("DEPLOYMENT_RUNNING") => Left(CloudFailure.DeploymentRunning(app))
        case _ => read[DeploymentAnswer](answer).map(_.deployment)
    }

  def sendBundle(
      app: CloudAppSlug,
      id: DeploymentId,
      bundle: AppBundle,
      bearer: BearerToken
  ): Either[CloudFailure, Unit] =
    val upload = request(s"${deploymentPath(app, id)}/bundle")
      .header("Content-Type", "application/gzip")
      .PUT(BodyPublishers.ofFile(bundle.file))
    sendAs(bearer, upload, UploadLimit).flatMap(accepted)

  def deployment(
      app: CloudAppSlug,
      id: DeploymentId,
      bearer: BearerToken
  ): Either[CloudFailure, Deployment] =
    sendAs(bearer, request(deploymentPath(app, id)).GET())
      .flatMap(read[DeploymentAnswer])
      .map(_.deployment)

  def tokens(bearer: BearerToken): Either[CloudFailure, List[TokenSummary]] =
    sendAs(bearer, request("/api/tokens").GET()).flatMap(read[TokenList]).map(_.tokens)

  def createToken(newToken: NewToken, bearer: BearerToken): Either[CloudFailure, CreatedToken] =
    sendAs(bearer, jsonRequest("/api/tokens").POST(json(newToken))).flatMap { answer =>
      (answer.errorCode, newToken.scope) match
        case (Some("APP_NOT_FOUND"), TokenScope.App(app, _)) => Left(CloudFailure.AppNotFound(app))
        case _ => read[CreatedToken](answer)
    }

  def revoke(id: CloudTokenId, bearer: BearerToken): Either[CloudFailure, Unit] =
    sendAs(bearer, request(s"/api/tokens/${encoded(id.value)}").DELETE()).flatMap { answer =>
      if answer.errorCode.contains("TOKEN_NOT_FOUND") then Left(CloudFailure.TokenNotFound(id))
      else accepted(answer)
    }

  private def deploymentsOf(app: CloudAppSlug): String =
    s"/api/apps/${encoded(app.value)}/deployments"

  private def deploymentPath(app: CloudAppSlug, id: DeploymentId): String =
    s"${deploymentsOf(app)}/${encoded(id.value)}"

  private def jsonRequest(path: String): HttpRequest.Builder =
    request(path).header("Content-Type", "application/json")

  private def json[A: Encoder](content: A): HttpRequest.BodyPublisher =
    BodyPublishers.ofString(content.asJson.noSpaces)

  private def form(path: String, fields: (String, String)*): HttpRequest.Builder =
    val body = (("client_id" -> ClientId) +: fields)
      .map((name, value) => s"${encoded(name)}=${encoded(value)}")
      .mkString("&")
    request(path)
      .header("Content-Type", "application/x-www-form-urlencoded")
      .POST(BodyPublishers.ofString(body))

  private def sendAs(
      bearer: BearerToken,
      request: HttpRequest.Builder,
      limit: FiniteDuration = answerLimit
  ): Either[CloudFailure, Answer] =
    send(request.header("Authorization", s"Bearer ${bearer.token.value}"), limit)
      .filterOrElse(
        !_.errorCode.contains("INVALID_TOKEN"),
        CloudFailure.InvalidToken(bearer.source)
      )

  private def request(path: String): HttpRequest.Builder =
    HttpRequest.newBuilder(address.resolve(path))

  private def send(
      request: HttpRequest.Builder,
      limit: FiniteDuration = answerLimit
  ): Either[CloudFailure, Answer] =
    // HttpRequest.timeout would stop counting when the headers arrive.
    val exchange = http.sendAsync(request.build(), HttpResponse.BodyHandlers.ofString())
    try
      val response = exchange.get(limit.toMillis, MILLISECONDS)
      Right(Answer(response.statusCode(), response.body()))
    catch
      case _: TimeoutException =>
        exchange.cancel(true): Unit
        Left(CloudFailure.Unreachable(address, s"no complete answer in $limit"))
      case error: ExecutionException =>
        error.getCause match
          case cause: IOException =>
            val detail = Option(cause.getMessage).getOrElse(cause.getClass.getSimpleName)
            Left(CloudFailure.Unreachable(address, detail))
          case cause => throw cause

object CloudClient:
  private val ClientId = "marcel-cli"
  private val DeviceCodeGrant = "urn:ietf:params:oauth:grant-type:device_code"
  private val MaxDeviceNameLength = 100
  private val UploadLimit = 20.minutes
  private val MomentaryStatuses = Set(429, 502, 503, 504)

  private final case class Answer(status: Int, body: String):
    def isSuccess: Boolean = status / 100 == 2
    def as[A: Decoder]: Option[A] =
      parse(body).toOption.map(printable).flatMap(_.as[A].toOption)
    lazy val error: Option[ErrorAnswer] = if isSuccess then None else as[ErrorAnswer]
    def errorCode: Option[String] = error.map(_.error)

  private def accepted(answer: Answer): Either[CloudFailure, Unit] =
    if answer.isSuccess then Right(()) else Left(failureOf(answer))

  private def read[A: Decoder](answer: Answer): Either[CloudFailure, A] =
    accepted(answer).flatMap(_ =>
      answer.as[A].toRight(CloudFailure.UnexpectedAnswer(answer.status))
    )

  // Text with line breaks or escapes could forge what a person reads.
  private def printable(json: Json): Json =
    json
      .mapString(withoutControls)
      .mapArray(_.map(printable))
      .mapObject { fields =>
        JsonObject.fromIterable(fields.toIterable.map {
          case ("detail", detail) => "detail" -> detail.mapString(printableLines)
          case (name, value) => name -> printable(value)
        })
      }

  // CloudFailure indents these lines, so they may stay apart.
  private def printableLines(text: String): String =
    text.split("\\R").map(line => withoutControls(line.replace("\t", "  "))).mkString("\n")

  private def withoutControls(text: String): String =
    text.replaceAll("[\\p{Cc}\\p{Cf}\\p{Zl}\\p{Zp}]", "\uFFFD")

  private def failureOf(answer: Answer): CloudFailure =
    answer.errorCode match
      case Some("LOGIN_REQUIRED") => CloudFailure.LoginRequired
      case Some("FORBIDDEN") => CloudFailure.NotAllowed
      case Some("HOSTING_OFF") => CloudFailure.HostingOff
      case Some("INVALID_REQUEST") =>
        CloudFailure.InvalidRequest(answer.error.flatMap(_.detail).getOrElse(""))
      case _ if MomentaryStatuses.contains(answer.status) =>
        CloudFailure.Unavailable(answer.status)
      case _ => CloudFailure.UnexpectedAnswer(answer.status)

  private def encoded(text: String): String = URLEncoder.encode(text, StandardCharsets.UTF_8)
