package marcel.cli.i18n

import java.net.http.{HttpClient, HttpRequest, HttpResponse, HttpTimeoutException}
import java.net.URI
import java.time.Duration
import scala.util.control.NonFatal

final case class HttpAnswer(status: Int, body: String)

/** Keep timeout, network, and interruption failures distinct. */
enum HttpFailure:
  case TimedOut(detail: String)
  case Unreachable(detail: String)
  case Interrupted(detail: String)

  def render: String = this match
    case TimedOut(detail) => s"timed out: $detail"
    case Unreachable(detail) => s"unreachable: $detail"
    case Interrupted(detail) => s"interrupted: $detail"

trait HttpTransport:
  def post(
      url: String,
      headers: List[(String, String)],
      body: String
  ): Either[HttpFailure, HttpAnswer]

/** Posts through the one `HttpClient` the process builds at its entry point. */
final class JdkHttpTransport(client: HttpClient, requestTimeout: Duration) extends HttpTransport:
  def post(
      url: String,
      headers: List[(String, String)],
      body: String
  ): Either[HttpFailure, HttpAnswer] =
    try
      val builder = HttpRequest
        .newBuilder()
        .uri(URI.create(url))
        .timeout(requestTimeout)
        .POST(HttpRequest.BodyPublishers.ofString(body))
      val request = headers
        .foldLeft(builder)((current, header) => current.header(header._1, header._2))
        .build()
      val response = client.send(request, HttpResponse.BodyHandlers.ofString())
      Right(HttpAnswer(response.statusCode(), response.body()))
    catch
      case error: HttpTimeoutException => Left(HttpFailure.TimedOut(describe(error)))
      case error: InterruptedException => Left(HttpFailure.Interrupted(describe(error)))
      case NonFatal(error) => Left(HttpFailure.Unreachable(describe(error)))

  private def describe(error: Throwable): String =
    Option(error.getMessage).getOrElse(error.getClass.getName)
