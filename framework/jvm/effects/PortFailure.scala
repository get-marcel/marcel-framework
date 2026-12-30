package marcel.effects

import marcel.core.AppCodeFailure

import java.net.{ConnectException, UnknownHostException}
import java.net.http.{HttpClient, HttpConnectTimeoutException, HttpRequest, HttpResponse}
import javax.net.ssl.SSLHandshakeException
import scala.util.control.NonFatal

/** Every way a port call can fail; `Right` is the happy path only.
  *
  * `Err` is the port's closed set of known errors, declared by its author with a `MarcelCodec`
  * (`Nothing` for a port with none). A `_!` method whose result is an `Either` must use this type
  * on the left; `derives Effect` and the ports registry refuse anything else.
  */
enum PortFailure[+Err]:

  /** A definitive answer the port declares in `Err`. Nothing took effect, so it is never retried.
    */
  case Known(error: Err)

  /** The provider did not act on the call, so retrying is safe: the call never reached it, or a
    * rate limit turned it away before processing.
    */
  case NotSent(detail: String)

  /** The call may have taken effect. */
  case OutcomeUnknown(detail: String)

  /** The idempotency key reached the provider with a different payload than its first use. */
  case KeyConflict(detail: String)

  def mapKnown[Other](convert: Err => Other): PortFailure[Other] = this match
    case Known(error) => Known(convert(error))
    case NotSent(detail) => NotSent(detail)
    case OutcomeUnknown(detail) => OutcomeUnknown(detail)
    case KeyConflict(detail) => KeyConflict(detail)

object PortFailure:

  /** Classifies an HTTP answer: below 400 is `Right`, 429 is `NotSent`, 500 and above is
    * `OutcomeUnknown`, and every other 4xx is what `clientError` says, since a 409 or an
    * idempotency error means something different at each provider.
    */
  def fromHttp[Err](answer: HttpAnswer)(
      clientError: HttpAnswer => PortFailure[Err]
  ): Either[PortFailure[Err], HttpAnswer] =
    if answer.status < 400 then Right(answer)
    else if answer.status == 429 then Left(NotSent(answer.describe))
    else if answer.status >= 500 then Left(OutcomeUnknown(answer.describe))
    else Left(clientError(answer))

  /** Builds `request` and sends it through `client`; `Right` carries an answer of any status.
    *
    * A request that fails to build, or a failure to connect, is `NotSent`. Any other failure while
    * sending is `OutcomeUnknown`, because the request may have reached the provider. Build the
    * request in the `request` argument, not before the call, or a building failure such as an
    * illegal character in a URI is recorded as a call that may have taken effect.
    */
  def exchange(client: HttpClient)(
      request: => HttpRequest
  ): Either[PortFailure[Nothing], HttpAnswer] =
    AppCodeFailure
      .caught(request)
      .left
      .map(failure => NotSent(describe(failure)))
      .flatMap(send(client, _))

  private def send(
      client: HttpClient,
      request: HttpRequest
  ): Either[PortFailure[Nothing], HttpAnswer] =
    try
      val response = client.send(request, HttpResponse.BodyHandlers.ofString())
      Right(HttpAnswer(response.statusCode, response.body))
    catch
      case interrupted: InterruptedException =>
        Thread.currentThread().interrupt()
        Left(OutcomeUnknown(describe(interrupted)))
      case notConnected @ (_: HttpConnectTimeoutException | _: ConnectException |
          _: UnknownHostException | _: SSLHandshakeException) =>
        Left(NotSent(describe(notConnected)))
      case NonFatal(failure) => Left(OutcomeUnknown(describe(failure)))

  private[effects] def describe(thrown: Throwable): String =
    s"${thrown.getClass.getSimpleName}: ${Option(thrown.getMessage).getOrElse("")}"

final case class HttpAnswer(status: Int, body: String):

  /** The status and the body's first 500 characters: a failure detail short enough to persist with
    * every retry.
    */
  def describe: String = s"HTTP $status: ${body.take(500)}"
