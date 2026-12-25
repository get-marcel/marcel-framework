package marcel.native

import marcel.write.*

import io.circe.Decoder
import io.circe.parser.decode

private[marcel] enum HttpOutcome:
  case Unauthorized, Succeeded

  /** The app refused a durable write before applying it. */
  case WriteRefused(code: WriteRefusalCode)

  /** The app answered that the write may still apply. */
  case WriteOutcomeUnknown

  /** No conclusive app answer; the request may have been applied. */
  case TransportFailed

  /** Any other status: a server answered, so the request reached it. */
  case Answered

private[marcel] object HttpOutcome:
  private final case class ErrorBody(error: WriteRefusalCode) derives Decoder
  private final case class OutcomeUnknownBody(error: WriteOutcomeCode) derives Decoder

  def of(statusCode: Int, body: String): HttpOutcome =
    if statusCode == 401 then Unauthorized
    else if statusCode >= 200 && statusCode < 300 then Succeeded
    else
      typedFailure(statusCode, body).getOrElse(
        if isGatewayFailure(statusCode) then TransportFailed else Answered
      )

  private def isGatewayFailure(statusCode: Int): Boolean =
    statusCode == 502 || statusCode == 503 || statusCode == 504 ||
      (statusCode >= 520 && statusCode <= 529)

  private def typedFailure(statusCode: Int, body: String): Option[HttpOutcome] =
    statusCode match
      case 503 => decode[ErrorBody](body).toOption.map(refusal => WriteRefused(refusal.error))
      case 504 => decode[OutcomeUnknownBody](body).toOption.map(_ => WriteOutcomeUnknown)
      case _ => None
