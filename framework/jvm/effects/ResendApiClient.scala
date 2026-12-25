package marcel.effects

import io.circe.{Decoder, Encoder}
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.values.Email
import scalatags.Text.Frag

import java.net.URI
import java.net.http.{HttpClient, HttpRequest}
import java.time.Duration

final case class ResendApiKey private (private[marcel] val reveal: String):
  override def toString: String = "ResendApiKey(<redacted>)"

object ResendApiKey:

  def parse(raw: String): Option[ResendApiKey] =
    Some(raw.trim).filter(_.nonEmpty).map(new ResendApiKey(_))

private[marcel] final case class ResendMessage(
    from: Mailbox,
    to: Email,
    subject: String,
    html: Frag,
    text: String
)

private[marcel] final class ResendApiClient(httpClient: HttpClient):

  def send_!(message: ResendMessage, apiKey: ResendApiKey)(using
      write: NonIdempotentWriteEffect
  ): Either[PortFailure[EmailError], EmailMessageId] =
    for
      answer <- PortFailure.exchange(httpClient)(
        ResendApiClient.request(message, apiKey, write.idempotencyKey)
      )
      accepted <- ResendApiClient.accepted(answer)
      messageId <- ResendApiClient.messageId(accepted)
    yield messageId

private[marcel] object ResendApiClient:

  private val endpoint: URI = URI.create("https://api.resend.com/emails")

  lazy val sharedHttpClient: HttpClient =
    HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(10)).build()

  def default(): ResendApiClient = new ResendApiClient(sharedHttpClient)

  private case class ResendEmailBody(
      from: String,
      to: List[String],
      subject: String,
      html: String,
      text: String
  ) derives Encoder.AsObject

  private case class ResendSent(id: EmailMessageId) derives Decoder

  private case class ResendFailure(name: Option[String], message: Option[String]) derives Decoder

  private def request(
      message: ResendMessage,
      apiKey: ResendApiKey,
      idempotencyKey: Option[String]
  ): HttpRequest =
    val body = ResendEmailBody(
      from = message.from.headerValue,
      to = List(message.to.value),
      subject = message.subject,
      html = message.html.render,
      text = message.text
    )
    val builder = HttpRequest
      .newBuilder()
      .uri(endpoint)
      .timeout(Duration.ofSeconds(20))
      .header("Authorization", s"Bearer ${apiKey.reveal}")
      .header("Content-Type", "application/json")
      .POST(HttpRequest.BodyPublishers.ofString(body.asJson.noSpaces))
    idempotencyKey.foreach(providerKey => builder.header("Idempotency-Key", providerKey): Unit)
    builder.build()

  // Match https://resend.com/docs/api-reference/errors when codes change.
  private def accepted(answer: HttpAnswer): Either[PortFailure[EmailError], HttpAnswer] =
    val failure = decode[ResendFailure](answer.body).getOrElse(ResendFailure(None, None))
    val isQuotaExceeded = failure.name.exists(_.endsWith("quota_exceeded"))
    if answer.status == 429 && isQuotaExceeded then
      Left(PortFailure.Known(EmailError.QuotaExceeded))
    else
      PortFailure
        .fromHttp(answer)(refusal(failure))
        .filterOrElse(_.status / 100 == 2, PortFailure.NotSent(answer.describe))

  private def refusal(failure: ResendFailure)(answer: HttpAnswer): PortFailure[EmailError] =
    answer.status match
      case 409 if failure.name.contains("invalid_idempotent_request") =>
        PortFailure.KeyConflict(answer.describe)
      case 408 | 409 => PortFailure.NotSent(answer.describe)
      case status =>
        PortFailure.Known(
          EmailError.Other(
            code = failure.name.getOrElse(s"http_$status"),
            message = failure.message.getOrElse(answer.describe)
          )
        )

  private def messageId(answer: HttpAnswer): Either[PortFailure[EmailError], EmailMessageId] =
    decode[ResendSent](answer.body).left
      .map(failure =>
        PortFailure.OutcomeUnknown(
          s"unparseable response (HTTP ${answer.status}): ${failure.getMessage}"
        )
      )
      .map(_.id)
