package marcel.effects

import io.circe.{Decoder, Encoder}
import marcel.boot.Secret
import marcel.core.Effect
import marcel.values.Email
import scalatags.Text.Frag

import java.net.http.HttpClient
import java.util.concurrent.ConcurrentLinkedQueue

final case class EmailMessageId(value: String)

object EmailMessageId:
  given Encoder[EmailMessageId] = Encoder.encodeString.contramap(_.value)
  given Decoder[EmailMessageId] = Decoder.decodeString.map(EmailMessageId(_))

trait EmailSender:

  def send_!(
      to: Email,
      subject: String,
      html: Frag,
      text: String,
      from: Option[Email] = None
  )(using NonIdempotentWriteEffect): Either[PortFailure[EmailError], EmailMessageId]

class ResendEmailSender(
    apiKey: Secret,
    from: Secret,
    httpClient: HttpClient = ResendApiClient.sharedHttpClient
) extends EmailSender derives Effect:

  private val resendApiClient: ResendApiClient = new ResendApiClient(httpClient)

  private final def resolveFrom(explicit: Option[Email]): Either[PortFailure[EmailError], Mailbox] =
    explicit match
      case Some(explicitAddress) => Right(Mailbox.addressOnly(explicitAddress))
      case None =>
        from.value.left
          .map(_ => notConfigured(from, "it is not set"))
          .flatMap(rawSender =>
            Mailbox
              .parse(rawSender)
              .left
              .map(parseError => notConfigured(from, ResendEmailSender.senderProblem(parseError)))
          )

  private final def resolveApiKey: Either[PortFailure[EmailError], ResendApiKey] =
    apiKey.value.left
      .map(_ => notConfigured(apiKey, "it is not set"))
      .flatMap(ResendApiKey.parse(_).toRight(notConfigured(apiKey, "it is set but empty")))

  private final def notConfigured(setting: Secret, problem: String): PortFailure[EmailError] =
    PortFailure.Known(EmailError.NotConfigured(setting.name, problem))

  def send_!(
      to: Email,
      subject: String,
      html: Frag,
      text: String,
      from: Option[Email]
  )(using NonIdempotentWriteEffect): Either[PortFailure[EmailError], EmailMessageId] =
    for
      effectiveFrom <- resolveFrom(from)
      resendApiKey <- resolveApiKey
      messageId <- resendApiClient.send_!(
        ResendMessage(effectiveFrom, to, subject, html, text),
        resendApiKey
      )
    yield messageId

// Names key the integration catalog; no apply: it hides the constructor proxy.
object ResendEmailSender:
  private def senderProblem(parseError: MailboxParseError): String =
    parseError match
      case MailboxParseError.ControlCharacter =>
        "it contains a line break or another control character"
      case MailboxParseError.MalformedAngleBrackets =>
        "expected address@example.com or Name <address@example.com>"
      case MailboxParseError.MalformedDisplayName =>
        "the display name has an unescaped quote or angle bracket"
      case MailboxParseError.InvalidAddress => "the address is not a valid email address"

  val apiKey: Secret = Secret("RESEND_API_KEY", "Resend API key")
  val from: Secret =
    Secret(
      "MAIL_FROM",
      "Email sender, as address@example.com or Name <address@example.com>",
      masked = false
    )

/** Captured outbound for assertions in tests. `html` is the RENDERED markup — the fake renders the
  * `Frag` exactly like the Live impl does, so a test asserting on escaping sees what Resend would.
  */
case class SentEmail(
    from: Email,
    to: Email,
    subject: String,
    html: String,
    text: String
)

final class FakeEmailSender extends EmailSender:

  private val log: ConcurrentLinkedQueue[SentEmail] = new ConcurrentLinkedQueue[SentEmail]()

  override def send_!(
      to: Email,
      subject: String,
      html: Frag,
      text: String,
      from: Option[Email]
  )(using NonIdempotentWriteEffect): Either[PortFailure[EmailError], EmailMessageId] =
    log.add(
      SentEmail(
        from = from.getOrElse(Email.unsafe("test@example.com")),
        to,
        subject,
        html.render,
        text
      )
    )
    Right(EmailMessageId(s"fake-${java.util.UUID.randomUUID()}"))

  def sent: List[SentEmail] =
    import scala.jdk.CollectionConverters.*
    log.iterator.asScala.toList

  def clear(): Unit = log.clear()
