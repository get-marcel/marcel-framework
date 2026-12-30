package marcel.webhooks

import io.circe.Json
import marcel.i18n.{FrameworkCopy, Message, Messages}
import io.circe.syntax.*
import marcel.async.*
import marcel.codec.*
import marcel.contracts.RequestJson
import marcel.core.*
import marcel.read.*
import marcel.server.OperationRejectedBody

import java.nio.charset.StandardCharsets

opaque type WebhookName = String
object WebhookName:
  def apply(s: String): WebhookName = s
  extension (n: WebhookName) def value: String = n

// Signature verification uses rawBody; re-encoding may alter signed bytes.
final case class WebhookRequest(
    rawBody: Array[Byte],
    headers: Map[String, String],
    query: Map[String, String]
):
  def header(name: String): Option[String] =
    headers.get(name.toLowerCase(java.util.Locale.ROOT))
  lazy val bodyString: String = new String(rawBody, StandardCharsets.UTF_8)
  lazy val bodyJson: Either[OperationError, Json] =
    RequestJson
      .parse(bodyString)
      .left
      .map(err =>
        OperationError.Form(
          "INVALID_JSON",
          Message(FrameworkCopy.webhookBodyNotJson, "problem" -> err.message)
        )
      )

object WebhookRequest:
  // Locale.ROOT keeps header normalization stable under Turkish locale rules.
  def of(
      rawBody: Array[Byte],
      headers: List[(String, String)],
      query: Map[String, String]
  ): WebhookRequest =
    val normalized = headers.foldLeft(Map.empty[String, String]) { case (acc, (k, v)) =>
      val key = k.toLowerCase(java.util.Locale.ROOT)
      if acc.contains(key) then acc else acc.updated(key, v)
    }
    WebhookRequest(rawBody, normalized, query)

// Providers often accept 2xx, reject 4xx permanently, and retry 5xx.
final case class WebhookResult(status: Int, body: Json)
object WebhookResult:
  private final case class AcceptedResponse(ok: Boolean) derives MarcelCodec

  val ok: WebhookResult = WebhookResult(200, AcceptedResponse(ok = true).asJson)
  def permanent(errors: List[OperationError]): WebhookResult =
    WebhookResult(400, rejectedBody(errors))
  def retryable(errors: List[OperationError]): WebhookResult =
    WebhookResult(500, rejectedBody(errors))

  // Webhook providers read English refusal text regardless of app locale.
  private def rejectedBody(errors: List[OperationError]): Json =
    OperationRejectedBody.of(errors, Messages.source).asJson

// Verify first; Left is durable rejection, while throws are retried.
// Drafts bypass actor rules; async work still needs bounded write scope.
abstract class WebhookHandler[-S, -Ports](nameRaw: String):
  val name: WebhookName = WebhookName(nameRaw)

  // Keep empty unless this webhook needs specific durable write namespaces.
  def asyncWriteScope: AsyncWriteScope = AsyncWriteScope.none

  def verify: WebhookVerifier

  def challenge: WebhookChallenge = WebhookChallenge.none

  def dedupeKey(req: WebhookRequest): Option[String] = None

  def handle(req: WebhookRequest, ports: Ports)(using
      db: TypedDb[S]
  ): Either[OperationError, List[EventDraft]]

  // A reused dedupe key with another body always returns a fixed 409.
  def rejected(errors: List[OperationError]): WebhookResult = WebhookResult.permanent(errors)

  def accepted: WebhookResult = WebhookResult.ok

  // A webhook evaluation may be discarded before it commits.
  protected given readEffectCapability: marcel.effects.ReadEffect =
    marcel.effects.ReadEffect.grant

  final def handleOn(
      db: TypedDb[Any],
      req: WebhookRequest,
      ports: Ports
  ): Either[List[OperationError], List[EventDraft]] =
    given TypedDb[S] = db.as[S]
    handle(req, ports).left.map(List(_))

final case class UnknownWebhookError(webhook: WebhookName)
    extends RuntimeException(s"unknown webhook: ${webhook.value}")
