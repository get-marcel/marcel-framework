package marcel.webhooks

import marcel.boot.*
import marcel.codec.*
import marcel.schema.*

private final case class SlackEnvelope(`type`: String) derives MarcelCodec
private final case class SlackChallengePayload(challenge: String) derives MarcelCodec

// Keep challenge failure details out of HTTP bodies to avoid token oracles.
// Rejected credentials and malformed handshakes map to different HTTP statuses.
enum WebhookChallengeOutcome:
  case NotAChallenge
  case Answer(body: String)
  case Rejected(detail: String)
  case Malformed(detail: String)
  case MissingSecret(secretName: String)

enum WebhookChallenge:
  case NoChallenge

  // Meta's unsigned GET uses a constant-time token check.
  case MetaHub(verifyToken: Secret)

  // The route must verify Slack's signature before answering this POST.
  case SlackUrlVerification

object WebhookChallenge:

  val none: WebhookChallenge = NoChallenge

  def metaHub(verifyToken: Secret): WebhookChallenge = MetaHub(verifyToken)

  val slackUrlVerification: WebhookChallenge = SlackUrlVerification

  private val HubMode = "hub.mode"
  private val HubVerifyToken = "hub.verify_token"
  private val HubChallenge = "hub.challenge"
  private val SubscribeMode = "subscribe"

  private val SlackUrlVerificationType = "url_verification"
  private val SlackChallengeField = "challenge"

  // Unmatched GETs stay 404, so handshake configuration is not exposed.
  // Meta's unsigned handshake must be checked before signature verification.
  def answerGet(challenge: WebhookChallenge, req: WebhookRequest): WebhookChallengeOutcome =
    challenge match
      case NoChallenge | SlackUrlVerification => WebhookChallengeOutcome.NotAChallenge
      case MetaHub(verifyToken) =>
        val hubParams =
          for
            mode <- req.query.get(HubMode)
            presentedToken <- req.query.get(HubVerifyToken)
            challengeValue <- req.query.get(HubChallenge)
            if mode == SubscribeMode
          yield (presentedToken, challengeValue)
        hubParams match
          case None => WebhookChallengeOutcome.NotAChallenge
          case Some((presentedToken, challengeValue)) =>
            verifyToken.value match
              // Blank tokens would match trivially; report misconfiguration.
              case Left(_) => WebhookChallengeOutcome.MissingSecret(verifyToken.name)
              case Right(expected) if expected.isEmpty =>
                WebhookChallengeOutcome.MissingSecret(verifyToken.name)
              case Right(expected) =>
                if ConstantTime.equalUtf8(presentedToken, expected) then
                  WebhookChallengeOutcome.Answer(challengeValue)
                else WebhookChallengeOutcome.Rejected(s"$HubVerifyToken mismatch")

  // Verify Slack's signature before answering this POST.
  def answerPost(challenge: WebhookChallenge, req: WebhookRequest): WebhookChallengeOutcome =
    challenge match
      case NoChallenge | MetaHub(_) => WebhookChallengeOutcome.NotAChallenge
      case SlackUrlVerification =>
        val payload = req.bodyJson.toOption
        val isUrlVerification = payload
          .flatMap(_.as[SlackEnvelope].toOption)
          .exists(_.`type` == SlackUrlVerificationType)
        if !isUrlVerification then WebhookChallengeOutcome.NotAChallenge
        else
          payload
            .flatMap(_.as[SlackChallengePayload].toOption)
            .map(_.challenge)
            .filter(_.nonEmpty) match
            case Some(challengeValue) => WebhookChallengeOutcome.Answer(challengeValue)
            case None =>
              // Authenticated malformed challenges are not unauthorized.
              WebhookChallengeOutcome.Malformed(
                s"$SlackUrlVerificationType payload without a $SlackChallengeField value"
              )

  def schemaHandshake(challenge: WebhookChallenge): SchemaWebhookHandshake =
    challenge match
      case NoChallenge => SchemaWebhookHandshake.NoHandshake
      case MetaHub(_) => SchemaWebhookHandshake.MetaHub
      case SlackUrlVerification => SchemaWebhookHandshake.SlackUrlVerification

  def canAnswerGet(challenge: WebhookChallenge): Boolean =
    challenge match
      case MetaHub(_) => true
      case NoChallenge | SlackUrlVerification => false
