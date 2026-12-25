package marcel.llm

import io.circe.Decoder
import io.circe.parser.decode
import marcel.boot.Secret
import marcel.effects.PortFailure
import sttp.ai.claude.ClaudeClientImpl
import sttp.ai.claude.config.ClaudeConfig
import sttp.ai.claude.models.{ContentBlock, Effort, OutputFormat, Message as ClaudeMessage}
import sttp.ai.claude.requests.MessageRequest
import sttp.ai.core.error.AIException
import sttp.ai.openai.OpenAI
import sttp.ai.openai.requests.completions.chat.ChatRequestBody.{
  ChatBody,
  ChatCompletionModel,
  ReasoningEffort,
  ResponseFormat
}
import sttp.ai.openai.requests.completions.chat.message.{Content, Message as OpenAiMessage}
import sttp.apispec.Schema as JsonSchema
import sttp.client4.{
  DefaultSyncBackend,
  Request,
  ResponseException,
  SttpClientException,
  SyncBackend
}
import sttp.model.ResponseMetadata
import sttp.tapir.docs.apispec.schema.TapirSchemaToJsonSchema

import scala.concurrent.duration.*
import scala.util.control.NonFatal

/** A model at one provider, named by the provider's model ID. */
enum LlmModel:
  case OpenAi(name: String)
  case Anthropic(name: String)

/** How much the model reasons before it answers. `ModelDefault` sends no effort, for a model that
  * does not accept one.
  */
enum LlmEffort:
  case Low, Medium, High, ModelDefault

/** One earlier turn of a conversation, oldest first. */
enum LlmTurn:
  case User(text: String)
  case Assistant(text: String)

/** Calls one model. A structured answer goes through the provider's native structured output
  * (Anthropic `output_config.format`, OpenAI strict `json_schema`), so the model can only write
  * JSON of the requested type. The client never sends a temperature and reads the API key from
  * `apiKey` at each call. It retries, up to three times, only a request the provider provably did
  * not process (a rate limit or a refused connection), so a call sends at most one request the
  * provider may have answered. A rate limit waits as long as the provider's `retry-after-ms` or
  * `retry-after` asks, and the call gives up at once when that exceeds 10 seconds.
  *
  * Call it only from a `_!` method of a port's Live class (`llms` skill): a handler that calls it
  * directly fails the publish gate.
  */
final class LlmClient private[llm] (
    model: LlmModel,
    effort: LlmEffort,
    maxOutputTokens: Int,
    timeout: FiniteDuration,
    retries: LlmRetries,
    apiKey: () => Option[String],
    newBackend: () => SyncBackend
):

  private lazy val backend: SyncBackend = newBackend()

  /** Asks for an answer of type `T`. `prompt` is the newest user message; `history` holds the
    * earlier turns, oldest first.
    */
  def generate[T](instructions: String, prompt: String, history: List[LlmTurn] = Nil)(using
      output: LlmOutput[T]
  ): Either[PortFailure[LlmError], T] =
    val schema = TapirSchemaToJsonSchema(output.schema, markOptionsAsNullable = false)
    ask(instructions, prompt, history, Some(schema)).flatMap(answer =>
      decode[T](answer)(using output.decoder).left.map(error =>
        PortFailure.Known(LlmError.InvalidOutput(error.getMessage, answer.take(500)))
      )
    )

  /** Asks for a plain-text answer, such as a chat reply. */
  def complete(
      instructions: String,
      prompt: String,
      history: List[LlmTurn] = Nil
  ): Either[PortFailure[LlmError], String] =
    ask(instructions, prompt, history, None)

  private def ask(
      instructions: String,
      prompt: String,
      history: List[LlmTurn],
      schema: Option[JsonSchema]
  ): Either[PortFailure[LlmError], String] =
    apiKey()
      .filter(_.nonEmpty)
      .toRight(PortFailure.Known(LlmError.MissingApiKey))
      .flatMap(key =>
        model match
          case LlmModel.Anthropic(name) =>
            send(anthropicRequest(key, name, instructions, prompt, history, schema))
              .flatMap(response =>
                val text = response.content.collect { case ContentBlock.Text(value, _, _) =>
                  value
                }.mkString
                response.stopReason match
                  case Some("refusal") =>
                    Left(PortFailure.Known(LlmError.Refused(Some(text).filter(_.nonEmpty))))
                  case Some("max_tokens" | "model_context_window_exceeded") =>
                    Left(PortFailure.Known(LlmError.Truncated))
                  case _ => Right(text)
              )
          case LlmModel.OpenAi(name) =>
            send(openAiRequest(key, name, instructions, prompt, history, schema))
              .flatMap(response =>
                response.choices.headOption match
                  case None => Left(PortFailure.OutcomeUnknown("OpenAI answered with no choice"))
                  case Some(choice) =>
                    (choice.message.refusal, choice.finishReason) match
                      case (Some(reason), _) =>
                        Left(PortFailure.Known(LlmError.Refused(Some(reason))))
                      case (None, "length") => Left(PortFailure.Known(LlmError.Truncated))
                      case (None, "content_filter") =>
                        Left(PortFailure.Known(LlmError.Refused(None)))
                      case (None, _) => Right(choice.message.content)
              )
      )

  private def anthropicRequest(
      key: String,
      name: String,
      instructions: String,
      prompt: String,
      history: List[LlmTurn],
      schema: Option[JsonSchema]
  ) =
    val turns = history.map:
      case LlmTurn.User(text) => ClaudeMessage.user(text)
      case LlmTurn.Assistant(text) => ClaudeMessage.assistant(text)
    val plain = MessageRequest
      .withSystem(name, instructions, turns :+ ClaudeMessage.user(prompt), maxOutputTokens)
    val request = effort match
      case LlmEffort.Low => plain.withEffort(Effort.Low)
      case LlmEffort.Medium => plain.withEffort(Effort.Medium)
      case LlmEffort.High => plain.withEffort(Effort.High)
      case LlmEffort.ModelDefault => plain
    val config = ClaudeConfig(apiKey = key, timeout = timeout, maxRetries = 0)
    ClaudeClientImpl(config).createMessage(
      schema.fold(request)(json => request.withStructuredOutput(OutputFormat.JsonSchema(json)))
    )

  private def openAiRequest(
      key: String,
      name: String,
      instructions: String,
      prompt: String,
      history: List[LlmTurn],
      schema: Option[JsonSchema]
  ) =
    val turns = history.map:
      case LlmTurn.User(text) => OpenAiMessage.User(Content.TextContent(text))
      case LlmTurn.Assistant(text) => OpenAiMessage.Assistant(text)
    val reasoningEffort = effort match
      case LlmEffort.Low => Some(ReasoningEffort.Low)
      case LlmEffort.Medium => Some(ReasoningEffort.Medium)
      case LlmEffort.High => Some(ReasoningEffort.High)
      case LlmEffort.ModelDefault => None
    val body = ChatBody(
      messages = (OpenAiMessage.System(instructions) +: turns) :+
        OpenAiMessage.User(Content.TextContent(prompt)),
      model = ChatCompletionModel.CustomChatCompletionModel(name),
      maxCompletionTokens = Some(maxOutputTokens),
      reasoningEffort = reasoningEffort,
      responseFormat = schema.map(json =>
        ResponseFormat.JsonSchema("result", strict = Some(true), schema = Some(json), None)
      )
    )
    new OpenAI(key, timeout = timeout).createChatCompletion(body)

  private def send[E <: AIException, A](
      request: => Request[Either[E, A]]
  ): Either[PortFailure[LlmError], A] =
    val built =
      try Right(request)
      catch case refused: AIException => Left(PortFailure.Known(LlmClient.rejection(refused, None)))
    built.flatMap(request => sendRetrying(request, attempt = 0))

  private def sendRetrying[E <: AIException, A](
      request: Request[Either[E, A]],
      attempt: Int
  ): Either[PortFailure[LlmError], A] =
    val (sent, requestedWait) =
      try
        request.send(backend).body match
          case Right(answer) => (Right(answer), None)
          case Left(error) => (Left(LlmClient.failure(error)), LlmClient.retryAfter(error))
      catch
        case notSent: SttpClientException.ConnectException =>
          (Left(PortFailure.NotSent(LlmClient.describe(notSent))), None)
        case NonFatal(failure) =>
          (Left(PortFailure.OutcomeUnknown(LlmClient.describe(failure))), None)
    sent match
      case Left(PortFailure.NotSent(_)) =>
        retries
          .waitBefore(attempt, requestedWait)
          .fold(sent): wait =>
            retries.pause(wait)
            sendRetrying(request, attempt + 1)
      case other => other

/** When a request the provider did not process is sent again: at most `maxRetries` times, after the
  * wait the provider asked for or else `backoff(attempt)`, and never after a wait over `maxWait`.
  */
private[llm] final case class LlmRetries(
    maxRetries: Int,
    backoff: Int => FiniteDuration,
    maxWait: FiniteDuration,
    pause: FiniteDuration => Unit
):
  def waitBefore(attempt: Int, requested: Option[FiniteDuration]): Option[FiniteDuration] =
    val wait = requested.getOrElse(backoff(attempt))
    Option.when(attempt < maxRetries && wait <= maxWait)(wait)

object LlmClient:

  /** A client for `model` that reads its API key from `apiKey`, such as `AppSecrets.openAiKey`.
    * `maxOutputTokens` bounds the answer, reasoning included.
    */
  def apply(
      model: LlmModel,
      apiKey: Secret,
      effort: LlmEffort = LlmEffort.Medium,
      maxOutputTokens: Int = 16000,
      timeout: FiniteDuration = 2.minutes
  ): LlmClient =
    new LlmClient(
      model,
      effort,
      maxOutputTokens,
      timeout,
      LlmRetries(
        maxRetries = 3,
        backoff = attempt => (1 << attempt).seconds,
        maxWait = 10.seconds,
        pause = wait => Thread.sleep(wait.toMillis)
      ),
      apiKey = () => apiKey.value.toOption,
      newBackend = () => DefaultSyncBackend()
    )

  private final case class ProviderErrorDetail(
      `type`: Option[String],
      code: Option[String],
      message: Option[String]
  ) derives Decoder

  private final case class ProviderErrorBody(error: ProviderErrorDetail) derives Decoder

  private def errorResponse(error: AIException): Option[(ResponseMetadata, String)] =
    Option(error.cause).map:
      case ResponseException.UnexpectedStatusCode(body, response) => (response, body)
      case ResponseException.DeserializationException(body, _, response) => (response, body)

  private def failure(error: AIException): PortFailure[LlmError] =
    errorResponse(error).fold(PortFailure.OutcomeUnknown(describe(error))): (response, body) =>
      val detail = s"HTTP ${response.code.code}: ${body.take(500)}"
      val rejected = rejection(error, Some(body))
      response.code.code match
        case 401 => PortFailure.Known(LlmError.InvalidApiKey)
        case 429 if rejected.code == "insufficient_quota" => PortFailure.Known(rejected)
        case 429 => PortFailure.NotSent(detail)
        case 408 | 409 => PortFailure.OutcomeUnknown(detail)
        case code if code >= 500 || code < 400 => PortFailure.OutcomeUnknown(detail)
        case _ => PortFailure.Known(rejected)

  private def retryAfter(error: AIException): Option[FiniteDuration] =
    errorResponse(error).flatMap: (response, _) =>
      def requested(header: String, millisPerUnit: Double) = response
        .header(header)
        .flatMap(_.toDoubleOption)
        .filter(_ >= 0)
        .map(amount => math.min(amount * millisPerUnit, Long.MaxValue / 1e6).toLong.millis)
      requested("retry-after-ms", 1).orElse(requested("retry-after", 1000))

  private def rejection(error: AIException, body: Option[String]): LlmError.Rejected =
    val parsed = body.flatMap(decode[ProviderErrorBody](_).toOption).map(_.error)
    LlmError.Rejected(
      code = parsed
        .flatMap(detail => detail.code.orElse(detail.`type`))
        .orElse(error.code)
        .orElse(error.`type`)
        .getOrElse(error.getClass.getSimpleName),
      message = parsed.flatMap(_.message).orElse(error.message).getOrElse("")
    )

  private def describe(thrown: Throwable): String =
    val reported = thrown match
      case sending: SttpClientException => Option(sending.getCause).getOrElse(sending)
      case other => other
    s"${reported.getClass.getSimpleName}: ${Option(reported.getMessage).getOrElse("")}"
