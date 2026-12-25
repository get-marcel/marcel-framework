package marcel.cli.i18n

import cats.data.NonEmptyList
import io.circe.{Decoder, Encoder, Json}
import io.circe.derivation.{Configuration, ConfiguredDecoder}
import io.circe.syntax.*
import marcel.cli.env.*
import marcel.i18n.Locale

import scala.collection.immutable.ListMap

final case class I18nEnv(apiKey: String, model: String, baseUrl: String)

object I18nEnv:
  val DefaultModel = "claude-sonnet-5"
  val DefaultBaseUrl = "https://api.anthropic.com"

  def fromEnvironment(read: CliEnv.Read = CliEnv.fromProcess): Either[TranslationFailure, I18nEnv] =
    CliEnv.anthropicApiKey(read) match
      case None => Left(TranslationFailure.NotConfigured("ANTHROPIC_API_KEY is not set"))
      case Some(apiKey) =>
        Right(
          I18nEnv(
            apiKey = apiKey,
            model = CliEnv.i18nModel(read).getOrElse(DefaultModel),
            baseUrl = CliEnv.i18nBaseUrl(read).getOrElse(DefaultBaseUrl)
          )
        )

private[cli] opaque type TranslationToken = String

private[cli] object TranslationToken:
  def requestLocal(index: Int): TranslationToken = f"item-$index%04d"
  def fromWire(value: String): TranslationToken = value

  extension (token: TranslationToken) def value: String = token

private[cli] final case class TokenizedTranslationWork(
    token: TranslationToken,
    kind: TranslationKind
)

private[cli] final case class TranslationRequest(
    locale: Locale,
    items: List[TokenizedTranslationWork],
    glossary: Glossary
)

private[cli] object TranslationRequest:
  def build[Identity](
      work: List[TranslationWork[Identity]],
      glossary: Glossary,
      locale: Locale
  ): (TranslationRequest, Map[TranslationToken, Identity]) =
    val tokenized = work.zipWithIndex.map { (pending, index) =>
      val token = TranslationToken.requestLocal(index)
      TokenizedTranslationWork(token, pending.kind) -> (token -> pending.identity)
    }
    (
      TranslationRequest(locale, tokenized.map(_._1), glossary),
      tokenized.map(_._2).toMap
    )

  def systemPrompt(locale: Locale): String =
    s"""You translate an application's user-visible copy and its product specification text from English into
       |${languageName(locale)}, for end users who are not programmers.
       |
       |Rules:
       |- Write natural, idiomatic ${languageName(locale)} — translate the meaning, not the words.
       |- Keep every {placeholder} EXACTLY as written, same spelling, same braces. Never add or drop one.
       |- A {placeholder} holds data (a name, a number, a date, a money amount), never a word.
       |  Write the words around it in their final form; never contract or inflect them to agree
       |  with its value.
       |- Keep product, brand and proper names untranslated.
       |- Respect the glossary: a term already translated there keeps that translation.
       |- An enum label must agree in gender and number with the noun its enum names (given as context).
       |- Keep UI copy short — a button label stays a button label.
       |- For a plural item, return both the "one" and the "other" form.
       |- Preserve leading/trailing punctuation and capitalisation style of the source.
       |
       |Return every item, keyed by the "key" you were given.""".stripMargin

  private def languageName(locale: Locale): String = locale match
    case Locale.PtBr => "Brazilian Portuguese (pt-BR)"
    case Locale.En => "English"

  val ToolName = "record_translations"

  private val ToolDescription = "Record the translation of every item you were given."

  private val MaxOutputTokens = 8192

  val toolSchema: SchemaNode =
    SchemaNode.ObjectOf(
      ListMap(
        "translations" -> SchemaNode.ArrayOf(
          SchemaNode.ObjectOf(
            ListMap(
              "key" -> SchemaNode.Text,
              "text" -> SchemaNode.Text,
              "one" -> SchemaNode.Text,
              "other" -> SchemaNode.Text
            ),
            required = List("key")
          )
        )
      ),
      required = List("translations")
    )

  /** Force structured tool output so prose cannot fill the catalog. */
  def messagesRequest(request: TranslationRequest, model: String): MessagesRequest =
    MessagesRequest(
      model = model,
      maxTokens = MaxOutputTokens,
      system = systemPrompt(request.locale),
      tools = List(ToolDefinition(ToolName, ToolDescription, toolSchema)),
      toolChoice = ToolChoice(ToolName),
      messages = List(UserMessage(promptJson(request).noSpaces))
    )

  private def promptJson(request: TranslationRequest): Json =
    Json.obj(
      "glossary" -> Json.fromFields(
        request.glossary.terms.map((term, translation) => term -> translation.asJson)
      ),
      "items" -> Json.fromValues(request.items.map(itemJson))
    )

  private def itemJson(work: TokenizedTranslationWork): Json =
    val kind = work.kind
    Json.fromFields(
      List(
        "key" -> work.token.value.asJson,
        "kind" -> kind.wire.asJson,
        "english" -> kind.englishSource.asJson,
        "context" -> kind.description.asJson,
        "placeholders" -> kind.placeholders.toList.sorted.asJson
      ) ++ kind.englishOther.map(other => "englishOther" -> other.asJson)
    )

private[cli] enum SchemaNode:
  case Text
  case ArrayOf(items: SchemaNode)

  /** Admits only the listed properties, in their order. */
  case ObjectOf(properties: ListMap[String, SchemaNode], required: List[String])

private[cli] object SchemaNode:
  given Encoder[SchemaNode] = Encoder.instance(encode)

  private def encode(node: SchemaNode): Json = node match
    case Text => Json.obj("type" -> "string".asJson)
    case ArrayOf(items) => Json.obj("type" -> "array".asJson, "items" -> encode(items))
    case ObjectOf(properties, required) =>
      Json.obj(
        "type" -> "object".asJson,
        "properties" -> Json.fromFields(
          properties.map((name, property) => name -> encode(property))
        ),
        "required" -> required.asJson,
        "additionalProperties" -> false.asJson
      )

private[cli] final case class MessagesRequest(
    model: String,
    maxTokens: Int,
    system: String,
    tools: List[ToolDefinition],
    toolChoice: ToolChoice,
    messages: List[UserMessage]
)

private[cli] object MessagesRequest:
  given Encoder[MessagesRequest] =
    Encoder.forProduct6("model", "max_tokens", "system", "tools", "tool_choice", "messages")(
      request =>
        (
          request.model,
          request.maxTokens,
          request.system,
          request.tools,
          request.toolChoice,
          request.messages
        )
    )

private[cli] final case class ToolDefinition(
    name: String,
    description: String,
    inputSchema: SchemaNode
)

private[cli] object ToolDefinition:
  given Encoder[ToolDefinition] =
    Encoder.forProduct3("name", "description", "input_schema")(tool =>
      (tool.name, tool.description, tool.inputSchema)
    )

/** Forces the model to answer through the named tool. */
private[cli] final case class ToolChoice(name: String)

private[cli] object ToolChoice:
  given Encoder[ToolChoice] =
    Encoder.forProduct2("type", "name")(choice => ("tool", choice.name))

private[cli] final case class UserMessage(content: String)

private[cli] object UserMessage:
  given Encoder[UserMessage] =
    Encoder.forProduct2("role", "content")(message => ("user", message.content))

/** Truncated responses carry no values; the batch is split and retried. */
private[cli] enum TranslationAnswer:
  case Complete(translations: List[TokenizedTranslation])
  case Truncated

private[cli] final case class TokenizedTranslation(
    token: TranslationToken,
    value: TranslatedValue
)

/** Reject unexpected response shapes instead of catalog prose. */
private[cli] object TranslationResponse:
  val TruncatedStopReason = "max_tokens"

  private val Source = "the translator's response"

  private final case class ResponseEnvelope(stopReason: Option[String])
  private object ResponseEnvelope:
    private given Configuration = Configuration.default.withSnakeCaseMemberNames
    given Decoder[ResponseEnvelope] = ConfiguredDecoder.derived

  private final case class ApiResponse(content: List[ContentBlock]) derives Decoder
  private enum ContentBlock:
    case TranslationTool(input: ToolInput)
    case Other

  private object ContentBlock:
    private final case class BlockEnvelope(`type`: String, name: Option[String]) derives Decoder

    given Decoder[ContentBlock] = Decoder.instance { cursor =>
      cursor.as[BlockEnvelope].flatMap {
        case BlockEnvelope("tool_use", Some(TranslationRequest.ToolName)) =>
          cursor.get[ToolInput]("input").map(TranslationTool(_))
        case _ => Right(Other)
      }
    }

  private final case class ToolInput(translations: List[WireTranslation]) derives Decoder
  private final case class WireTranslation(key: String, value: TranslatedValue)
  private object WireTranslation:
    private final case class Fields(
        key: String,
        text: Option[String],
        one: Option[String],
        other: Option[String]
    ) derives Decoder

    given Decoder[WireTranslation] = Decoder[Fields].emap { fields =>
      val value = (fields.text, fields.one, fields.other) match
        case (_, Some(one), Some(other)) => Right(TranslatedValue.Plural(one, other, zero = None))
        case (Some(text), _, _) => Right(TranslatedValue.Text(text))
        case _ =>
          Left(s"'${fields.key}' has neither a 'text' nor both plural forms ('one' and 'other')")
      value.map(WireTranslation(fields.key, _))
    }

  def parse(raw: String): Either[I18nFailure, TranslationAnswer] =
    for
      json <- io.circe.parser
        .parse(raw)
        .left
        .map(failure => I18nFailure.MalformedJson(Source, failure.message))
      envelope <- json.as[ResponseEnvelope].left.map(failure => shape(failure.getMessage))
      isTruncated = envelope.stopReason.contains(TruncatedStopReason)
      answer <-
        if isTruncated then Right(TranslationAnswer.Truncated)
        else parseContent(json)
    yield answer

  private def shape(detail: String): I18nFailure = I18nFailure.UnexpectedShape(Source, detail)

  private def parseContent(json: Json): Either[I18nFailure, TranslationAnswer] =
    for
      response <- json.as[ApiResponse].left.map(failure => shape(failure.getMessage))
      toolInput <- response.content
        .collectFirst { case ContentBlock.TranslationTool(input) => input }
        .toRight(shape(s"no '${TranslationRequest.ToolName}' tool call"))
      translations = toolInput.translations.map(entry =>
        TokenizedTranslation(TranslationToken.fromWire(entry.key), entry.value)
      )
    yield TranslationAnswer.Complete(translations)

/** Retry transient failures, split truncations, stop on fatal errors. */
final class AnthropicTranslationProvider[GroupIdentity, Identity](
    env: I18nEnv,
    transport: HttpTransport,
    attempts: Int = 3,
    sleep: Long => Unit = millis => Thread.sleep(millis)
) extends TranslationProvider[GroupIdentity, Identity]:

  def run(
      groups: List[TranslationGroup[GroupIdentity, Identity]],
      glossary: Glossary,
      locale: Locale
  ): TranslationRunResult[GroupIdentity, Identity] =
    TranslationRunResult(runGroups(groups, glossary, locale))

  private def runGroups(
      groups: List[TranslationGroup[GroupIdentity, Identity]],
      glossary: Glossary,
      locale: Locale
  ): List[TranslationGroupResult[GroupIdentity, Identity]] =
    groups match
      case Nil => Nil
      case group :: remainingGroups =>
        val result = runGroup(group, glossary, locale)
        result :: result.failures
          .find(shouldStopRun)
          .fold(
            runGroups(remainingGroups, glossary, locale)
          )(fatalFailure =>
            remainingGroups.map(remainingGroup =>
              TranslationGroupResult(remainingGroup.groupIdentity, Map.empty, List(fatalFailure))
            )
          )

  private def runGroup(
      group: TranslationGroup[GroupIdentity, Identity],
      glossary: Glossary,
      locale: Locale
  ): TranslationGroupResult[GroupIdentity, Identity] =
    def runBatches(
        batches: List[List[TranslationWork[Identity]]],
        result: TranslationBatchResult[Identity]
    ): TranslationBatchResult[Identity] =
      batches match
        case Nil => result
        case batch :: remainingBatches =>
          val next = result ++ attempt(batch, glossary, locale, 1)
          if next.failures.exists(shouldStopRun) then next
          else runBatches(remainingBatches, next)

    val result = runBatches(
      AnthropicTranslationProvider.batches(group.work.toList),
      TranslationBatchResult.empty
    )
    TranslationGroupResult(group.groupIdentity, result.translations, result.failures)

  private def attempt(
      work: List[TranslationWork[Identity]],
      glossary: Glossary,
      locale: Locale,
      attemptNumber: Int
  ): TranslationBatchResult[Identity] =
    send(work, glossary, locale) match
      case Right(None) => splitAndRetry(work, glossary, locale)
      case Right(Some(translations)) => TranslationBatchResult(translations, Nil)
      case Left(failure) if isRetryable(failure) && attemptNumber < attempts =>
        sleep(backoffMillis(attemptNumber))
        attempt(work, glossary, locale, attemptNumber + 1)
      case Left(failure) => TranslationBatchResult(Map.empty, List(failure))

  /** Split requests receive independent retry budgets. */
  private def splitAndRetry(
      work: List[TranslationWork[Identity]],
      glossary: Glossary,
      locale: Locale
  ): TranslationBatchResult[Identity] =
    if work.sizeIs <= 1 then
      TranslationBatchResult(
        Map.empty,
        List(
          TranslationFailure.BadResponse(
            "the model ran out of output budget on a single item"
          )
        )
      )
    else
      val (first, second) = work.splitAt(work.size / 2)
      val left = attempt(first, glossary, locale, 1)
      if left.failures.exists(shouldStopRun) then left
      else left ++ attempt(second, glossary, locale, 1)

  private def backoffMillis(attemptNumber: Int): Long = 500L * math.pow(2, attemptNumber - 1).toLong

  private def send(
      work: List[TranslationWork[Identity]],
      glossary: Glossary,
      locale: Locale
  ): Either[TranslationFailure, Option[Map[Identity, TranslatedValue]]] =
    val (request, identitiesByToken) = TranslationRequest.build(work, glossary, locale)
    transport.post(
      s"${env.baseUrl.stripSuffix("/")}/v1/messages",
      List(
        "content-type" -> "application/json",
        "x-api-key" -> env.apiKey,
        "anthropic-version" -> "2023-06-01"
      ),
      TranslationRequest.messagesRequest(request, env.model).asJson.noSpaces
    ) match
      case Left(failure) => Left(TranslationFailure.Transport(failure.render))
      case Right(answer) if answer.status / 100 == 2 =>
        TranslationResponse
          .parse(answer.body)
          .left
          .map(failure => TranslationFailure.BadResponse(failure.render))
          .flatMap {
            case TranslationAnswer.Truncated => Right(None)
            case TranslationAnswer.Complete(translations) =>
              correlate(identitiesByToken, translations).map(Some(_))
          }
      case Right(answer) => Left(statusFailure(answer))

  private def correlate(
      identitiesByToken: Map[TranslationToken, Identity],
      translations: List[TokenizedTranslation]
  ): Either[TranslationFailure, Map[Identity, TranslatedValue]] =
    val responseTokens = translations.map(_.token)
    val duplicateTokens = responseTokens
      .groupBy(identity)
      .collect { case (token, occurrences) if occurrences.sizeIs > 1 => token }
      .toList
      .sortBy(_.value)
    val unknownTokens =
      responseTokens.distinct.filterNot(identitiesByToken.contains).sortBy(_.value)
    val missingTokens =
      identitiesByToken.keySet.diff(responseTokens.toSet).toList.sortBy(_.value)
    duplicateTokens match
      case first :: rest =>
        Left(
          TranslationFailure.DuplicateResponseTokens(
            NonEmptyList(first.value, rest.map(_.value))
          )
        )
      case Nil =>
        unknownTokens match
          case first :: rest =>
            Left(
              TranslationFailure.UnknownResponseTokens(
                NonEmptyList(first.value, rest.map(_.value))
              )
            )
          case Nil =>
            missingTokens match
              case first :: rest =>
                Left(
                  TranslationFailure.MissingResponseTokens(
                    NonEmptyList(first.value, rest.map(_.value))
                  )
                )
              case Nil =>
                Right(
                  translations
                    .map(translation => identitiesByToken(translation.token) -> translation.value)
                    .toMap
                )

  private def shouldStopRun(failure: TranslationFailure): Boolean = failure match
    case TranslationFailure.NotConfigured(_) | TranslationFailure.Unauthorized(_) => true
    case _ => false

  private def isRetryable(failure: TranslationFailure): Boolean = failure match
    case TranslationFailure.RateLimited(_) | TranslationFailure.Transport(_) => true
    case _ => false

  private def statusFailure(answer: HttpAnswer): TranslationFailure =
    val detail = s"HTTP ${answer.status}: ${answer.body.take(400)}"
    answer.status match
      case 401 | 403 => TranslationFailure.Unauthorized(detail)
      case 429 => TranslationFailure.RateLimited(detail)
      case status if status / 100 == 5 => TranslationFailure.Transport(detail)
      case _ => TranslationFailure.Rejected(detail)

object AnthropicTranslationProvider:
  private[cli] val BatchSize = 100
  private[cli] val BatchCharBudget = 6000

  private[cli] def batches[Identity](
      work: List[TranslationWork[Identity]]
  ): List[List[TranslationWork[Identity]]] =
    work
      .foldLeft(List.empty[List[TranslationWork[Identity]]]) { (built, item) =>
        built match
          case current :: rest
              if current.sizeIs < BatchSize &&
                current.map(_.sourceLength).sum + item.sourceLength <= BatchCharBudget =>
            (current :+ item) :: rest
          case _ => List(item) :: built
      }
      .reverse

private final case class TranslationBatchResult[Identity](
    translations: Map[Identity, TranslatedValue],
    failures: List[TranslationFailure]
):
  def ++(other: TranslationBatchResult[Identity]): TranslationBatchResult[Identity] =
    TranslationBatchResult(
      translations ++ other.translations,
      failures ++ other.failures
    )

private object TranslationBatchResult:
  def empty[Identity]: TranslationBatchResult[Identity] = TranslationBatchResult(Map.empty, Nil)
