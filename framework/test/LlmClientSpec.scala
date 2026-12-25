package marcel.llm

import cats.data.NonEmptyList
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.effects.PortFailure
import munit.FunSuite
import sttp.client4.testing.{ResponseStub, SyncBackendStub}
import sttp.client4.{StringBody, SyncBackend}
import sttp.model.{Header, StatusCode}

import java.time.Instant
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.duration.*

class LlmClientSpec extends FunSuite:
  import LlmClientSpec.*

  private val fractions = Topic("fractions", Instant.EPOCH)

  private val sessionTopics = NonEmptyList.of(fractions, Topic("geometry", Instant.EPOCH))

  private def exercisesOutput: LlmOutput[Exercises] =
    val topics = LlmChoices(sessionTopics)(_.name)
    import topics.given
    LlmOutput.derived[Exercises]

  private def reviewOutput: LlmOutput[Review] =
    val topics = LlmChoices(sessionTopics)(_.name)
    import topics.given
    LlmOutput.derived[Review]

  private val exercisesJson =
    """{"exercises":[{"title":"Slice the pizza","topics":["fractions"],"hint":null,"level":"Easy"}]}"""

  private val expectedExercises = Exercises(
    List(Exercise("Slice the pizza", List(fractions), None, Level.Easy))
  )

  test("an Anthropic call sends the schema as output_config.format and decodes the answer"):
    val provider = StubProvider(200, anthropicAnswer(exercisesJson, "end_turn"))
    val answer = provider
      .client(LlmModel.Anthropic("claude-haiku-5-5"))
      .generate[Exercises]("Write exercises.", "Two exercises, please.")(using exercisesOutput)
    assertEquals(answer, Right(expectedExercises))
    val sent = provider.sentBody
    assertEquals(sent.hcursor.get[String]("model"), Right("claude-haiku-5-5"))
    assertEquals(sent.hcursor.get[String]("system"), Right("Write exercises."))
    assertEquals(sent.hcursor.get[Int]("max_tokens"), Right(1000))
    assertEquals(sent.hcursor.downField("temperature").focus, None)
    assertEquals(sent.hcursor.downField("output_config").get[String]("effort"), Right("medium"))
    val format = sent.hcursor.downField("output_config").downField("format")
    assertEquals(format.get[String]("type"), Right("json_schema"))
    assertEquals(format.downField("schema").get[Boolean]("additionalProperties"), Right(false))
    val exercise = format.downField("schema").downField("$defs").downField("Exercise")
    assertEquals(
      exercise.get[List[String]]("required"),
      Right(List("title", "topics", "level"))
    )
    assertEquals(exercise.get[Boolean]("additionalProperties"), Right(false))
    assertEquals(
      exercise.downField("properties").downField("hint").focus,
      Some(Json.obj("type" -> "string".asJson))
    )
    assertEquals(
      exercise.downField("properties").downField("topics").downField("items").focus,
      Some(Json.obj("type" -> "string".asJson, "enum" -> List("fractions", "geometry").asJson))
    )
    assertEquals(
      exercise.downField("properties").downField("level").focus,
      Some(Json.obj("type" -> "string".asJson, "enum" -> List("Easy", "Hard").asJson))
    )
    assertEquals(
      exercise.downField("properties").downField("title").focus,
      Some(Json.obj("type" -> "string".asJson))
    )
    assertEquals(
      sent.hcursor.downField("messages").focus,
      Some(
        Json.arr(
          Json.obj(
            "role" -> "user".asJson,
            "content" -> Json.arr(
              Json.obj("type" -> "text".asJson, "text" -> "Two exercises, please.".asJson)
            )
          )
        )
      )
    )

  test("an OpenAI call sends a strict json_schema with reasoning effort and no temperature"):
    val provider = StubProvider(200, openAiAnswer(exercisesJson, "stop"))
    val answer = provider
      .client(LlmModel.OpenAi("gpt-6-luna"))
      .generate[Exercises]("Write exercises.", "Two exercises, please.")(using exercisesOutput)
    assertEquals(answer, Right(expectedExercises))
    val sent = provider.sentBody
    assertEquals(sent.hcursor.get[String]("model"), Right("gpt-6-luna"))
    assertEquals(sent.hcursor.get[String]("reasoning_effort"), Right("medium"))
    assertEquals(sent.hcursor.get[Int]("max_completion_tokens"), Right(1000))
    assertEquals(sent.hcursor.downField("temperature").focus, None)
    val format = sent.hcursor.downField("response_format")
    assertEquals(format.get[String]("type"), Right("json_schema"))
    assertEquals(format.downField("json_schema").get[Boolean]("strict"), Right(true))
    assertEquals(
      format.downField("json_schema").downField("schema").get[List[String]]("required"),
      Right(List("exercises"))
    )
    val exercise =
      format.downField("json_schema").downField("schema").downField("$defs").downField("Exercise")
    assertEquals(
      exercise.get[List[String]]("required"),
      Right(List("title", "topics", "hint", "level"))
    )
    assertEquals(exercise.get[Boolean]("additionalProperties"), Right(false))
    assertEquals(
      exercise.downField("properties").downField("hint").focus,
      Some(Json.obj("type" -> List("string", "null").asJson))
    )
    assertEquals(
      sent.hcursor
        .downField("messages")
        .as[List[Json]]
        .map(_.flatMap(_.hcursor.get[String]("role").toOption)),
      Right(List("system", "user"))
    )

  test("history turns precede the prompt, oldest first"):
    val provider = StubProvider(200, anthropicAnswer("Sure.", "end_turn"))
    val answer = provider
      .client(LlmModel.Anthropic("claude-haiku-5-5"))
      .complete(
        "Be brief.",
        "And now?",
        List(LlmTurn.User("Hi"), LlmTurn.Assistant("Hello"))
      )
    assertEquals(answer, Right("Sure."))
    assertEquals(
      provider.sentBody.hcursor
        .downField("messages")
        .as[List[Json]]
        .map(
          _.map(message =>
            (
              message.hcursor.get[String]("role").getOrElse(""),
              message.hcursor.downField("content").downArray.get[String]("text").getOrElse("")
            )
          )
        ),
      Right(List("user" -> "Hi", "assistant" -> "Hello", "user" -> "And now?"))
    )
    assertEquals(
      provider.sentBody.hcursor.downField("output_config").downField("format").focus,
      None
    )

  test("a plain OpenAI completion sends no response format and returns the text"):
    val provider = StubProvider(200, openAiAnswer("Hello **there**", "stop"))
    val answer = provider.client(LlmModel.OpenAi("gpt-6-luna")).complete("Be brief.", "Hi")
    assertEquals(answer, Right("Hello **there**"))
    assertEquals(provider.sentBody.hcursor.downField("response_format").focus, None)

  test("an answer outside a closed set is InvalidOutput naming the value"):
    val provider = StubProvider(
      200,
      openAiAnswer(
        """{"exercises":[{"title":"x","topics":["probability"],"hint":null,"level":"Easy"}]}""",
        "stop"
      )
    )
    val answer = provider
      .client(LlmModel.OpenAi("gpt-6-luna"))
      .generate[Exercises]("Write exercises.", "Go")(using exercisesOutput)
    answer match
      case Left(PortFailure.Known(LlmError.InvalidOutput(mismatch, answerExcerpt))) =>
        assert(mismatch.contains("'probability' is not one of fractions, geometry"), mismatch)
        assert(answerExcerpt.startsWith("{\"exercises\":[{\"title\":\"x\""), answerExcerpt)
      case other => fail(s"expected InvalidOutput, got $other")

  test("a missing List field is InvalidOutput, not an empty list"):
    val provider = StubProvider(
      200,
      anthropicAnswer("""{"exercises":[{"title":"x","hint":null,"level":"Hard"}]}""", "end_turn")
    )
    val answer = provider
      .client(LlmModel.Anthropic("claude-haiku-5-5"))
      .generate[Exercises]("Write exercises.", "Go")(using exercisesOutput)
    assertEquals(
      answer,
      Left(
        PortFailure.Known(
          LlmError.InvalidOutput(
            "DecodingFailure at .exercises[0].topics: Missing required field",
            """{"exercises":[{"title":"x","hint":null,"level":"Hard"}]}"""
          )
        )
      )
    )

  test("an optional enum or choice may be left out on Anthropic and decodes as None"):
    val provider = StubProvider(200, anthropicAnswer("""{"comment":"ok","score":4}""", "end_turn"))
    val answer = provider
      .client(LlmModel.Anthropic("claude-haiku-5-5"))
      .generate[Review]("Review.", "This")(using reviewOutput)
    assertEquals(answer, Right(Review("ok", 4, None, None)))
    val schema = provider.sentBody.hcursor
      .downField("output_config")
      .downField("format")
      .downField("schema")
    assertEquals(schema.get[List[String]]("required"), Right(List("comment", "score")))
    assertEquals(schema.get[Boolean]("additionalProperties"), Right(false))
    val properties = schema.downField("properties")
    assertEquals(
      properties.downField("score").focus,
      Some(Json.obj("type" -> "integer".asJson, "format" -> "int32".asJson))
    )
    assertEquals(
      properties.downField("level").focus,
      Some(Json.obj("type" -> "string".asJson, "enum" -> List("Easy", "Hard").asJson))
    )
    assertEquals(
      properties.downField("topic").focus,
      Some(Json.obj("type" -> "string".asJson, "enum" -> List("fractions", "geometry").asJson))
    )

  test("an optional enum or choice admits null in OpenAI strict mode and decodes as None"):
    val provider = StubProvider(
      200,
      openAiAnswer("""{"comment":"ok","score":4,"level":null,"topic":null}""", "stop")
    )
    val answer = provider
      .client(LlmModel.OpenAi("gpt-6-luna"))
      .generate[Review]("Review.", "This")(using reviewOutput)
    assertEquals(answer, Right(Review("ok", 4, None, None)))
    val schema = provider.sentBody.hcursor
      .downField("response_format")
      .downField("json_schema")
      .downField("schema")
    assertEquals(
      schema.get[List[String]]("required"),
      Right(List("comment", "score", "level", "topic"))
    )
    val properties = schema.downField("properties")
    assertEquals(
      properties.downField("level").focus,
      Some(
        Json.obj(
          "type" -> List("string", "null").asJson,
          "enum" -> Json.arr("Easy".asJson, "Hard".asJson, Json.Null)
        )
      )
    )
    assertEquals(
      properties.downField("topic").focus,
      Some(
        Json.obj(
          "type" -> List("string", "null").asJson,
          "enum" -> Json.arr("fractions".asJson, "geometry".asJson, Json.Null)
        )
      )
    )

  test("a derived output reads a case class through its companion"):
    val provider = StubProvider(200, openAiAnswer("""{"text":"ok","score":3}""", "stop"))
    assertEquals(
      provider.client(LlmModel.OpenAi("gpt-6-luna")).generate[Verdict]("Judge.", "This"),
      Right(Verdict("ok", 3))
    )

  test("refusals and truncation are their own errors"):
    val anthropic = LlmModel.Anthropic("claude-haiku-5-5")
    val openAi = LlmModel.OpenAi("gpt-6-luna")
    val cases: List[(LlmModel, String, LlmError)] = List(
      (
        anthropic,
        anthropicAnswer("I can't help.", "refusal"),
        LlmError.Refused(Some("I can't help."))
      ),
      (anthropic, anthropicAnswer("", "refusal"), LlmError.Refused(None)),
      (anthropic, anthropicAnswer("{\"text\":", "max_tokens"), LlmError.Truncated),
      (openAi, openAiAnswer("", "stop", refusal = Some("No.")), LlmError.Refused(Some("No."))),
      (openAi, openAiAnswer("", "content_filter"), LlmError.Refused(None)),
      (openAi, openAiAnswer("{\"text\":", "length"), LlmError.Truncated)
    )
    cases.foreach { (model, body, expected) =>
      assertEquals(
        StubProvider(200, body).client(model).generate[Verdict]("Judge.", "This"),
        Left(PortFailure.Known(expected)),
        s"$model answering $body"
      )
    }

  test("provider error statuses become typed failures"):
    val anthropic = LlmModel.Anthropic("claude-haiku-5-5")
    val openAi = LlmModel.OpenAi("gpt-6-luna")
    val anthropicError = (kind: String, message: String) =>
      s"""{"type":"error","error":{"type":"$kind","message":"$message"}}"""
    val openAiError = (kind: String, code: String, message: String) =>
      s"""{"error":{"message":"$message","type":"$kind","param":null,"code":"$code"}}"""
    assertEquals(
      StubProvider(401, anthropicError("authentication_error", "invalid x-api-key"))
        .client(anthropic)
        .complete("x", "y"),
      Left(PortFailure.Known(LlmError.InvalidApiKey))
    )
    assertEquals(
      StubProvider(401, openAiError("invalid_request_error", "invalid_api_key", "Bad key"))
        .client(openAi)
        .complete("x", "y"),
      Left(PortFailure.Known(LlmError.InvalidApiKey))
    )
    assertEquals(
      StubProvider(400, anthropicError("invalid_request_error", "model: unknown"))
        .client(anthropic)
        .complete("x", "y"),
      Left(PortFailure.Known(LlmError.Rejected("invalid_request_error", "model: unknown")))
    )
    assertEquals(
      StubProvider(404, openAiError("invalid_request_error", "model_not_found", "No such model"))
        .client(openAi)
        .complete("x", "y"),
      Left(PortFailure.Known(LlmError.Rejected("model_not_found", "No such model")))
    )
    assertEquals(
      StubProvider(429, openAiError("insufficient_quota", "insufficient_quota", "Out of credit"))
        .client(openAi)
        .complete("x", "y"),
      Left(PortFailure.Known(LlmError.Rejected("insufficient_quota", "Out of credit")))
    )
    val rateLimited = anthropicError("rate_limit_error", "slow down")
    assertEquals(
      StubProvider(429, rateLimited).client(anthropic).complete("x", "y"),
      Left(PortFailure.NotSent(s"HTTP 429: $rateLimited"))
    )
    val overloaded = anthropicError("overloaded_error", "Overloaded")
    assertEquals(
      StubProvider(529, overloaded).client(anthropic).complete("x", "y"),
      Left(PortFailure.OutcomeUnknown(s"HTTP 529: $overloaded"))
    )
    assertEquals(
      StubProvider(502, "<html>Bad gateway</html>").client(openAi).complete("x", "y"),
      Left(PortFailure.OutcomeUnknown("HTTP 502: <html>Bad gateway</html>"))
    )

  test("a missing API key fails before anything is sent"):
    val provider = StubProvider(200, openAiAnswer("hi", "stop"))
    val client = new LlmClient(
      LlmModel.OpenAi("gpt-6-luna"),
      LlmEffort.Medium,
      1000,
      10.seconds,
      retries(0),
      () => None,
      () => provider.backend
    )
    assertEquals(client.complete("x", "y"), Left(PortFailure.Known(LlmError.MissingApiKey)))
    assertEquals(provider.sentBodies, Nil)

  test("a refused connection is NotSent"):
    val backend = SyncBackendStub.whenAnyRequest.thenThrow(
      new sttp.client4.SttpClientException.ConnectException(
        sttp.client4.basicRequest.get(sttp.model.Uri.unsafeParse("https://example.test")),
        new java.net.ConnectException("Connection refused")
      )
    )
    val client = new LlmClient(
      LlmModel.OpenAi("gpt-6-luna"),
      LlmEffort.Medium,
      1000,
      10.seconds,
      retries(0),
      () => Some("test-key"),
      () => backend
    )
    assertEquals(
      client.complete("x", "y"),
      Left(PortFailure.NotSent("ConnectException: Connection refused"))
    )

  test("a rate limit is retried and the retry's answer returned"):
    val provider = StubProvider(
      List(
        429 -> """{"error":{"type":"rate_limit_error","message":"slow down"}}""",
        200 -> openAiAnswer("Hi", "stop")
      )
    )
    assertEquals(
      provider.client(LlmModel.OpenAi("gpt-6-luna"), maxRetries = 3).complete("x", "y"),
      Right("Hi")
    )
    assertEquals(provider.sentBodies.size, 2)

  test("a server error is not retried, since the provider may have answered"):
    val overloaded = """{"type":"error","error":{"type":"overloaded_error","message":"busy"}}"""
    val provider = StubProvider(List(529 -> overloaded, 200 -> anthropicAnswer("Hi", "end_turn")))
    assertEquals(
      provider.client(LlmModel.Anthropic("claude-haiku-5-5"), maxRetries = 3).complete("x", "y"),
      Left(PortFailure.OutcomeUnknown(s"HTTP 529: $overloaded"))
    )
    assertEquals(provider.sentBodies.size, 1)

  test("an unknown outcome after a rate limit stays unknown"):
    val provider = StubProvider(
      List(429 -> "{}", 502 -> "<html>Bad gateway</html>", 200 -> openAiAnswer("Hi", "stop"))
    )
    assertEquals(
      provider.client(LlmModel.OpenAi("gpt-6-luna"), maxRetries = 3).complete("x", "y"),
      Left(PortFailure.OutcomeUnknown("HTTP 502: <html>Bad gateway</html>"))
    )
    assertEquals(provider.sentBodies.size, 2)

  test("rate limits beyond the retries are NotSent"):
    val provider = StubProvider(List.fill(3)(429 -> "{}"))
    assertEquals(
      provider.client(LlmModel.OpenAi("gpt-6-luna"), maxRetries = 2).complete("x", "y"),
      Left(PortFailure.NotSent("HTTP 429: {}"))
    )
    assertEquals(provider.sentBodies.size, 3)
    assertEquals(provider.waits, List(1.second, 2.seconds))

  test("a rate limit waits as long as retry-after-ms asks"):
    val provider = StubProvider(
      List(429 -> "{}", 200 -> openAiAnswer("Hi", "stop")),
      List(Header("retry-after-ms", "1500"), Header("retry-after", "2"))
    )
    assertEquals(
      provider.client(LlmModel.OpenAi("gpt-6-luna"), maxRetries = 3).complete("x", "y"),
      Right("Hi")
    )
    assertEquals(provider.waits, List(1500.millis))

  test("a rate limit waits as many seconds as retry-after asks"):
    val provider = StubProvider(
      List(429 -> "{}", 200 -> anthropicAnswer("Hi", "end_turn")),
      List(Header("retry-after", "3"))
    )
    assertEquals(
      provider.client(LlmModel.Anthropic("claude-haiku-5-5"), maxRetries = 3).complete("x", "y"),
      Right("Hi")
    )
    assertEquals(provider.waits, List(3.seconds))

  test("a rate limit asking for a wait over 10 seconds gives up at once"):
    val provider = StubProvider(
      List(429 -> "{}", 200 -> openAiAnswer("Hi", "stop")),
      List(Header("retry-after", "60"))
    )
    assertEquals(
      provider.client(LlmModel.OpenAi("gpt-6-luna"), maxRetries = 3).complete("x", "y"),
      Left(PortFailure.NotSent("HTTP 429: {}"))
    )
    assertEquals(provider.sentBodies.size, 1)
    assertEquals(provider.waits, Nil)

  test("the model's default effort sends no effort to either provider"):
    val anthropic = StubProvider(200, anthropicAnswer("Hi", "end_turn"))
    assertEquals(
      anthropic
        .client(LlmModel.Anthropic("claude-haiku-5-5"), effort = LlmEffort.ModelDefault)
        .complete("x", "y"),
      Right("Hi")
    )
    assertEquals(anthropic.sentBody.hcursor.downField("output_config").focus, None)
    val openAi = StubProvider(200, openAiAnswer("Hi", "stop"))
    assertEquals(
      openAi
        .client(LlmModel.OpenAi("gpt-4.1-mini"), effort = LlmEffort.ModelDefault)
        .complete("x", "y"),
      Right("Hi")
    )
    assertEquals(openAi.sentBody.hcursor.downField("reasoning_effort").focus, None)

  test("values that share a label get numbered labels and decode back to themselves"):
    val laterFractions = Topic("fractions", Instant.EPOCH.plusSeconds(1))
    val suffixed = Topic("fractions (2)", Instant.EPOCH)
    val choices =
      LlmChoices(NonEmptyList.of(fractions, laterFractions, suffixed, fractions))(_.name)
    import choices.given
    val output = LlmOutput.derived[Tagged]
    val provider = StubProvider(200, openAiAnswer("""{"topic":"fractions (3)"}""", "stop"))
    assertEquals(
      provider.client(LlmModel.OpenAi("gpt-6-luna")).generate[Tagged]("Tag.", "This")(using output),
      Right(Tagged(laterFractions))
    )
    assertEquals(
      provider.sentBody.hcursor
        .downField("response_format")
        .downField("json_schema")
        .downField("schema")
        .downField("properties")
        .downField("topic")
        .get[List[String]]("enum"),
      Right(List("fractions", "fractions (3)", "fractions (2)"))
    )

  test("choices over a type with a schema of its own do not compile"):
    val errors = compileErrors("LlmChoices(NonEmptyList.of(\"math\"))(identity)")
    assert(
      errors.contains(
        "LlmChoices needs a type of the app's own, such as an entity or an opaque type: String " +
          "has a schema already, so the choices would close every String field of the answer"
      ),
      errors
    )

  test("an output with a field no provider constrains does not compile"):
    List(
      compileErrors("LlmOutput.derived[WithVector]") -> "Vector[String]",
      compileErrors("LlmOutput.derived[WithSet]") -> "Set[String]",
      compileErrors("LlmOutput.derived[WithShape]") -> "marcel.llm.LlmClientSpec.Shape"
    ).foreach((errors, fieldType) =>
      assert(errors.contains("LlmOutput cannot derive marcel.llm.LlmClientSpec.With"), errors)
      assert(errors.contains(s"Mirror.ProductOf[$fieldType]"), errors)
    )

object LlmClientSpec:

  final case class Topic(name: String, createdAt: Instant)

  enum Level:
    case Easy, Hard

  final case class Exercise(title: String, topics: List[Topic], hint: Option[String], level: Level)

  final case class Exercises(exercises: List[Exercise])

  final case class Verdict(text: String, score: Int) derives LlmOutput

  final case class Review(comment: String, score: Int, level: Option[Level], topic: Option[Topic])

  final case class Tagged(topic: Topic)

  final case class WithVector(items: Vector[String])

  final case class WithSet(items: Set[String])

  sealed trait Shape

  final case class Circle(radius: Int) extends Shape

  final case class WithShape(shape: Shape)

  def retries(maxRetries: Int, pause: FiniteDuration => Unit = _ => ()): LlmRetries =
    LlmRetries(maxRetries, attempt => (1 << attempt).seconds, 10.seconds, pause)

  final class StubProvider(responses: List[(Int, String)], headers: Seq[Header] = Nil):
    private val sent = AtomicReference(List.empty[Json])
    private val paused = AtomicReference(List.empty[FiniteDuration])

    def this(status: Int, answer: String) = this(List(status -> answer))

    val backend: SyncBackend = SyncBackendStub.whenRequestMatchesPartial { case request =>
      request.body match
        case StringBody(text, _, _) =>
          val _ = sent.updateAndGet(previous => previous :+ parse(text).getOrElse(Json.Null))
        case _ => ()
      val (status, answer) = responses(sent.get().size - 1)
      ResponseStub.adjust(answer, StatusCode(status), headers)
    }

    def client(
        model: LlmModel,
        effort: LlmEffort = LlmEffort.Medium,
        maxRetries: Int = 0
    ): LlmClient =
      new LlmClient(
        model,
        effort,
        1000,
        10.seconds,
        retries(
          maxRetries,
          wait =>
            val _ = paused.updateAndGet(_ :+ wait)
        ),
        () => Some("test-key"),
        () => backend
      )

    def waits: List[FiniteDuration] = paused.get()

    def sentBodies: List[Json] = sent.get()

    def sentBody: Json = sent.get() match
      case List(body) => body
      case bodies => throw AssertionError(s"expected one request, got ${bodies.size}")

  def anthropicAnswer(text: String, stopReason: String): String =
    Json
      .obj(
        "id" -> "msg_1".asJson,
        "type" -> "message".asJson,
        "role" -> "assistant".asJson,
        "model" -> "claude-haiku-5-5".asJson,
        "content" -> Json.arr(Json.obj("type" -> "text".asJson, "text" -> text.asJson)),
        "stop_reason" -> stopReason.asJson,
        "usage" -> Json.obj("input_tokens" -> 10.asJson, "output_tokens" -> 20.asJson)
      )
      .noSpaces

  def openAiAnswer(content: String, finishReason: String, refusal: Option[String] = None): String =
    Json
      .obj(
        "id" -> "chatcmpl_1".asJson,
        "object" -> "chat.completion".asJson,
        "created" -> 1.asJson,
        "model" -> "gpt-6-luna".asJson,
        "choices" -> Json.arr(
          Json.obj(
            "index" -> 0.asJson,
            "message" -> Json.obj(
              "role" -> "assistant".asJson,
              "content" -> content.asJson,
              "refusal" -> refusal.asJson
            ),
            "finish_reason" -> finishReason.asJson
          )
        ),
        "usage" -> Json.obj(
          "prompt_tokens" -> 10.asJson,
          "completion_tokens" -> 20.asJson,
          "total_tokens" -> 30.asJson
        )
      )
      .noSpaces
