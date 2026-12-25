package marcel.cli.i18n

import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.i18n.Locale
import munit.FunSuite

class TranslationRequestSpec extends FunSuite:

  private def work(identity: String): TranslationWork[String] =
    TranslationWork(identity, TranslationKind.Text(identity, sense = None))

  private def promptOf(request: TranslationRequest): Json =
    TranslationRequest
      .messagesRequest(request, "claude-sonnet-5")
      .asJson
      .hcursor
      .downField("messages")
      .downArray
      .get[String]("content")
      .flatMap(parse)
      .fold(failure => fail(failure.getMessage), identity)

  test("the Messages request carries its wire field names and the tool's input schema") {
    val (request, _) = TranslationRequest.build(
      List(TranslationWork("plural", TranslationKind.Plural("{n} slot", "{n} slots", None))),
      Glossary(List("Slot" -> "Horário", "Booking" -> "Agendamento")),
      Locale.PtBr
    )
    val text = Json.obj("type" -> "string".asJson)
    val expectedSchema = Json.obj(
      "type" -> "object".asJson,
      "properties" -> Json.obj(
        "translations" -> Json.obj(
          "type" -> "array".asJson,
          "items" -> Json.obj(
            "type" -> "object".asJson,
            "properties" -> Json
              .obj("key" -> text, "text" -> text, "one" -> text, "other" -> text),
            "required" -> List("key").asJson,
            "additionalProperties" -> false.asJson
          )
        )
      ),
      "required" -> List("translations").asJson,
      "additionalProperties" -> false.asJson
    )
    val prompt = Json.obj(
      "glossary" -> Json.obj("Slot" -> "Horário".asJson, "Booking" -> "Agendamento".asJson),
      "items" -> Json.arr(
        Json.obj(
          "key" -> "item-0000".asJson,
          "kind" -> "plural".asJson,
          "english" -> "{n} slot".asJson,
          "context" -> "a message the app renders".asJson,
          "placeholders" -> List("n").asJson,
          "englishOther" -> "{n} slots".asJson
        )
      )
    )
    assertEquals(
      TranslationRequest.messagesRequest(request, "claude-sonnet-5").asJson.noSpaces,
      Json
        .obj(
          "model" -> "claude-sonnet-5".asJson,
          "max_tokens" -> 8192.asJson,
          "system" -> TranslationRequest.systemPrompt(Locale.PtBr).asJson,
          "tools" -> Json.arr(
            Json.obj(
              "name" -> TranslationRequest.ToolName.asJson,
              "description" -> "Record the translation of every item you were given.".asJson,
              "input_schema" -> expectedSchema
            )
          ),
          "tool_choice" -> Json
            .obj("type" -> "tool".asJson, "name" -> TranslationRequest.ToolName.asJson),
          "messages" -> Json.arr(
            Json.obj("role" -> "user".asJson, "content" -> prompt.noSpaces.asJson)
          )
        )
        .noSpaces
    )
  }

  test("an item without a second English form leaves englishOther out") {
    val (request, _) = TranslationRequest.build(
      List(TranslationWork("text", TranslationKind.Text("Book", None))),
      Glossary.empty,
      Locale.PtBr
    )
    val item = promptOf(request).hcursor.downField("items").downArray
    assertEquals(
      item.keys.map(_.toList),
      Some(List("key", "kind", "english", "context", "placeholders"))
    )
  }

  test("provider batching preserves typed work order and caps item count") {
    val pending = (1 to 250).toList.map(index => work(s"identity-$index"))
    val batches = AnthropicTranslationProvider.batches(pending)
    assertEquals(batches.map(_.size), List(100, 100, 50))
    assertEquals(batches.flatten.map(_.identity), pending.map(_.identity))
  }

  test("provider batching caps source characters as well as item count") {
    val paragraph = "x" * 1000
    val pending = (1 to 10).toList.map(index =>
      TranslationWork(
        index,
        TranslationKind.Contract(ContractKey.of("key", index.toString), paragraph)
      )
    )
    val batches = AnthropicTranslationProvider.batches(pending)
    assertEquals(batches.map(_.size), List(6, 4))
    assert(
      batches.forall(_.map(_.sourceLength).sum <= AnthropicTranslationProvider.BatchCharBudget),
      clues(batches.map(_.map(_.sourceLength).sum))
    )
    assertEquals(batches.flatten.map(_.identity), pending.map(_.identity))
  }

  test("an item longer than the character budget still gets its own batch") {
    val huge = TranslationWork(
      "long-identity",
      TranslationKind.Contract(
        ContractKey.of("long"),
        "x" * (AnthropicTranslationProvider.BatchCharBudget * 2)
      )
    )
    val batches = AnthropicTranslationProvider.batches(List(huge, work("small")))
    assertEquals(batches.map(_.map(_.identity)), List(List("long-identity"), List("small")))
  }

  test("a plural's instruction metadata includes placeholders from both English forms") {
    val plural = TranslationKind.Plural(
      one = "{n} booking for {who}",
      other = "{n} bookings for {who}",
      sense = None
    )
    assertEquals(plural.placeholders, Set("n", "who"))
    assertEquals(plural.englishOther, Some("{n} bookings for {who}"))
  }

  test("the request uses deterministic opaque tokens instead of caller identities") {
    val (request, identitiesByToken) = TranslationRequest.build(
      List(
        TranslationWork("message-identity", TranslationKind.Text("Book", None)),
        TranslationWork(
          "enum-identity",
          TranslationKind.EnumLabel(marcel.core.EnumName("Status"), "Open")
        )
      ),
      Glossary(List("Booking" -> "Agendamento")),
      Locale.PtBr
    )
    val body = TranslationRequest.messagesRequest(request, "claude-sonnet-5").asJson
    assertEquals(body.hcursor.get[String]("model").toOption, Some("claude-sonnet-5"))
    assertEquals(
      body.hcursor.downField("tool_choice").get[String]("name").toOption,
      Some(TranslationRequest.ToolName)
    )
    val content = promptOf(request)
    val items = content.hcursor.downField("items").as[List[Json]].toOption.getOrElse(Nil)
    assertEquals(
      items.flatMap(_.hcursor.get[String]("key").toOption),
      List("item-0000", "item-0001")
    )
    assertEquals(
      identitiesByToken.map((token, identity) => token.value -> identity),
      Map("item-0000" -> "message-identity", "item-0001" -> "enum-identity")
    )
    assertEquals(items.flatMap(_.hcursor.get[String]("english").toOption), List("Book", "Open"))
    assert(!content.noSpaces.contains("enums.Status.Open"), clues(content))
    assertEquals(
      content.hcursor.downField("glossary").get[String]("Booking").toOption,
      Some("Agendamento")
    )
  }

  test("the glossary prefers contract titles and caps its size") {
    val preferred = (1 to 50).toList.map(index => s"Title $index" -> s"Titulo $index")
    val rest = (1 to 200).toList.map(index => s"Other $index" -> s"Outro $index")
    val glossary = Glossary.of(preferred, rest)
    assertEquals(glossary.terms.size, Glossary.MaxTerms)
    assertEquals(glossary.terms.take(50), preferred)
  }

  test("response parsing preserves entry order and duplicate tokens for correlation") {
    val raw = toolResponse(
      List(
        Json.obj("key" -> "item-0000".asJson, "text" -> "Reservar".asJson),
        Json.obj("key" -> "item-0000".asJson, "text" -> "Agendar".asJson),
        Json.obj(
          "key" -> "item-0001".asJson,
          "one" -> "{n} agendamento".asJson,
          "other" -> "{n} agendamentos".asJson
        )
      )
    )
    val translations = TranslationResponse.parse(raw) match
      case Right(TranslationAnswer.Complete(values)) => values
      case answer => fail(s"expected a complete answer, got $answer")
    assertEquals(
      translations.map(_.token.value),
      List("item-0000", "item-0000", "item-0001")
    )
    assertEquals(translations.head.value, TranslatedValue.Text("Reservar"))
    assertEquals(
      translations.last.value,
      TranslatedValue.Plural("{n} agendamento", "{n} agendamentos")
    )
  }

  test("a partial plural uses a supplied text fallback") {
    val raw = toolResponse(
      List(
        Json.obj(
          "key" -> "item-0000".asJson,
          "text" -> "Reserva".asJson,
          "one" -> "Uma reserva".asJson
        )
      )
    )
    val values = TranslationResponse.parse(raw) match
      case Right(TranslationAnswer.Complete(translations)) => translations
      case answer => fail(s"expected a complete answer, got $answer")
    assertEquals(values.map(_.value), List(TranslatedValue.Text("Reserva")))
  }

  test("a max_tokens response is truncated and keeps no partial content") {
    val raw = Json
      .obj("stop_reason" -> "max_tokens".asJson, "content" -> Json.arr())
      .noSpaces
    assertEquals(TranslationResponse.parse(raw), Right(TranslationAnswer.Truncated))
  }

  test("malformed responses fail instead of becoming empty results") {
    val withoutTool = Json.obj("content" -> Json.arr()).noSpaces
    val partialPlural = toolResponse(
      List(Json.obj("key" -> "item-0000".asJson, "one" -> "um".asJson))
    )
    assert(TranslationResponse.parse(withoutTool).isLeft)
    assert(TranslationResponse.parse(partialPlural).isLeft)
    assert(TranslationResponse.parse("not json").isLeft)
  }

  test("malformed provider entries retain the failing entry path") {
    val partialPlural = toolResponse(
      List(Json.obj("key" -> "item-0000".asJson, "one" -> "um".asJson))
    )
    TranslationResponse.parse(partialPlural) match
      case Left(I18nFailure.UnexpectedShape(_, detail)) =>
        assert(detail.contains("translations"), clues(detail))
        assert(detail.contains("[0]"), clues(detail))
      case other => fail(s"expected a shape failure, got $other")
  }

  test("response parsing skips non-target content blocks") {
    val targetInput = Json.obj(
      "translations" -> List(
        Json.obj("key" -> "item-0000".asJson, "text" -> "Reservar".asJson)
      ).asJson
    )
    val raw = Json
      .obj(
        "content" -> Json.arr(
          Json.obj("type" -> "text".asJson, "text" -> "ignored".asJson),
          Json.obj("type" -> "tool_use".asJson, "name" -> "other".asJson),
          Json.obj(
            "type" -> "tool_use".asJson,
            "name" -> TranslationRequest.ToolName.asJson,
            "input" -> targetInput
          )
        )
      )
      .noSpaces

    val values = TranslationResponse.parse(raw) match
      case Right(TranslationAnswer.Complete(translations)) => translations
      case answer => fail(s"expected a complete answer, got $answer")
    assertEquals(values.map(_.value), List(TranslatedValue.Text("Reservar")))
  }

  test("the environment module names the missing variable and defaults the rest") {
    assertEquals(
      I18nEnv.fromEnvironment(_ => None),
      Left(TranslationFailure.NotConfigured("ANTHROPIC_API_KEY is not set"))
    )
    assertEquals(
      I18nEnv.fromEnvironment {
        case "ANTHROPIC_API_KEY" => Some("secret")
        case _ => None
      },
      Right(I18nEnv("secret", I18nEnv.DefaultModel, I18nEnv.DefaultBaseUrl))
    )
  }

  private def toolResponse(entries: List[Json]): String =
    Json
      .obj(
        "content" -> Json.arr(
          Json.obj(
            "type" -> "tool_use".asJson,
            "name" -> TranslationRequest.ToolName.asJson,
            "input" -> Json.obj("translations" -> entries.asJson)
          )
        )
      )
      .noSpaces
