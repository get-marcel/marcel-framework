package marcel.cli.i18n

import cats.data.NonEmptyList
import io.circe.Json
import io.circe.syntax.*
import marcel.i18n.Locale
import munit.FunSuite

class AnthropicTranslationProviderSpec extends FunSuite:

  private val env = I18nEnv("test-key", "claude-sonnet-5", "https://api.test")

  private def work(identity: String, english: String = ""): TranslationWork[String] =
    TranslationWork(
      identity,
      TranslationKind.Text(Option(english).filter(_.nonEmpty).getOrElse(identity), None)
    )

  private def run(
      provider: AnthropicTranslationProvider[Int, String],
      groups: List[List[TranslationWork[String]]]
  ): TranslationRunResult[Int, String] =
    provider.run(
      groups.zipWithIndex.flatMap((group, index) =>
        NonEmptyList.fromList(group).map(TranslationGroup(index, _))
      ),
      Glossary.empty,
      Locale.PtBr
    )

  private def translations(
      result: TranslationRunResult[Int, String]
  ): Map[String, TranslatedValue] =
    result.groups.flatMap(_.translations).toMap

  private def failures(result: TranslationRunResult[Int, String]): List[TranslationFailure] =
    result.groups.flatMap(_.failures)

  private def toolResponse(entries: List[(String, String)]): String =
    Json
      .obj(
        "stop_reason" -> "tool_use".asJson,
        "content" -> Json.arr(
          Json.obj(
            "type" -> "tool_use".asJson,
            "name" -> TranslationRequest.ToolName.asJson,
            "input" -> Json.obj(
              "translations" -> entries
                .map((token, value) => Json.obj("key" -> token.asJson, "text" -> value.asJson))
                .asJson
            )
          )
        )
      )
      .noSpaces

  private val truncatedResponse: String =
    Json.obj("stop_reason" -> "max_tokens".asJson, "content" -> Json.arr()).noSpaces

  private final class ScriptedTransport(answers: List[Either[HttpFailure, HttpAnswer]])
      extends HttpTransport:
    private val remaining = answers.iterator
    val sent = scala.collection.mutable.ListBuffer.empty[String]

    def post(
        url: String,
        headers: List[(String, String)],
        body: String
    ): Either[HttpFailure, HttpAnswer] =
      sent += body
      if remaining.hasNext then remaining.next()
      else Right(HttpAnswer(200, toolResponse(Nil)))

    def sentItems(body: String): List[Json] =
      io.circe.parser
        .parse(body)
        .toOption
        .flatMap(_.hcursor.downField("messages").downArray.get[String]("content").toOption)
        .flatMap(io.circe.parser.parse(_).toOption)
        .flatMap(_.hcursor.downField("items").as[List[Json]].toOption)
        .getOrElse(Nil)

  private def provider(
      transport: ScriptedTransport,
      slept: scala.collection.mutable.ListBuffer[Long] = scala.collection.mutable.ListBuffer.empty
  ): AnthropicTranslationProvider[Int, String] =
    AnthropicTranslationProvider(env, transport, attempts = 3, sleep = millis => slept += millis)

  test("a 429 is retried with backoff and the retry answer is kept") {
    val slept = scala.collection.mutable.ListBuffer.empty[Long]
    val transport = ScriptedTransport(
      List(
        Right(HttpAnswer(429, "slow down")),
        Right(HttpAnswer(200, toolResponse(List("item-0000" -> "Reservar"))))
      )
    )
    val result = run(provider(transport, slept), List(List(work("book-id", "Book"))))
    assertEquals(translations(result), Map("book-id" -> TranslatedValue.Text("Reservar")))
    assertEquals(failures(result), Nil)
    assertEquals(transport.sent.size, 2)
    assertEquals(slept.toList, List(500L))
  }

  test("a 5xx retries until attempts run out and reports transport failure") {
    val transport = ScriptedTransport(List.fill(3)(Right(HttpAnswer(503, "overloaded"))))
    val result = run(provider(transport), List(List(work("book-id"))))
    assert(failures(result).exists(_.isInstanceOf[TranslationFailure.Transport]), clues(result))
    assertEquals(transport.sent.size, 3)
  }

  test("a 4xx is not retried") {
    val transport = ScriptedTransport(List(Right(HttpAnswer(400, "bad request"))))
    val result = run(provider(transport), List(List(work("book-id"))))
    assert(failures(result).exists(_.isInstanceOf[TranslationFailure.Rejected]), clues(result))
    assertEquals(transport.sent.size, 1)
  }

  test("an unauthorized response stops later batches and later groups") {
    val transport = ScriptedTransport(List(Right(HttpAnswer(401, "invalid x-api-key"))))
    val firstGroup = (1 to 101).toList.map(index => work(s"app-$index"))
    val secondGroup = List(work("contract-1"))
    val result = run(provider(transport), List(firstGroup, secondGroup))
    assert(failures(result).exists(_.isInstanceOf[TranslationFailure.Unauthorized]), clues(result))
    assertEquals(result.groups.map(_.groupIdentity), List(0, 1))
    assert(
      result.groups.forall(_.failures.exists(_.isInstanceOf[TranslationFailure.Unauthorized])),
      clues(result)
    )
    assertEquals(transport.sent.size, 1)
  }

  test("a malformed successful response is not retried") {
    val transport = ScriptedTransport(List(Right(HttpAnswer(200, """{"content":[]}"""))))
    val result = run(provider(transport), List(List(work("book-id"))))
    assert(failures(result).exists(_.isInstanceOf[TranslationFailure.BadResponse]), clues(result))
    assertEquals(transport.sent.size, 1)
  }

  test("a dead socket is retried") {
    val transport = ScriptedTransport(
      List(
        Left(HttpFailure.Unreachable("connection reset")),
        Right(HttpAnswer(200, toolResponse(List("item-0000" -> "Reservar"))))
      )
    )
    val result = run(provider(transport), List(List(work("book-id", "Book"))))
    assertEquals(translations(result), Map("book-id" -> TranslatedValue.Text("Reservar")))
    assertEquals(transport.sent.size, 2)
  }

  test("max_tokens splitting reassigns request-local tokens and preserves typed identities") {
    val transport = ScriptedTransport(
      List(
        Right(HttpAnswer(200, truncatedResponse)),
        Right(
          HttpAnswer(
            200,
            toolResponse(List("item-0001" -> "pt:b", "item-0000" -> "pt:a"))
          )
        ),
        Right(
          HttpAnswer(
            200,
            toolResponse(List("item-0000" -> "pt:c", "item-0001" -> "pt:d"))
          )
        )
      )
    )
    val result =
      run(provider(transport), List(List(work("a"), work("b"), work("c"), work("d"))))
    assertEquals(
      translations(result),
      Map(
        "a" -> TranslatedValue.Text("pt:a"),
        "b" -> TranslatedValue.Text("pt:b"),
        "c" -> TranslatedValue.Text("pt:c"),
        "d" -> TranslatedValue.Text("pt:d")
      )
    )
    val sentTokens = transport.sent.toList.map(body =>
      transport.sentItems(body).flatMap(_.hcursor.get[String]("key").toOption)
    )
    assertEquals(
      sentTokens,
      List(
        List("item-0000", "item-0001", "item-0002", "item-0003"),
        List("item-0000", "item-0001"),
        List("item-0000", "item-0001")
      )
    )
  }

  test("a nonfatal failure in a split's left half does not skip a successful right half") {
    val transport = ScriptedTransport(
      List(
        Right(HttpAnswer(200, truncatedResponse)),
        Right(HttpAnswer(400, "bad left half")),
        Right(HttpAnswer(200, toolResponse(List("item-0000" -> "pt:b"))))
      )
    )

    val result = run(provider(transport), List(List(work("a"), work("b"))))

    assertEquals(translations(result), Map("b" -> TranslatedValue.Text("pt:b")))
    assert(failures(result).exists(_.isInstanceOf[TranslationFailure.Rejected]), clues(result))
    assertEquals(transport.sent.size, 3)
  }

  test("a successful split left half is retained when the right half fails") {
    val transport = ScriptedTransport(
      List(
        Right(HttpAnswer(200, truncatedResponse)),
        Right(HttpAnswer(200, toolResponse(List("item-0000" -> "pt:a")))),
        Right(HttpAnswer(400, "bad right half"))
      )
    )

    val result = run(provider(transport), List(List(work("a"), work("b"))))

    assertEquals(translations(result), Map("a" -> TranslatedValue.Text("pt:a")))
    assert(failures(result).exists(_.isInstanceOf[TranslationFailure.Rejected]), clues(result))
    assertEquals(transport.sent.size, 3)
  }

  test("nested split failures preserve successful leaves and continue sibling branches") {
    val transport = ScriptedTransport(
      List(
        Right(HttpAnswer(200, truncatedResponse)),
        Right(HttpAnswer(200, truncatedResponse)),
        Right(HttpAnswer(200, toolResponse(List("item-0000" -> "pt:a")))),
        Right(HttpAnswer(400, "bad nested leaf")),
        Right(
          HttpAnswer(
            200,
            toolResponse(List("item-0000" -> "pt:c", "item-0001" -> "pt:d"))
          )
        )
      )
    )

    val result =
      run(provider(transport), List(List(work("a"), work("b"), work("c"), work("d"))))

    assertEquals(
      translations(result),
      Map(
        "a" -> TranslatedValue.Text("pt:a"),
        "c" -> TranslatedValue.Text("pt:c"),
        "d" -> TranslatedValue.Text("pt:d")
      )
    )
    assert(failures(result).exists(_.isInstanceOf[TranslationFailure.Rejected]), clues(result))
    assertEquals(transport.sent.size, 5)
  }

  test("a fatal split failure stops its sibling and marks every pending group") {
    val transport = ScriptedTransport(
      List(
        Right(HttpAnswer(200, truncatedResponse)),
        Right(HttpAnswer(401, "invalid x-api-key"))
      )
    )

    val result = run(
      provider(transport),
      List(List(work("a"), work("b")), List(work("contract")))
    )

    assertEquals(result.groups.map(_.groupIdentity), List(0, 1))
    assertEquals(translations(result), Map.empty)
    assert(
      result.groups.forall(_.failures.exists(_.isInstanceOf[TranslationFailure.Unauthorized])),
      clues(result)
    )
    assertEquals(transport.sent.size, 2)
  }

  test("a nonfatal top-level batch failure does not skip later batches or groups") {
    val firstGroup = (0 to 100).toList.map(index => work(s"app-$index"))
    val transport = ScriptedTransport(
      List(
        Right(HttpAnswer(400, "bad first batch")),
        Right(HttpAnswer(200, toolResponse(List("item-0000" -> "pt:100")))),
        Right(HttpAnswer(200, toolResponse(List("item-0000" -> "pt:contract"))))
      )
    )

    val result = run(provider(transport), List(firstGroup, List(work("contract"))))

    assertEquals(
      translations(result),
      Map(
        "app-100" -> TranslatedValue.Text("pt:100"),
        "contract" -> TranslatedValue.Text("pt:contract")
      )
    )
    assertEquals(result.groups.map(_.failures.size), List(1, 0))
    assertEquals(transport.sent.size, 3)
  }

  test("max_tokens on a single item is reported without skipping its sibling") {
    val transport = ScriptedTransport(List.fill(2)(Right(HttpAnswer(200, truncatedResponse))))
    val result = run(provider(transport), List(List(work("a"), work("b"))))
    assert(failures(result).exists(_.render.contains("output budget")), clues(result))
    assertEquals(transport.sent.size, 3)
  }

  test("an empty run never reaches the transport") {
    val transport = ScriptedTransport(Nil)
    assertEquals(run(provider(transport), List(Nil)), TranslationRunResult(Nil))
    assertEquals(transport.sent.size, 0)
  }

  test("responses correlate by opaque token regardless of response ordering") {
    val transport = ScriptedTransport(
      List(
        Right(
          HttpAnswer(
            200,
            toolResponse(List("item-0001" -> "segundo", "item-0000" -> "primeiro"))
          )
        )
      )
    )
    val result = run(provider(transport), List(List(work("first"), work("second"))))
    assertEquals(
      translations(result),
      Map(
        "first" -> TranslatedValue.Text("primeiro"),
        "second" -> TranslatedValue.Text("segundo")
      )
    )
  }

  test("duplicate response tokens are a named failure") {
    val transport = ScriptedTransport(
      List(
        Right(
          HttpAnswer(
            200,
            toolResponse(List("item-0000" -> "um", "item-0000" -> "outro"))
          )
        )
      )
    )
    val result = run(provider(transport), List(List(work("first"))))
    assertEquals(
      failures(result),
      List(TranslationFailure.DuplicateResponseTokens(NonEmptyList.one("item-0000")))
    )
    assertEquals(translations(result), Map.empty)
  }

  test("unknown response tokens are a named failure") {
    val transport = ScriptedTransport(
      List(Right(HttpAnswer(200, toolResponse(List("item-9999" -> "intruso")))))
    )
    val result = run(provider(transport), List(List(work("first"))))
    assertEquals(
      failures(result),
      List(TranslationFailure.UnknownResponseTokens(NonEmptyList.one("item-9999")))
    )
    assertEquals(translations(result), Map.empty)
  }

  test("missing response tokens are a named failure") {
    val transport = ScriptedTransport(
      List(Right(HttpAnswer(200, toolResponse(List("item-0000" -> "primeiro")))))
    )
    val result = run(provider(transport), List(List(work("first"), work("second"))))
    assertEquals(
      failures(result),
      List(TranslationFailure.MissingResponseTokens(NonEmptyList.one("item-0001")))
    )
    assertEquals(translations(result), Map.empty)
  }

  test("more than one provider batch keeps correlations independent") {
    val firstEntries = (0 until 100).toList.map(index => f"item-$index%04d" -> s"pt:$index")
    val transport = ScriptedTransport(
      List(
        Right(HttpAnswer(200, toolResponse(firstEntries))),
        Right(HttpAnswer(200, toolResponse(List("item-0000" -> "pt:100"))))
      )
    )
    val pending = (0 to 100).toList.map(index => work(s"identity-$index"))
    val result = run(provider(transport), List(pending))
    assertEquals(translations(result).size, 101)
    assertEquals(translations(result)("identity-0"), TranslatedValue.Text("pt:0"))
    assertEquals(translations(result)("identity-100"), TranslatedValue.Text("pt:100"))
    assertEquals(transport.sent.size, 2)
  }

  test("an entry without a complete value is a bad response naming its token") {
    val halfPlural = Json
      .obj(
        "content" -> Json.arr(
          Json.obj(
            "type" -> "tool_use".asJson,
            "name" -> TranslationRequest.ToolName.asJson,
            "input" -> Json.obj(
              "translations" -> Json.arr(
                Json.obj("key" -> "item-0000".asJson, "one" -> "Reserva".asJson)
              )
            )
          )
        )
      )
      .noSpaces
    val transport = ScriptedTransport(List(Right(HttpAnswer(200, halfPlural))))
    val result = run(provider(transport), List(List(work("book-id"))))
    assert(failures(result).exists(_.isInstanceOf[TranslationFailure.BadResponse]), clues(result))
    assert(failures(result).exists(_.render.contains("'item-0000'")), clues(result))
  }
