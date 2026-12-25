package marcel.test

import com.fasterxml.jackson.databind.{JsonNode, ObjectMapper}
import com.networknt.schema.{JsonSchema, JsonSchemaFactory, SchemaValidatorsConfig, SpecVersion}
import com.networknt.schema.regex.JoniRegularExpressionFactory
import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.values.*
import marcel.server.{OperationRejectedBody, RenderedOperationError}
import marcel.auth.LoginMethod
import marcel.contracts.{AppServedSchemas, MarcelCodecSchemas}
import marcel.i18n.{Arg, Message, TestMessages}
import munit.FunSuite
import sttp.apispec.circe.*
import sttp.tapir.{Schema, SchemaType}
import sttp.tapir.docs.apispec.schema.TapirSchemaToJsonSchema

import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import scala.jdk.CollectionConverters.*

import AppServedSchemas.given
import MarcelCodecSchemas.given
import IntervalTestSupport.built

class CustomTypeSchemasSpec extends FunSuite:

  private val jsonMapper = new ObjectMapper()
  private val schemaFactory = JsonSchemaFactory.getInstance(SpecVersion.VersionFlag.V202012)
  private val ecmaRegexConfig = SchemaValidatorsConfig
    .builder()
    .regularExpressionFactory(JoniRegularExpressionFactory.getInstance())
    .build()

  private final case class Stamped(at: Instant) derives MarcelCodec, Schema

  private final case class Dated(day: LocalDate, time: LocalTime) derives MarcelCodec, Schema

  private val bmpCharacters: List[Char] =
    (Char.MinValue to Char.MaxValue).filterNot(_.isSurrogate).toList

  private def jsonSchemaOf[T](schema: Schema[T]): Json =
    TapirSchemaToJsonSchema(schema, markOptionsAsNullable = true).asJson

  private def compileJsonSchema[T](schema: Schema[T]): JsonSchema =
    schemaFactory.getSchema(jsonMapper.readTree(jsonSchemaOf(schema).noSpaces), ecmaRegexConfig)

  private def violations(jsonSchema: JsonSchema, payload: JsonNode): List[String] =
    jsonSchema.validate(payload).asScala.toList.map(_.getMessage)

  private def violations[T](schema: Schema[T], payload: Json): List[String] =
    violations(compileJsonSchema(schema), jsonMapper.readTree(payload.noSpaces))

  private def documentedFieldNames[T](schema: Schema[T]): Option[Set[String]] =
    schema.schemaType match
      case product: SchemaType.SProduct[?] => Some(product.fields.map(_.name.encodedName).toSet)
      case _ => None

  // Rejected payloads are ones both sides reject; the schema may accept more.
  private def assertSchemaDocumentsCodec[T](
      acceptedValues: List[T],
      acceptedRawInputs: List[Json],
      rejectedPayloads: List[Json]
  )(using schema: Schema[T], encoder: Encoder[T], decoder: Decoder[T]): Unit =
    acceptedValues.foreach { value =>
      val encodedJson = encoder(value)
      assertEquals(violations(schema, encodedJson), Nil, s"schema rejects ${encodedJson.noSpaces}")
      assertEquals(decoder.decodeJson(encodedJson), Right(value))
      assertEquals(schema.applyValidation(value), Nil, s"Tapir rejects ${encodedJson.noSpaces}")
      documentedFieldNames(schema).foreach(fieldNames =>
        assertEquals(encodedJson.asObject.map(_.keys.toSet), Some(fieldNames))
      )
    }
    acceptedRawInputs.foreach { rawInput =>
      assert(decoder.decodeJson(rawInput).isRight, s"codec rejects ${rawInput.noSpaces}")
      assertEquals(violations(schema, rawInput), Nil, s"schema rejects ${rawInput.noSpaces}")
    }
    rejectedPayloads.foreach { payload =>
      assert(decoder.decodeJson(payload).isLeft, s"codec accepts ${payload.noSpaces}")
      assert(violations(schema, payload).nonEmpty, s"schema accepts ${payload.noSpaces}")
    }

  private def assertSchemaAcceptsEveryDecodedString[T](rawInputs: List[String])(using
      schema: Schema[T],
      decoder: Decoder[T]
  ): Unit =
    val jsonSchema = compileJsonSchema(schema)
    val wronglyRejectedInputs = rawInputs.filter(rawInput =>
      decoder.decodeJson(rawInput.asJson).isRight &&
        violations(jsonSchema, jsonMapper.getNodeFactory.textNode(rawInput)).nonEmpty
    )
    assertEquals(wronglyRejectedInputs.map(_.map(_.toInt.toHexString).mkString(" ")), Nil)

  private def assertSchemaMatchesDecoderOnEveryCharacter[T]()(using
      schema: Schema[T],
      decoder: Decoder[T]
  ): Unit =
    val jsonSchema = compileJsonSchema(schema)
    val disagreements = bmpCharacters.filter(character =>
      val isAcceptedBySchema =
        violations(jsonSchema, jsonMapper.getNodeFactory.textNode(character.toString)).isEmpty
      isAcceptedBySchema != decoder.decodeJson(character.toString.asJson).isRight
    )
    assertEquals(disagreements.map(_.toInt.toHexString), Nil)

  test("Email: any string is documented, since the codec trims and lowercases first") {
    assertSchemaDocumentsCodec[Email](
      acceptedValues =
        List(Email.unsafe(" Owner@Example.COM "), Email.unsafe("a.b+c_d%e@sub.example.co")),
      acceptedRawInputs = List(
        " Owner@Example.COM ",
        "owner@example.com\n",
        "\u212Aelvin@example.com",
        s"${" " * 10}${"a" * 240}@example.com${" " * 10}"
      ).map(_.asJson),
      rejectedPayloads = List(Json.fromInt(1), Json.Null)
    )
  }

  test("NonEmptyString: blank text is rejected, surrounding spaces are kept") {
    assertSchemaDocumentsCodec[NonEmptyString](
      acceptedValues = List("hello", " padded ", "line\nbreak").map(NonEmptyString.unsafe),
      acceptedRawInputs = List("\u00A0", "\u2007", "\u202F", "\uFEFF", "😀").map(_.asJson),
      rejectedPayloads =
        List("", "   ", "\n\t", "\u2003\u3000", "\u001C").map(_.asJson) :+ Json.fromInt(1)
    )
  }

  test("NonEmptyString and MinLengthString[1]: one character passes exactly when it decodes") {
    assertSchemaMatchesDecoderOnEveryCharacter[NonEmptyString]()
    assertSchemaMatchesDecoderOnEveryCharacter[MinLengthString[1]]()
  }

  test("MinLengthString: shorter or blank text is rejected, length counts UTF-16 units") {
    assertSchemaDocumentsCodec[MinLengthString[3]](
      acceptedValues = List(MinLengthString.unsafe[3]("abc"), MinLengthString.unsafe[3]("abcdef")),
      acceptedRawInputs = List("😀a", "😀😀", "\u00A0\u00A0\u00A0").map(_.asJson),
      rejectedPayloads = List("a", "   ").map(_.asJson)
    )
    assertSchemaDocumentsCodec[MinLengthString[2]](
      acceptedValues = List(MinLengthString.unsafe[2]("😀")),
      acceptedRawInputs = Nil,
      rejectedPayloads = List("", "  ").map(_.asJson)
    )
  }

  test("MaxLengthString: longer text is rejected, empty text is kept") {
    assertSchemaDocumentsCodec[MaxLengthString[5]](
      acceptedValues = List(MaxLengthString.unsafe[5](""), MaxLengthString.unsafe[5]("abcde")),
      acceptedRawInputs = List("😀😀a".asJson),
      rejectedPayloads = List("abcdef".asJson)
    )
    assertEquals(
      summon[Schema[MaxLengthString[5]]].description,
      Some("At most 5 UTF-16 code units long")
    )
  }

  test("LengthString: text outside the band or blank is rejected") {
    assertSchemaDocumentsCodec[LengthString[2, 4]](
      acceptedValues = List(LengthString.unsafe[2, 4]("ab"), LengthString.unsafe[2, 4]("abcd")),
      acceptedRawInputs = List("😀", "😀😀").map(_.asJson),
      rejectedPayloads = List("abcde", "  ").map(_.asJson)
    )
    assertEquals(
      summon[Schema[LengthString[2, 4]]].description,
      Some("At least 2 and at most 4 UTF-16 code units long")
    )
  }

  test("UrlString: http and https text without whitespace, trimmed first") {
    assertSchemaDocumentsCodec[UrlString](
      acceptedValues = List(
        "https://example.com",
        "http://a.b/path?q=1#top",
        "HTTPS://Example.com",
        "https://m\u00FCller.de:8080/caf\u00E9",
        "https://example.com/a|b?q[]=1"
      ).map(UrlString.unsafe),
      acceptedRawInputs = List(
        "  https://example.com\n",
        "\u0001http://example.com",
        "https://example.com/caf\u00A0e"
      ).map(_.asJson),
      rejectedPayloads = List(
        "ftp://example.com",
        "http\u017F://example.com",
        "https://",
        "https://exa mple.com",
        "https://example.com/a\u2003b",
        "example.com"
      ).map(_.asJson)
    )
    val templates = List("https://a{}b.com", "https://a.b{}", "https://a.b:8{}", "https://a.b/{}")
    assertSchemaAcceptsEveryDecodedString[UrlString](
      templates.flatMap(template =>
        bmpCharacters.map(character => template.replace("{}", character.toString))
      )
    )
  }

  test("Slug: lowercase words joined by single dashes, trimmed first") {
    assertSchemaDocumentsCodec[Slug](
      acceptedValues = List("my-app", "a1", "x", "promoção").map(Slug.unsafe),
      acceptedRawInputs = List(" my-app ", "café\t").map(_.asJson),
      rejectedPayloads = List("My-App", "-a", "a-", "a--b", "", "a_b", "a b").map(_.asJson)
    )
  }

  test("Slug: the schema accepts every character the codec accepts inside a slug") {
    assertSchemaAcceptsEveryDecodedString[Slug](bmpCharacters.map(character => s"a$character"))
  }

  test("HexColor: exact RGB hex strings accept uppercase and encode lowercase") {
    assertSchemaDocumentsCodec[HexColor](
      acceptedValues = List("#000000", "#abcdef").map(HexColor.unsafe),
      acceptedRawInputs = List("#AABBCC", "#a0B1c2").map(_.asJson),
      rejectedPayloads =
        List("red", "#abc", "#aabbccdd", " #aabbcc", "#aabbcc\n", "#gg0000", "#１２３４５６").map(
          _.asJson
        )
    )
  }

  test("YearWeek: schema documents native-compatible ISO week strings"):
    assertSchemaDocumentsCodec[YearWeek](
      acceptedValues = List("0001-W01", "2020-W53", "10000-W01", "275760-W37").map(YearWeek.unsafe),
      acceptedRawInputs = List("2026-W45", "00001-W01").map(_.asJson),
      rejectedPayloads = List("2026-W00", "2026-W54", "2026-W1", "+10000-W01", "abc").map(_.asJson)
    )

  test("HexColor: exported JSON Schema rejects a trailing newline") {
    val schema = schemaFactory.getSchema(
      jsonMapper.readTree(jsonSchemaOf(summon[Schema[HexColor]]).noSpaces)
    )
    assertEquals(violations(schema, jsonMapper.getNodeFactory.textNode("#AABBCC")), Nil)
    assert(violations(schema, jsonMapper.getNodeFactory.textNode("#AABBCC\n")).nonEmpty)
  }

  test("PhoneNumber: the schema accepts the spellings a person types") {
    assertSchemaDocumentsCodec[PhoneNumber](
      acceptedValues = List("+55 (11) 98765-4321", "11987654321").map(PhoneNumber.unsafe),
      acceptedRawInputs = List(
        "+55 (11) 98765-4321",
        " +55\u00A011\u00A098765-4321 ",
        "(11) 9.8765/4321",
        "\t+1 234 567 8901\n"
      ).map(_.asJson),
      rejectedPayloads = List(
        "1234567",
        "+1234567890123456",
        "abc",
        "",
        "+55\t11987654321",
        "\u00A0+5511987654321",
        "１１９８７６５４３２１"
      ).map(_.asJson)
    )
  }

  test("PhoneNumber: the schema accepts every separator the codec strips") {
    assertSchemaAcceptsEveryDecodedString[PhoneNumber](
      PhoneNumber.Separators.toList.map(separator => s"1234${separator}5678")
    )
  }

  test("PositiveInt and PositiveLong: zero and negatives are rejected") {
    assertSchemaDocumentsCodec[PositiveInt](
      acceptedValues = List(1, Int.MaxValue).map(PositiveInt.unsafe),
      acceptedRawInputs = List(Json.fromDoubleOrNull(2.0)),
      rejectedPayloads = List(Json.fromInt(0), Json.fromInt(-1))
    )
    assertSchemaDocumentsCodec[PositiveLong](
      acceptedValues = List(1L, Long.MaxValue).map(PositiveLong.unsafe),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.fromLong(0L), Json.fromDoubleOrNull(1.5))
    )
  }

  test("PositiveDuration and NonNegativeDuration: whole milliseconds, as an integer") {
    assertSchemaDocumentsCodec[PositiveDuration](
      acceptedValues = List(1L, 5_400_000L).map(millis =>
        PositiveDuration.ofMillis(millis).fold(error => fail(error.code), identity)
      ),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.fromLong(0L), Json.fromLong(-5L), Json.fromDoubleOrNull(1.5))
    )
    assertSchemaDocumentsCodec[NonNegativeDuration](
      acceptedValues = List(0L, 5_400_000L).map(millis =>
        NonNegativeDuration.ofMillis(millis).fold(error => fail(error.code), identity)
      ),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.fromLong(-1L), Json.fromDoubleOrNull(1.5))
    )
  }

  test("NonNegativeInt and NonNegativeLong: zero is kept, negatives are rejected") {
    assertSchemaDocumentsCodec[NonNegativeInt](
      acceptedValues = List(0, 7).map(NonNegativeInt.unsafe),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.fromInt(-1))
    )
    assertSchemaDocumentsCodec[NonNegativeLong](
      acceptedValues = List(0L, Long.MaxValue).map(NonNegativeLong.unsafe),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.fromLong(-1L))
    )
  }

  test("BoundedInt: both bounds are inclusive") {
    assertSchemaDocumentsCodec[BoundedInt[1, 5]](
      acceptedValues = List(1, 5).map(BoundedInt.unsafe[1, 5]),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.fromInt(0), Json.fromInt(6))
    )
  }

  test("MoneyCents: non-negative cents, described with the currency") {
    assertSchemaDocumentsCodec[MoneyCents["BRL"]](
      acceptedValues = List(0L, 1999L).map(MoneyCents.unsafe["BRL"]),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.fromLong(-1L), Json.fromDoubleOrNull(0.5))
    )
    assertEquals(summon[Schema[MoneyCents["BRL"]]].description, Some("Amount in BRL cents"))
  }

  test("RefTo, PermissionScope and PermissionScopes: plain strings and an object of them") {
    assertSchemaDocumentsCodec[RefTo[User]](
      acceptedValues = List(RefTo[User]("0190a7c2-0000-7000-8000-000000000001")),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.fromInt(1))
    )
    assertSchemaDocumentsCodec[PermissionScope](
      acceptedValues = List(PermissionScope.MarcelAdmin),
      acceptedRawInputs = List("orders:approve".asJson),
      rejectedPayloads = List(Json.fromInt(1), Json.Null)
    )
    assertSchemaDocumentsCodec[PermissionScopes](
      acceptedValues =
        List(PermissionScopes.empty, PermissionScopes(Set(PermissionScope.MarcelAdmin))),
      acceptedRawInputs = List(Json.obj("values" -> List("marcel:admin", "marcel:admin").asJson)),
      rejectedPayloads = List(Json.obj(), Json.obj("values" -> "marcel:admin".asJson))
    )
  }

  test("StoredFileRef: a relative key with no empty, '.' or '..' segment") {
    assertSchemaDocumentsCodec[StoredFileRef](
      acceptedValues = List("avatars/7.png", ".hidden/...", " receipt.pdf", "notes /a\nb")
        .map(key => StoredFileRef.fromKey(key).fold(fail(_), identity)),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(
        "",
        "/a",
        "a/",
        "a//b",
        "./a",
        "a/..",
        "a\\b",
        "a\u0000b"
      ).map(_.asJson) :+ Json.fromInt(1)
    )
    assertSchemaMatchesDecoderOnEveryCharacter[StoredFileRef]()
  }

  test("User: the schema accepts the object its MarcelCodec writes") {
    val user = User(
      id = RefTo[User]("0190a7c2-0000-7000-8000-000000000001"),
      createdAt = Instant.ofEpochMilli(1_700_000_000_000L),
      updatedAt = Instant.ofEpochMilli(1_700_000_000_500L),
      email = Email.unsafe("owner@example.com"),
      isActive = true,
      scopes = PermissionScopes(Set(PermissionScope.MarcelAdmin))
    )
    val encodedJson = user.asJson
    assertSchemaDocumentsCodec[User](
      acceptedValues = List(user),
      acceptedRawInputs = List(encodedJson.mapObject(_.add("email", " Owner@Example.com".asJson))),
      rejectedPayloads = List(
        encodedJson.mapObject(_.remove("isActive")),
        encodedJson.mapObject(_.add("createdAt", "2026-10-05T00:00:00Z".asJson))
      )
    )
  }

  test("User: each documented field reads the value its codec writes under that name") {
    val user = User(
      id = RefTo[User]("0190a7c2-0000-7000-8000-000000000002"),
      createdAt = Instant.ofEpochMilli(1L),
      updatedAt = Instant.ofEpochMilli(2L),
      email = Email.unsafe("member@example.com"),
      isActive = false,
      scopes = PermissionScopes.empty
    )
    val documentedFieldValues = summon[Schema[User]].schemaType match
      case product: SchemaType.SProduct[User] =>
        product.fields.map(field => field.name.encodedName -> field.get(user)).toMap
      case otherSchemaType => fail(s"User is documented as $otherSchemaType")
    assertEquals(
      documentedFieldValues,
      Map(
        "id" -> Some(user.id),
        "createdAt" -> Some(user.createdAt),
        "updatedAt" -> Some(user.updatedAt),
        "email" -> Some(user.email),
        "isActive" -> Some(user.isActive),
        "scopes" -> Some(user.scopes)
      )
    )
  }

  test("LoginMethod: AppServedSchemas documents the wire names apps write") {
    assertSchemaDocumentsCodec[LoginMethod](
      acceptedValues = LoginMethod.values.toList,
      acceptedRawInputs = Nil,
      rejectedPayloads = List("facebook".asJson, Json.fromInt(1))
    )
  }

  test("Arg: AppServedSchemas documents each kind its codec writes") {
    assertSchemaDocumentsCodec[Arg](
      acceptedValues = List(
        Arg.Text("Ana"),
        Arg.Translated("owner"),
        Arg.Count(3L),
        Arg.Number(BigDecimal("2.5")),
        Arg.Instant(Instant.ofEpochMilli(1_700_000_000_123L)),
        Arg.Date(LocalDate.of(2026, 10, 5)),
        Arg.Money(1250L, "BRL")
      ),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.obj(), Json.fromInt(1))
    )
  }

  test("Message: AppServedSchemas documents text and plural, args and context optional") {
    assertSchemaDocumentsCodec[Message](
      acceptedValues = List(
        TestMessages
          .inContext("roster", TestMessages.text("{name} joined", "name" -> Arg.Text("Ana"))),
        TestMessages.text("joined"),
        TestMessages.inContext("booking", TestMessages.plural(2L, "{n} seat", "{n} seats")),
        TestMessages.plural(1L, "one seat", "{n} seats")
      ),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.obj(), Json.obj("kind" -> "text".asJson))
    )
  }

  test("OperationRejectedBody: AppServedSchemas documents each error kind with its text") {
    val message = TestMessages.text("taken")
    val errors = List(
      OperationError.Field("email", "TAKEN", message),
      OperationError.Form("FULL", message),
      OperationError.Reference(EntityName("Booking"), Ref("b-1"), "MISSING", message),
      OperationError.Permission("FORBIDDEN", message),
      OperationError.Conflict(Some("email"), "TAKEN", message),
      OperationError.Conflict(None, FrameworkErrors.AlreadyBootstrapped, message)
    )
    val withoutText = Json.obj(
      "errors" -> Json.arr(
        RenderedOperationError(errors(1), "ignored").asJson.mapObject(_.remove("text"))
      )
    )
    assertSchemaDocumentsCodec[OperationRejectedBody](
      acceptedValues =
        errors.map(error => OperationRejectedBody(List(RenderedOperationError(error, "taken")))),
      acceptedRawInputs = List(withoutText),
      rejectedPayloads = List(
        Json.obj(),
        Json.obj("errors" -> Json.arr(Json.obj("kind" -> "form".asJson, "text" -> "x".asJson)))
      )
    )
    assertEquals(
      withoutText.as[OperationRejectedBody],
      Right(OperationRejectedBody(List(RenderedOperationError(errors(1), "taken"))))
    )
  }

  test("Instant: MarcelCodecSchemas documents epoch milliseconds, not an ISO string") {
    assertSchemaDocumentsCodec[Stamped](
      acceptedValues =
        List(Stamped(Instant.ofEpochMilli(1_700_000_000_123L)), Stamped(Instant.EPOCH)),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.obj("at" -> "2026-10-05T00:00:00Z".asJson))
    )
  }

  test("LocalDate and LocalTime: ISO strings, with seconds and fractions optional") {
    assertSchemaDocumentsCodec[Dated](
      acceptedValues = List(
        Dated(LocalDate.of(2026, 10, 5), LocalTime.of(14, 30)),
        Dated(LocalDate.of(1999, 1, 31), LocalTime.of(9, 5, 7, 123_000_000))
      ),
      acceptedRawInputs = List("14:30", "14:30:00.", "23:59:59.123456789").map(time =>
        Json.obj("day" -> "2026-10-05".asJson, "time" -> time.asJson)
      ),
      rejectedPayloads = List("25:00", "9:30", "14:30Z", "14:30.").map(time =>
        Json.obj("day" -> "2026-10-05".asJson, "time" -> time.asJson)
      )
    )
    assertEquals(
      jsonSchemaOf(summon[Schema[LocalDate]]).hcursor.get[String]("format"),
      Right("date")
    )
  }

  test("DateTimeInterval: an object of epoch milliseconds, the order left to the codec") {
    val start = Instant.ofEpochMilli(1_700_000_000_000L)
    assertSchemaDocumentsCodec[DateTimeInterval](
      acceptedValues = List(built(DateTimeInterval.exclusive(start, start.plusMillis(1)))),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(
        Json.obj("start" -> 1.asJson),
        Json.obj("start" -> "2026-11-04T12:00:00Z".asJson, "end" -> 2.asJson),
        "2026-11-04".asJson
      )
    )
  }

  test("DateInterval: ISO dates with the exclusive end") {
    assertSchemaDocumentsCodec[DateInterval.Inclusive](
      acceptedValues = List(
        built(DateInterval.Inclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 3))),
        built(DateInterval.Inclusive.of(LocalDate.of(9999, 12, 31), LocalDate.of(9999, 12, 31)))
      ),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(
        Json.obj("start" -> "2026-11-01".asJson),
        Json.obj("start" -> "2026-11-01".asJson, "end" -> 1.asJson),
        Json.obj("start" -> "2026-11-01".asJson, "end" -> "10000-01-01".asJson),
        Json.obj("start" -> "2026-11-01".asJson, "end" -> "2026-11-32".asJson)
      )
    )
    assertSchemaDocumentsCodec[DateInterval.Exclusive](
      acceptedValues = List(
        built(DateInterval.Exclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 4)))
      ),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.obj("start" -> "2026-11-01".asJson))
    )
  }

  test("MonthInterval: yyyy-MM months with the exclusive end") {
    assertSchemaDocumentsCodec[MonthInterval.Inclusive](
      acceptedValues = List(
        built(MonthInterval.Inclusive.of(YearMonth.of(2026, 1), YearMonth.of(2026, 3))),
        built(MonthInterval.Inclusive.of(YearMonth.of(9999, 12), YearMonth.of(9999, 12)))
      ),
      acceptedRawInputs = Nil,
      rejectedPayloads = List("2026-1", "2026-13", "26-01", "2026-01-01").map(month =>
        Json.obj("start" -> month.asJson, "end" -> "2027-01".asJson)
      )
    )
    assertSchemaDocumentsCodec[MonthInterval.Exclusive](
      acceptedValues =
        List(built(MonthInterval.Exclusive.of(YearMonth.of(2026, 1), YearMonth.of(2026, 4)))),
      acceptedRawInputs = Nil,
      rejectedPayloads = List(Json.obj("start" -> "2026-01".asJson))
    )
  }

  test("TimeOfDayInterval: HH:mm times, an end before the start on the next day") {
    assertSchemaDocumentsCodec[TimeOfDayInterval](
      acceptedValues = List(
        built(TimeOfDayInterval.exclusive(LocalTime.of(9, 0), LocalTime.of(18, 0))),
        built(TimeOfDayInterval.exclusive(LocalTime.of(22, 0), LocalTime.of(2, 0, 30)))
      ),
      acceptedRawInputs = List(Json.obj("start" -> "22:00:00".asJson, "end" -> "02:00".asJson)),
      rejectedPayloads = List("9:00", "24:00", "10:00Z").map(time =>
        Json.obj("start" -> time.asJson, "end" -> "11:00".asJson)
      )
    )
  }
