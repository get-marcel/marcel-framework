package marcel.test

import java.time.Instant
import io.circe.{Decoder, Encoder, Json}
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.write.*
import marcel.effects.{Clock, SystemClock}
import marcel.i18n.{Locale, Messages}
import munit.FunSuite

class HexColorSpec extends FunSuite:
  final case class Colors(required: HexColor, optional: Option[HexColor]) derives MarcelCodec
  final case class Swatch(
      id: RefTo[Swatch],
      createdAt: Instant,
      updatedAt: Instant,
      color: HexColor,
      accent: Option[HexColor]
  ) extends Entity[Swatch] derives MarcelCodec, MarcelEntity

  private object SaveHexColor extends CommandSpec[Any, Unit, Colors, Unit]:
    def access: AccessRule[Any, Unit, Colors, Unit] = AccessRule.public[Any, Colors]
    def validate(args: Colors, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Colors, db: TypedDb[Any]): List[EventDraft] = Nil
  private object HexColorHandler extends CommandHandler[Any, Unit, Any, Colors, Unit](SaveHexColor):
    def handle(args: Colors, proof: Unit, ports: Any)(using
        TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = Right(Nil)

  test("hex colors normalize equivalent ASCII spellings"):
    assertEquals(HexColor.parse("#A0b1C2").map(_.value), Right("#a0b1c2"))
    assertEquals(HexColor.parse("#000000").map(_.value), Right("#000000"))
    assertEquals(HexColor.parse("#FFFFFF"), HexColor.parse("#ffffff"))
    assertEquals(
      List(HexColor.unsafe("#ffffff"), HexColor.unsafe("#000000")).sorted.map(_.value),
      List("#000000", "#ffffff")
    )

  test("the bounded grammar refuses CSS names, short hex, alpha and whitespace"):
    List(
      null,
      "",
      "red",
      "#123",
      "123456",
      "#1234567",
      "#12345678",
      "#gg0000",
      " #123456",
      "#123456\n",
      "#１２３４５６"
    ).foreach { raw =>
      assertEquals(HexColor.parse(raw), Left(HexColorError.InvalidFormat), raw)
    }
    assertEquals(HexColorError.InvalidFormat.code, "INVALID_HEX_COLOR")
    assertEquals(
      intercept[IllegalArgumentException](HexColor.unsafe("red")).getMessage,
      "INVALID_HEX_COLOR"
    )

  test("the codec reads uppercase and writes canonical strings without accepting other JSON types"):
    assertEquals(
      Decoder[HexColor].decodeJson(Json.fromString("#AABBCC")).map(_.value),
      Right("#aabbcc")
    )
    assertEquals(Encoder[HexColor].apply(HexColor.unsafe("#AABBCC")), Json.fromString("#aabbcc"))
    assertEquals(
      Decoder[HexColor].decodeJson(Json.fromString("red")).left.map(_.message),
      Left("INVALID_HEX_COLOR")
    )
    assert(Decoder[HexColor].decodeJson(Json.fromInt(123456)).isLeft)
    assert(Decoder[HexColor].decodeJson(Json.Null).isLeft)

  test("derived entities carry the constraint and pass the real boot-time schema check"):
    val entity = MarcelEntity.of[Swatch]
    assertEquals(entity.fieldConstraints.get("color"), Some(List(FieldConstraint.HexColor)))
    assertEquals(entity.fieldConstraints.get("accent"), Some(List(FieldConstraint.HexColor)))
    assertEquals(entity.fields.get("accent"), Some(FieldDef.Str(required = false)))
    assertEquals(EntitySchemaCheck.check(List(entity)), Nil)
    assertEquals(
      summon[FormField[HexColor]].draft(HexColor.unsafe("#ABCDEF"), Locale.PtBr),
      FieldDraft.Text("#abcdef")
    )
    assertEquals(summon[MarcelPrimitive[HexColor]].fieldDef(false), FieldDef.Str(required = false))

  test("raw field validation rejects a non-color without constraining plain strings"):
    assertEquals(
      FieldConstraint
        .validate("color", Json.fromString("red"), List(FieldConstraint.HexColor))
        .map(_.code.value),
      List("INVALID_HEX_COLOR")
    )
    assertEquals(
      FieldConstraint.validate("color", Json.fromString("#AABBCC"), List(FieldConstraint.HexColor)),
      Nil
    )
    assertEquals(FieldConstraint.validate("note", Json.fromString("red"), Nil), Nil)
    val error =
      FieldConstraint.validate("color", Json.fromString("red"), List(FieldConstraint.HexColor)).head
    assertEquals(Messages.source(error.message), "Choose a valid color")

  test("typed forms distinguish required absence, optional absence and malformed nonempty input"):
    val form = FormHandle[Colors](Locale.En)
    assertEquals(form.parse.left.map(_.map(_.code.value)), Left(List("REQUIRED_FIELD_MISSING")))
    val black = form.setDraft("required", "#000000")
    assertEquals(
      black.parse.map(args => (args.required.value, args.optional.map(_.value))),
      Right(("#000000", None))
    )
    val invalid = black.setDraft("optional", "red")
    assertEquals(
      invalid.parse.left.map(_.map {
        case ValidationError.Field(field, code, _) => (field, code.value)
        case error => fail(s"Expected a field error, got $error")
      }),
      Left(List(("optional", "INVALID_HEX_COLOR")))
    )
    assertEquals(
      invalid.setDraft("optional", "#AABBCC").parse.map(args => args.optional.map(_.value)),
      Right(Some("#aabbcc"))
    )

  test("the writer rejects malformed raw colors before accepting an entity event"):
    val entity = MarcelEntity.of[Swatch]
    def created(raw: String): Event = Event.EntityCreated(
      EventEnvelope(
        EventId("color-created"),
        Instant.ofEpochMilli(10L),
        TxnId("color-transaction"),
        None
      ),
      entity.name,
      Ref("color-1"),
      Map("color" -> Json.fromString(raw)),
      Version(1)
    )
    assertEquals(
      Writer.validateBatch(
        Map(entity.name -> entity),
        TypedDb.detached(Map.empty),
        List(created("#AABBCC"))
      ),
      Right(())
    )
    Writer.validateBatch(
      Map(entity.name -> entity),
      TypedDb.detached(Map.empty),
      List(created("red"))
    ) match
      case Left(WriterError.ValidationFailed(ValidationError.Field(field, code, _))) =>
        assertEquals((field, code.value), ("color", "INVALID_HEX_COLOR"))
      case other => fail(s"Expected an invalid color field, got $other")

  test("the real command argument boundary keeps the color code and translated message"):
    val result = HexColorHandler.handleFromJson(
      db = TypedDb.detached(Map.empty),
      argsJson = Json.obj("required" -> Json.fromString("red")),
      actor = None,
      ports = (),
      clock = SystemClock,
      authContext = (),
      reader = RowReader.EveryRow,
      shown = ShownRows.Unplaced
    )
    result match
      case Left(List(OperationError.Field(field, code, message, _))) =>
        assertEquals((field, code), ("required", "INVALID_HEX_COLOR"))
        assertEquals(Messages.source(message), "Choose a valid color")
        assertEquals(FrameworkCatalog.ptBr(message), "Escolha uma cor válida")
      case other => fail(s"Expected a translated color argument rejection, got $other")

  test("schema metadata round-trips its owning color constraint"):
    import SchemaWireCodecs.given
    val encoded = Encoder[FieldConstraint].apply(FieldConstraint.HexColor)
    assertEquals(encoded, Json.obj("kind" -> Json.fromString("hexColor")))
    assertEquals(Decoder[FieldConstraint].decodeJson(encoded), Right(FieldConstraint.HexColor))
    val document = SchemaEntityDoc.fromEntityDef(MarcelEntity.of[Swatch], Version(1))
    val decoded = Decoder[SchemaEntityDoc].decodeJson(Encoder[SchemaEntityDoc].apply(document))
    assertEquals(
      decoded.map(_.fieldConstraints.get("color")),
      Right(Some(List(FieldConstraint.HexColor)))
    )
