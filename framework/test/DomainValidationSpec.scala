package marcel.test

import java.time.Instant

import io.circe.{Codec, CursorOp, Decoder, Encoder, Json}
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.write.*
import marcel.i18n.Arg
import marcel.effects.{Clock, SystemClock}
import munit.FunSuite
import marcel.i18n.TestMessages

class DomainValidationSpec extends FunSuite:

  final case class Booking(
      id: RefTo[Booking],
      createdAt: Instant,
      updatedAt: Instant,
      name: NonEmptyString,
      capacity: PositiveInt,
      guests: NonNegativeInt,
      contact: Email
  ) extends Entity[Booking] derives MarcelCodec, MarcelEntity

  final case class Quota(
      id: RefTo[Quota],
      createdAt: Instant,
      updatedAt: Instant,
      name: NonEmptyString,
      maxBytes: PositiveLong,
      usedBytes: NonNegativeLong
  ) extends Entity[Quota] derives MarcelCodec, MarcelEntity

  final case class Product(
      id: RefTo[Product],
      createdAt: Instant,
      updatedAt: Instant,
      slug: Slug,
      website: UrlString,
      title: MinLengthString[3],
      summary: MaxLengthString[12],
      sku: LengthString[3, 12],
      rating: BoundedInt[1, 5],
      price: MoneyCents["USD"]
  ) extends Entity[Product] derives MarcelCodec, MarcelEntity

  object Booking:
    given MarcelValidator[Booking] with
      def validate(value: Booking): List[ValidationError] =
        if value.guests.value <= value.capacity.value then Nil
        else
          List(
            ValidationError.Field.fromRuntimeArgs(
              field = "guests",
              code = ValidationCode.fromServer("MUST_NOT_EXCEED_CAPACITY"),
              args = Map("capacity" -> Arg.Text(value.capacity.value.toString))
            )
          )

  final case class AddGuestArgs(name: NonEmptyString, partySize: PositiveInt) derives Codec.AsObject

  private object AddGuestCommand extends CommandSpec[Any, Unit, AddGuestArgs, Unit]:
    override val name: CommandName = CommandName("AddGuest")
    def access: AccessRule[Any, Unit, AddGuestArgs, Unit] = AccessRule.public[Any, AddGuestArgs]
    def validate(args: AddGuestArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: AddGuestArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private object AddGuestHandler
      extends CommandHandler[Any, Unit, Any, AddGuestArgs, Unit](AddGuestCommand):
    def handle(args: AddGuestArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(List(EventDraft.EntityCreated(EntityName("shouldNotRun"), Map.empty)))

  final case class RangeArgs(start: Int, end: Int) derives Codec.AsObject

  object RangeArgs:
    given MarcelValidator[RangeArgs] =
      MarcelValidator.rules(
        Validate[RangeArgs]
          .field(_.end)
          .isAtLeast(_.start, ValidationCode.fromServer("MUST_BE_AFTER_START"))
      )

  final case class MultiInvalidArgs(name: String, capacity: Int) derives Codec.AsObject

  object MultiInvalidArgs:
    given MarcelValidator[MultiInvalidArgs] =
      MarcelValidator[MultiInvalidArgs] { value =>
        List(
          Option.when(value.name.trim.isEmpty)(
            ValidationError.Field("name", ValidationCode.MustBeNonEmpty)
          ),
          Option.when(value.capacity <= 0)(
            ValidationError.Field("capacity", ValidationCode.MustBePositive)
          )
        ).flatten
      }

  private object RangeCommand extends CommandSpec[Any, Unit, RangeArgs, Unit]:
    override val name: CommandName = CommandName("Range")
    def access: AccessRule[Any, Unit, RangeArgs, Unit] = AccessRule.public[Any, RangeArgs]
    def validate(args: RangeArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: RangeArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private object RangeHandler extends CommandHandler[Any, Unit, Any, RangeArgs, Unit](RangeCommand):
    def handle(args: RangeArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(Nil)

  private object MultiInvalidCommand extends CommandSpec[Any, Unit, MultiInvalidArgs, Unit]:
    override val name: CommandName = CommandName("MultiInvalid")
    def access: AccessRule[Any, Unit, MultiInvalidArgs, Unit] =
      AccessRule.public[Any, MultiInvalidArgs]
    def validate(args: MultiInvalidArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: MultiInvalidArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private object MultiInvalidHandler
      extends CommandHandler[Any, Unit, Any, MultiInvalidArgs, Unit](MultiInvalidCommand):
    def handle(args: MultiInvalidArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(Nil)

  private def eventEnvelope(id: String): EventEnvelope =
    EventEnvelope(
      id = EventId(id),
      t = Instant.ofEpochMilli(10L),
      txn = TxnId("txn"),
      causation = None
    )

  private def created(data: Map[String, Json]): Event =
    Event.EntityCreated(
      eventEnvelope("booking-1"),
      EntityName("booking"),
      Ref("booking-1"),
      data,
      Version(1)
    )

  private def updated(ref: String, data: Map[String, Json]): Event =
    Event.FieldUpdated(
      eventEnvelope("update-" + ref),
      EntityName("booking"),
      Ref(ref),
      data,
      Version(1)
    )

  private val bookingDef: EntityDef[Booking] = MarcelEntity.of[Booking]
  private val quotaDef: EntityDef[Quota] = MarcelEntity.of[Quota]
  private val productDef: EntityDef[Product] = MarcelEntity.of[Product]
  private val bookingDefs: Map[EntityName, EntityDef[?]] =
    Map(bookingDef.name -> bookingDef)

  private val validBookingData: Map[String, Json] =
    Map(
      "name" -> Json.fromString("Dinner"),
      "capacity" -> Json.fromInt(4),
      "guests" -> Json.fromInt(2),
      "contact" -> Json.fromString("host@example.com")
    )

  private val existingBooking: RawDb =
    Projection.applyEvent(Map.empty, created(validBookingData), bookingDefs)

  private def assertValidationFailure(
      events: List[Event],
      expectedField: String,
      expectedCode: String,
      state: RawDb = Map.empty
  ): Unit =
    Writer.validateBatch(bookingDefs, TypedDb.detached(state), events) match
      case Left(WriterError.ValidationFailed(ValidationError.Field(field, code, _))) =>
        assertEquals(field, expectedField)
        assertEquals(code.value, expectedCode)
      case Left(other) =>
        fail(s"expected ValidationFailed($expectedField, $expectedCode), got $other")
      case Right(()) =>
        fail(s"expected ValidationFailed($expectedField, $expectedCode), got Right(())")

  test("NonEmptyString.parseOrElse hands back a value, never an Either"):
    val fallback = NonEmptyString.unsafe("Sem nome")
    assertEquals(NonEmptyString.parseOrElse("  Alice  ", fallback).value, "  Alice  ")
    assertEquals(NonEmptyString.parseOrElse("   ", fallback).value, "Sem nome")
    assertEquals(NonEmptyString.parseOrElse("", fallback).value, "Sem nome")
    assertEquals(NonEmptyString.parseOrElse(null, fallback).value, "Sem nome")

  test("domain primitives parse and normalize at the boundary"):
    assertEquals(NonEmptyString.parse("Alice").map(_.value), Right("Alice"))
    assertEquals(NonEmptyString.parse("  "), Left(DomainPrimitiveFailure.MustBeNonEmpty))
    assertEquals(PositiveInt.parse(1).map(_.value), Right(1))
    assertEquals(PositiveInt.parse(0), Left(DomainPrimitiveFailure.MustBePositive))
    assertEquals(NonNegativeInt.parse(0).map(_.value), Right(0))
    assertEquals(NonNegativeInt.parse(-1), Left(DomainPrimitiveFailure.MustBeNonNegative))
    assertEquals(PositiveLong.parse(1L).map(_.value), Right(1L))
    assertEquals(PositiveLong.parse(0L), Left(DomainPrimitiveFailure.MustBePositive))
    assertEquals(NonNegativeLong.parse(0L).map(_.value), Right(0L))
    assertEquals(NonNegativeLong.parse(-1L), Left(DomainPrimitiveFailure.MustBeNonNegative))
    assertEquals(MinLengthString.parse[3]("abc").map(_.value), Right("abc"))
    assertEquals(MinLengthString.parse[3]("ab"), Left(DomainPrimitiveFailure.MinLength))
    assertEquals(MaxLengthString.parse[3]("abc").map(_.value), Right("abc"))
    assertEquals(MaxLengthString.parse[3]("abcd"), Left(DomainPrimitiveFailure.MaxLength))
    assertEquals(LengthString.parse[2, 4]("abc").map(_.value), Right("abc"))
    assertEquals(LengthString.parse[2, 4]("a"), Left(DomainPrimitiveFailure.LengthOutOfRange))
    assertEquals(LengthString.parse[2, 4]("abcde"), Left(DomainPrimitiveFailure.LengthOutOfRange))
    assertEquals(BoundedInt.parse[1, 5](3).map(_.value), Right(3))
    assertEquals(BoundedInt.parse[1, 5](0), Left(DomainPrimitiveFailure.MustBeBetween))
    assertEquals(
      UrlString.parse(" https://example.com/docs ").map(_.value),
      Right("https://example.com/docs")
    )
    assertEquals(UrlString.parse("ftp://example.com"), Left(DomainPrimitiveFailure.InvalidUrl))
    assertEquals(Slug.parse("hello-world-1").map(_.value), Right("hello-world-1"))
    assertEquals(Slug.parse("Hello World"), Left(DomainPrimitiveFailure.InvalidSlug))
    assertEquals(MoneyCents.parse["USD"](0L).map(_.value), Right(0L))
    assertEquals(MoneyCents.parse["USD"](-1L), Left(DomainPrimitiveFailure.MustBeNonNegative))

  test("UrlString literal accepts an absolute http(s) URL"):
    assertEquals(UrlString("https://wa.me/5511999999999").value, "https://wa.me/5511999999999")

  test("UrlString literal rejects an internal path and a non-literal at compile time"):
    val internal = compiletime.testing.typeCheckErrors("""UrlString("/recipes")""")
    assertEquals(
      internal.map(_.message),
      List(
        "\"/recipes\" is not an absolute http(s) URL. For a page of this app use AppRoutes.table.urlFor[Page.X]"
      )
    )
    val hash = compiletime.testing.typeCheckErrors("""UrlString("#/recipes")""")
    assert(hash.exists(_.message.contains("is not an absolute http(s) URL")), hash.map(_.message))
    val runtime = compiletime.testing.typeCheckErrors(
      """val raw = "https://example.com"; UrlString(raw)"""
    )
    assertEquals(
      runtime.map(_.message),
      List("UrlString(...) takes a string literal; parse runtime values with UrlString.parse")
    )

  test("domain primitive codecs reject invalid persisted JSON"):
    assert(Decoder[NonEmptyString].decodeJson(Json.fromString("")).isLeft)
    assert(Decoder[PositiveInt].decodeJson(Json.fromInt(0)).isLeft)
    assert(Decoder[NonNegativeInt].decodeJson(Json.fromInt(-1)).isLeft)
    assert(Decoder[PositiveLong].decodeJson(Json.fromLong(0L)).isLeft)
    assert(Decoder[NonNegativeLong].decodeJson(Json.fromLong(-1L)).isLeft)
    assert(Decoder[MaxLengthString[3]].decodeJson(Json.fromString("abcd")).isLeft)
    assert(Decoder[LengthString[2, 3]].decodeJson(Json.fromString("a")).isLeft)
    assert(Decoder[LengthString[2, 3]].decodeJson(Json.fromString("abcd")).isLeft)
    assert(Decoder[BoundedInt[1, 5]].decodeJson(Json.fromInt(6)).isLeft)
    assert(Decoder[UrlString].decodeJson(Json.fromString("not-url")).isLeft)
    assert(Decoder[Slug].decodeJson(Json.fromString("Bad Slug")).isLeft)
    assert(Decoder[MoneyCents["USD"]].decodeJson(Json.fromLong(-1L)).isLeft)
    assertEquals(Encoder[PositiveInt].apply(PositiveInt.unsafe(7)), Json.fromInt(7))
    assertEquals(Encoder[PositiveLong].apply(PositiveLong.unsafe(7L)), Json.fromLong(7L))
    assertEquals(Encoder[MoneyCents["USD"]].apply(MoneyCents.unsafe["USD"](7L)), Json.fromLong(7L))

  test("MarcelEntity derives FieldDef shape and atomic field constraints from primitives"):
    assertEquals(bookingDef.fields("name"), FieldDef.Str(required = true, default = None))
    assertEquals(
      bookingDef.fields("capacity"),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(
      bookingDef.fields("guests"),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(bookingDef.fields("contact"), FieldDef.Str(required = true, default = None))
    assertEquals(bookingDef.fieldConstraints("name"), List(FieldConstraint.NonBlank))
    assertEquals(bookingDef.fieldConstraints("capacity"), List(FieldConstraint.Positive))
    assertEquals(bookingDef.fieldConstraints("guests"), List(FieldConstraint.NonNegative))
    assertEquals(bookingDef.fieldConstraints("contact"), List(FieldConstraint.Email))
    assertEquals(quotaDef.fields("name"), FieldDef.Str(required = true, default = None))
    assertEquals(
      quotaDef.fields("maxBytes"),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(
      quotaDef.fields("usedBytes"),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(quotaDef.fieldConstraints("name"), List(FieldConstraint.NonBlank))
    assertEquals(quotaDef.fieldConstraints("maxBytes"), List(FieldConstraint.Positive))
    assertEquals(quotaDef.fieldConstraints("usedBytes"), List(FieldConstraint.NonNegative))
    assertEquals(productDef.fields("slug"), FieldDef.Str(required = true, default = None))
    assertEquals(productDef.fields("website"), FieldDef.Str(required = true, default = None))
    assertEquals(productDef.fields("title"), FieldDef.Str(required = true, default = None))
    assertEquals(productDef.fields("summary"), FieldDef.Str(required = true, default = None))
    assertEquals(
      productDef.fields("rating"),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(
      productDef.fields("price"),
      FieldDef.Money(required = true, currency = "USD", default = None)
    )
    assertEquals(productDef.fieldConstraints("slug"), List(FieldConstraint.Slug))
    assertEquals(productDef.fieldConstraints("website"), List(FieldConstraint.Url))
    assertEquals(productDef.fieldConstraints("title"), List(FieldConstraint.MinLength(3)))
    assertEquals(productDef.fieldConstraints("summary"), List(FieldConstraint.MaxLength(12)))
    assertEquals(productDef.fieldConstraints("rating"), List(FieldConstraint.Between(1, 5)))
    assertEquals(productDef.fieldConstraints("price"), List(FieldConstraint.NonNegative))

  test("unsafe constructors validate eagerly and throw on bad input"):
    val _ = intercept[IllegalArgumentException](NonEmptyString.unsafe("   "))
    val _ = intercept[IllegalArgumentException](PositiveInt.unsafe(0))
    val _ = intercept[IllegalArgumentException](NonNegativeInt.unsafe(-1))
    val _ = intercept[IllegalArgumentException](PositiveLong.unsafe(0L))
    val _ = intercept[IllegalArgumentException](NonNegativeLong.unsafe(-1L))
    val _ = intercept[IllegalArgumentException](Email.unsafe("not-an-email"))
    val _ = intercept[IllegalArgumentException](UrlString.unsafe("ftp://x.com"))
    val _ = intercept[IllegalArgumentException](Slug.unsafe("Bad Slug"))
    val _ = intercept[IllegalArgumentException](MinLengthString.unsafe[3]("ab"))
    val _ = intercept[IllegalArgumentException](MaxLengthString.unsafe[3]("abcd"))
    val _ = intercept[IllegalArgumentException](BoundedInt.unsafe[1, 5](6))
    val _ = intercept[IllegalArgumentException](MoneyCents.unsafe["USD"](-1L))

  test("unsafe constructors normalize exactly like parse"):
    assertEquals(Email.unsafe("  ALICE@X.com ").value, "alice@x.com")
    assertEquals(NonEmptyString.unsafe("  hi  ").value, "  hi  ")

  // The string primitives are pure constraints: they answer yes/no about the raw value and hand it
  // back untouched. Whitespace-only is the one input they all read as absence — that is what a
  // browser sends for an unfilled field — and normalization is the input layer's job
  // (`SchemaForm.coerce` trims) or a canonical primitive's (`Email`, `Slug`).
  test("string primitives reject a whitespace-only value as absent"):
    assertEquals(NonEmptyString.parse(" "), Left(DomainPrimitiveFailure.MustBeNonEmpty))
    assertEquals(NonEmptyString.parse("\t\n"), Left(DomainPrimitiveFailure.MustBeNonEmpty))
    assertEquals(NonEmptyString.parse("\u3000"), Left(DomainPrimitiveFailure.MustBeNonEmpty))
    assertEquals(MinLengthString.parse[2]("  "), Left(DomainPrimitiveFailure.MinLength))
    assertEquals(MinLengthString.parse[2]("\u3000\u3000"), Left(DomainPrimitiveFailure.MinLength))
    assertEquals(MinLengthString.parse[1]("        "), Left(DomainPrimitiveFailure.MinLength))
    assertEquals(LengthString.parse[2, 100]("  "), Left(DomainPrimitiveFailure.LengthOutOfRange))
    assertEquals(
      LengthString.parse[8, 24]("        "),
      Left(DomainPrimitiveFailure.LengthOutOfRange)
    )

  test("a minimum of zero is a pure length bound, so blank stays valid there"):
    assertEquals(MaxLengthString.parse[3]("  ").map(_.value), Right("  "))
    assertEquals(LengthString.parse[0, 10]("   ").map(_.value), Right("   "))
    assertEquals(MinLengthString.parse[0]("  ").map(_.value), Right("  "))

  test("string primitives never rewrite the value they accept"):
    assertEquals(NonEmptyString.parse(" ab ").map(_.value), Right(" ab "))
    assertEquals(MinLengthString.parse[2](" ab ").map(_.value), Right(" ab "))
    assertEquals(MaxLengthString.parse[8](" ab ").map(_.value), Right(" ab "))
    assertEquals(LengthString.parse[2, 8](" ab ").map(_.value), Right(" ab "))

  test("length bounds count the raw value, surrounding whitespace included"):
    assertEquals(MinLengthString.parse[4](" ab ").map(_.value), Right(" ab "))
    assertEquals(MinLengthString.parse[5](" ab "), Left(DomainPrimitiveFailure.MinLength))
    assertEquals(MaxLengthString.parse[4](" ab ").map(_.value), Right(" ab "))
    assertEquals(MaxLengthString.parse[3](" ab "), Left(DomainPrimitiveFailure.MaxLength))
    assertEquals(LengthString.parse[4, 4](" ab ").map(_.value), Right(" ab "))
    assertEquals(LengthString.parse[1, 3](" ab "), Left(DomainPrimitiveFailure.LengthOutOfRange))

  test("blank rejection reaches the codecs, so a blank in the log fails replay"):
    assert(Decoder[NonEmptyString].decodeJson(Json.fromString("  ")).isLeft)
    assert(Decoder[MinLengthString[2]].decodeJson(Json.fromString("  ")).isLeft)
    assert(Decoder[LengthString[2, 100]].decodeJson(Json.fromString("  ")).isLeft)
    assertEquals(
      Decoder[LengthString[2, 100]].decodeJson(Json.fromString(" ab ")).map(_.value),
      Right(" ab ")
    )

  test("unsafe constructors reject blank exactly like parse"):
    val _ = intercept[IllegalArgumentException](MinLengthString.unsafe[2]("  "))
    val _ = intercept[IllegalArgumentException](LengthString.unsafe[2, 100]("  "))

  test("domain primitives expose ordering for sorted UI and validation helpers"):
    val sizes = List(PositiveLong.unsafe(10L), PositiveLong.unsafe(1L), PositiveLong.unsafe(5L))
    assertEquals(sizes.sorted.map(_.value), List(1L, 5L, 10L))
    val names = List(NonEmptyString.unsafe("B"), NonEmptyString.unsafe("A"))
    assertEquals(names.sorted.map(_.value), List("A", "B"))

  test("MarcelEntity stores a companion object validator when one exists"):
    val valid = Booking(
      id = RefTo("b1"),
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      name = NonEmptyString.unsafe("Dinner"),
      capacity = PositiveInt.unsafe(4),
      guests = NonNegativeInt.unsafe(2),
      contact = Email.unsafe("host@example.com")
    )
    val invalid = valid.copy(guests = NonNegativeInt.unsafe(5))
    assertEquals(bookingDef.validator.validate(valid), Nil)
    assertEquals(
      bookingDef.validator.validate(invalid).map(_.code.value),
      List("MUST_NOT_EXCEED_CAPACITY")
    )

  test("MarcelValidator rules DSL supports object-level cross-field validation"):
    val validator = summon[MarcelValidator[RangeArgs]]
    assertEquals(validator.validate(RangeArgs(1, 2)), Nil)
    assertEquals(
      validator.validate(RangeArgs(2, 1)),
      List(ValidationError.Field("end", ValidationCode.fromServer("MUST_BE_AFTER_START")))
    )

  test("parameterized primitive metadata rejects impossible singleton constraints at compile time"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.forms.*
      import marcel.values.*
      val _ = summon[MarcelPrimitive[BoundedInt[10, 1]]]
    """)
    assert(errors.nonEmpty, "expected invalid BoundedInt range to fail compile")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("BoundedInt min must be <= max"),
      s"error should explain invalid range, got: $msg"
    )
    val minErrors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.forms.*
      import marcel.values.*
      val _ = summon[MarcelPrimitive[MinLengthString[0]]]
    """)
    assert(minErrors.nonEmpty, "expected invalid MinLengthString to fail compile")
    val maxErrors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.forms.*
      import marcel.values.*
      val _ = summon[MarcelPrimitive[MaxLengthString[-1]]]
    """)
    assert(maxErrors.nonEmpty, "expected invalid MaxLengthString to fail compile")
    val moneyErrors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.forms.*
      import marcel.values.*
      val _ = summon[MarcelPrimitive[MoneyCents[""]]]
    """)
    assert(moneyErrors.nonEmpty, "expected blank MoneyCents currency to fail compile")
    val lengthErrors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.forms.*
      import marcel.values.*
      val _ = summon[MarcelPrimitive[LengthString[5, 2]]]
    """)
    assert(lengthErrors.exists(_.message.contains("LengthString min must be <= max")))

  test("object validator DSL only accepts direct field selectors at compile time"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.forms.*

      final case class Args(start: Int, end: Int) derives Codec.AsObject

      val validator =
        MarcelValidator.rules(
          Validate[Args]
            .field(a => a.end + 1)
            .satisfies(ValidationCode.fromServer("BAD"))(_ > 0)
        )
    """)
    assert(errors.nonEmpty, "expected derived selector to fail compile")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("Marcel form fields must be selected directly"),
      s"error should point to direct field selector usage, got: $msg"
    )

  test("validation errors and rules reject raw string codes at compile time"):
    val fieldErrors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.forms.*
      val _ = ValidationError.Field("name", "MUST_BE_NON_EMPTY")
    """)
    assert(fieldErrors.nonEmpty, "expected raw ValidationError field code to fail compile")

    val ruleErrors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.forms.*

      final case class Args(name: String) derives Codec.AsObject

      val validator =
        MarcelValidator.rules(
          Validate[Args].field(_.name).satisfies("MUST_BE_NON_EMPTY")(_.nonEmpty)
        )
    """)
    assert(ruleErrors.nonEmpty, "expected raw validation rule code to fail compile")

    val customErrors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.forms.*
      val _ = ValidationCode.custom("not_upper_snake", app.Copy.tooManyGuests)
    """)
    assert(customErrors.nonEmpty, "expected invalid custom validation code to fail compile")
    assert(
      customErrors.map(_.message).mkString("\n").contains("UPPER_SNAKE_CASE"),
      "expected invalid custom validation code to explain format"
    )

    // A code that arrives from the SERVER is a runtime string, so it is lenient by construction:
    // a client must render whatever the server sent rather than throw inside a view.
    assertEquals(ValidationCode.fromServer("not_upper_snake").value, "not_upper_snake")

  test("writer enforces primitive constraints on EntityCreated"):
    assertValidationFailure(
      List(created(validBookingData.updated("name", Json.fromString("")))),
      expectedField = "name",
      expectedCode = "MUST_BE_NON_EMPTY"
    )
    assertValidationFailure(
      List(created(validBookingData.updated("capacity", Json.fromInt(0)))),
      expectedField = "capacity",
      expectedCode = "MUST_BE_POSITIVE"
    )
    assertValidationFailure(
      List(created(validBookingData.updated("guests", Json.fromInt(-1)))),
      expectedField = "guests",
      expectedCode = "MUST_BE_NON_NEGATIVE"
    )
    assertValidationFailure(
      List(created(validBookingData.updated("contact", Json.fromString("not-email")))),
      expectedField = "contact",
      expectedCode = "INVALID_EMAIL"
    )

  test("writer can aggregate independent field constraint errors"):
    val result = Writer.validateBatchErrors(
      bookingDefs,
      TypedDb.detached(Map.empty),
      List(
        created(
          validBookingData
            .updated("name", Json.fromString(""))
            .updated("capacity", Json.fromInt(0))
            .updated("guests", Json.fromInt(-1))
            .updated("contact", Json.fromString("not-email"))
        )
      )
    )
    result match
      case Left(errors) =>
        assertEquals(
          errors.map(_.code),
          List("MUST_BE_NON_EMPTY", "MUST_BE_POSITIVE", "MUST_BE_NON_NEGATIVE", "INVALID_EMAIL")
        )
      case other => fail(s"expected aggregate writer validation errors, got $other")

  test("writer enforces object-level validator on create and update"):
    assertValidationFailure(
      List(created(validBookingData.updated("guests", Json.fromInt(5)))),
      expectedField = "guests",
      expectedCode = "MUST_NOT_EXCEED_CAPACITY"
    )
    assertValidationFailure(
      List(updated("booking-1", Map("guests" -> Json.fromInt(5)))),
      expectedField = "guests",
      expectedCode = "MUST_NOT_EXCEED_CAPACITY",
      state = existingBooking
    )

  test("writer accepts valid primitive fields and object-level invariants"):
    assertEquals(
      Writer
        .validateBatch(bookingDefs, TypedDb.detached(Map.empty), List(created(validBookingData))),
      Right(())
    )
    assertEquals(
      Writer.validateBatch(
        bookingDefs,
        TypedDb.detached(existingBooking),
        List(updated("booking-1", Map("guests" -> Json.fromInt(3))))
      ),
      Right(())
    )

  test("writer rejects an undecodable record with its decode cause and the form shape"):
    val namelessBooking =
      Projection.applyEvent(Map.empty, created(validBookingData - "name"), bookingDefs)
    val guestsUpdate = updated("booking-1", Map("guests" -> Json.fromInt(3)))
    Writer.validateBatch(bookingDefs, TypedDb.detached(namelessBooking), List(guestsUpdate)) match
      case Left(
            rejection @ WriterError.UndecodableCandidate(
              entity,
              UnstorableRecord.Undecodable(failure)
            )
          ) =>
        assertEquals(entity, EntityName("booking"))
        assertEquals(failure.cause.history, List(CursorOp.DownField("name")))
        assertEquals(
          rejection.toOperationError,
          OperationError.Form(
            "INVALID_FORM",
            ValidationCode.InvalidForm.message,
            Some("DecodingFailure at .name: Missing required field")
          )
        )
      case other => fail(s"expected UndecodableCandidate, got $other")

  test("writer rejects a value that its codec writes in a form the field's column cannot hold"):
    val entity = EntityName("seat")
    val seat = EntityDef[Json](
      entity,
      Map("size" -> FieldDef.Num(required = true, NumberKind.Integer))
    )(using
      Decoder.decodeJson.map(_.deepMerge(Json.obj("size" -> Json.fromString("1")))),
      Encoder.encodeJson
    )
    val event = Event.EntityCreated(
      EventEnvelope(EventId("e1"), Instant.EPOCH, TxnId("t1"), None),
      entity,
      Ref("s1"),
      Map("size" -> Json.fromInt(1)),
      Version(1)
    )
    Writer.validateBatch(Map(entity -> seat), TypedDb.detached(Map.empty), List(event)) match
      case Left(
            WriterError.UndecodableCandidate(rejected, UnstorableRecord.ValueUnheld(field))
          ) =>
        assertEquals((rejected, field), (entity, "size"))
      case other => fail(s"expected UndecodableCandidate, got $other")

  test("command handler rejects primitive arg decode failures before handle runs"):
    val result = AddGuestHandler.handleFromJson(
      db = TypedDb.detached(Map.empty),
      argsJson = Json.obj("name" -> Json.fromString(""), "partySize" -> Json.fromInt(2)),
      actor = None,
      ports = (),
      clock = SystemClock,
      authContext = (),
      reader = RowReader.EveryRow,
      shown = ShownRows.Unplaced
    )
    result match
      case Left(List(OperationError.Field("name", NonEmptyString.Code, _, _))) => ()
      case other => fail(s"expected field decode rejection, got $other")

  test("command handler runs object-level arg validator before handle"):
    val result = RangeHandler.handleFromJson(
      db = TypedDb.detached(Map.empty),
      argsJson = Json.obj("start" -> Json.fromInt(10), "end" -> Json.fromInt(2)),
      actor = None,
      ports = (),
      clock = SystemClock,
      authContext = (),
      reader = RowReader.EveryRow,
      shown = ShownRows.Unplaced
    )
    result match
      case Left(List(OperationError.Field("end", "MUST_BE_AFTER_START", _, _))) => ()
      case other => fail(s"expected object-level arg validation rejection, got $other")

  test("command handler can aggregate multiple object-level arg validation errors"):
    val result = MultiInvalidHandler.handleFromJson(
      db = TypedDb.detached(Map.empty),
      argsJson = Json.obj("name" -> Json.fromString("   "), "capacity" -> Json.fromInt(0)),
      actor = None,
      ports = (),
      clock = SystemClock,
      authContext = (),
      reader = RowReader.EveryRow,
      shown = ShownRows.Unplaced
    )
    result match
      case Left(errors) =>
        assertEquals(errors.map(_.code), List("MUST_BE_NON_EMPTY", "MUST_BE_POSITIVE"))
      case other => fail(s"expected aggregated arg validation rejection, got $other")

  test("ValidationError params ride the message as arguments"):
    val err =
      ValidationError.Field
        .fromRuntimeArgs(
          "capacity",
          ValidationCode.fromDefinition("MUST_BE_AT_MOST", app.Copy.atMost),
          Map("max" -> Arg.Text("4"))
        )
        .toOperationError
    assertEquals(err.code, "MUST_BE_AT_MOST")
    assertEquals(
      OperationError.message(err),
      TestMessages.text("At most {max}", "max" -> "4")
    )
    assertEquals(OperationError.sourceText(err), "At most 4")

  // Validate.isGreaterThan — the STRICT sibling of isAtLeast. The whole point of
  // having both is the behavior at equality, so that is what these pin.

  private val strictlyAfterStart: ValidationRule[RangeArgs] =
    Validate[RangeArgs]
      .field(_.end)
      .isGreaterThan(_.start, ValidationCode.fromServer("MUST_BE_STRICTLY_AFTER_START"))

  test("isGreaterThan accepts a value strictly above the other field"):
    assertEquals(strictlyAfterStart.validate(RangeArgs(1, 2)), Nil)

  test("isGreaterThan rejects equal values, where isAtLeast accepts them"):
    val equalEndpoints = RangeArgs(3, 3)
    assertEquals(summon[MarcelValidator[RangeArgs]].validate(equalEndpoints), Nil)
    assertEquals(
      strictlyAfterStart.validate(equalEndpoints),
      List(ValidationError.Field("end", ValidationCode.fromServer("MUST_BE_STRICTLY_AFTER_START")))
    )

  test("isGreaterThan rejects a value below the other field"):
    assertEquals(
      strictlyAfterStart.validate(RangeArgs(5, 1)),
      List(ValidationError.Field("end", ValidationCode.fromServer("MUST_BE_STRICTLY_AFTER_START")))
    )

  test("isGreaterThan attributes the error to the SELECTED field, not the compared one"):
    strictlyAfterStart.validate(RangeArgs(5, 1)) match
      case ValidationError.Field(field, _, _) :: Nil => assertEquals(field, "end")
      case other => fail(s"expected exactly one field error on 'end', got: $other")

  test("isGreaterThan carries the params the rule computes from both values"):
    val withParams = Validate[RangeArgs]
      .field(_.end)
      .isGreaterThan(
        _.start,
        ValidationCode.fromServer("MUST_BE_STRICTLY_AFTER_START"),
        (end, start) =>
          marcel.i18n.CopyArgs.of[EmptyTuple](
            Map(
              "end" -> Arg.Text(end.toString),
              "start" -> Arg.Text(start.toString)
            )
          )
      )
    assertEquals(
      withParams.validate(RangeArgs(5, 1)),
      List(
        ValidationError.Field.fromRuntimeArgs(
          "end",
          ValidationCode.fromServer("MUST_BE_STRICTLY_AFTER_START"),
          Map("end" -> Arg.Text("1"), "start" -> Arg.Text("5"))
        )
      )
    )

  test("isGreaterThan params are not computed on the passing path"):
    var paramsComputed = 0
    val counting = Validate[RangeArgs]
      .field(_.end)
      .isGreaterThan(
        _.start,
        ValidationCode.fromServer("MUST_BE_STRICTLY_AFTER_START"),
        (_, _) =>
          paramsComputed += 1
          marcel.i18n.CopyArgs.of[EmptyTuple](Map.empty)
      )
    assertEquals(counting.validate(RangeArgs(1, 2)), Nil)
    assertEquals(paramsComputed, 0)
    val _ = counting.validate(RangeArgs(2, 1))
    assertEquals(paramsComputed, 1)

  // The singleton guards' MESSAGES, not just "it failed to compile". A guard that
  // fires with the wrong text sends the app author hunting the wrong bound.

  test("requirePositive names the primitive and the positivity requirement"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.forms.*
      import marcel.values.*
      val _ = summon[MarcelPrimitive[MinLengthString[0]]]
    """)
    assert(
      errors.exists(_.message.contains("MinLengthString must be a positive singleton Int")),
      s"got: ${errors.map(_.message).mkString("\n")}"
    )

  test("requireNonNegative names the primitive and the non-negativity requirement"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.forms.*
      import marcel.values.*
      val _ = summon[MarcelPrimitive[MaxLengthString[-1]]]
    """)
    assert(
      errors.exists(_.message.contains("MaxLengthString must be a non-negative singleton Int")),
      s"got: ${errors.map(_.message).mkString("\n")}"
    )

  test("requireNonEmptyString names the MoneyCents currency parameter"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.forms.*
      import marcel.values.*
      val _ = summon[MarcelPrimitive[MoneyCents[""]]]
    """)
    assert(
      errors.exists(_.message.contains("MoneyCents currency must be a non-empty singleton String")),
      s"got: ${errors.map(_.message).mkString("\n")}"
    )

  test("requireRange labels the LengthString bound it is checking"):
    val negativeMin = scala.compiletime.testing.typeCheckErrors("""
      import marcel.forms.*
      import marcel.values.*
      val _ = summon[MarcelPrimitive[LengthString[-1, 5]]]
    """)
    assert(
      negativeMin.exists(_.message.contains("LengthString min must be a non-negative singleton")),
      s"got: ${negativeMin.map(_.message).mkString("\n")}"
    )

  test("a satisfied singleton guard compiles and yields the expected constraints"):
    // The negative cases above are only meaningful if the positive one still goes through.
    assertEquals(
      summon[MarcelPrimitive[LengthString[0, 5]]].constraints,
      List(FieldConstraint.MinLength(0), FieldConstraint.MaxLength(5))
    )
