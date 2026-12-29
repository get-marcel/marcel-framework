package marcel.test

import java.time.Instant

import io.circe.{Codec, CursorOp, Decoder, DecodingFailure, Encoder, Json}
import java.time.LocalTime
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.policy.*
import marcel.runtime.*
import marcel.server.*
import marcel.values.*
import marcel.effects.CommandPortRegistry
import munit.FunSuite

/** Unit tests for `EntitySchemaCheck`. The check runs in two places: `Runtime.create` runs it at
  * boot (failure aborts boot — see `EntitySchemaCheckBootSpec` below), and the skeleton ships a
  * `SchemaSelfCheckSpec` test that runs `EntitySchemaCheck.check(Schema.entitiesOf[Schema])` in
  * every app's test suite so misconfigurations surface during the agent's compile+test loop. These
  * tests cover the helper itself.
  */
class EntitySchemaCheckSpec extends FunSuite:

  enum BadRole derives Codec.AsObject:
    case User, Assistant

  case class BadMessage(
      id: RefTo[BadMessage],
      createdAt: Instant,
      updatedAt: Instant,
      role: BadRole,
      content: String
  ) extends Entity[BadMessage] derives MarcelCodec, MarcelEntity

  test("flags an enum field that derives Codec.AsObject") {
    val ed = MarcelEntity.of[BadMessage]
    val errors = EntitySchemaCheck.check(List(ed))
    assertEquals(errors.size, 1, s"expected 1 error, got: $errors")
    val msg = errors.head
    assert(msg.contains("badMessage"), s"error should name the entity, got: $msg")
    assert(
      msg.contains("decoder rejected synthesized sample"),
      s"expected decoder failure (Codec.AsObject can't decode a plain string), got: $msg"
    )
    assert(
      msg.contains("EnumCodec") || msg.contains("Codec.AsObject"),
      s"error should hint at the fix or the cause, got: $msg"
    )
  }

  test("the codec of every enum field of a system entity reads the plain string of each case"):
    def refusedCases(definition: EntityDef[?]): List[(String, String)] =
      for
        case (field, FieldDef.Enum(_, _, values, _)) <- definition.fields.toList
        value <- values
        refusal <- definition.decoder
          .decodeAccumulating(Json.obj(field -> Json.fromString(value)).hcursor)
          .fold(_.toList, _ => Nil)
        if CursorOp.opsToPath(refusal.history) == s".$field"
      yield field -> value
    assertEquals(Runtime.systemEntities.flatMap(refusedCases), Nil)
    assertEquals(
      refusedCases(MarcelEntity.of[BadMessage]),
      List("role" -> "User", "role" -> "Assistant")
    )

  // Happy path: same entity but the enum uses EnumCodec.byName.

  enum GoodRole derives EnumCodec:
    case User, Assistant

  case class GoodMessage(
      id: RefTo[GoodMessage],
      createdAt: Instant,
      updatedAt: Instant,
      role: GoodRole,
      content: String
  ) extends Entity[GoodMessage] derives MarcelCodec, MarcelEntity

  test("passes for an entity whose enum field uses EnumCodec.byName") {
    val ed = MarcelEntity.of[GoodMessage]
    val errors = EntitySchemaCheck.check(List(ed))
    assertEquals(errors, Nil, s"expected no errors, got: $errors")
  }

  // Encoder asymmetry: decoder accepts the synthesized sample, but encoder produces JSON whose
  // shape doesn't match the FieldDef. We force this with a manually-built encoder that emits a
  // boolean for a string-typed field — simulates a subtle Codec bug.

  case class WeirdEntity(name: String)

  test("DateTime decoder failure hint points at MarcelCodec (Instant footgun)") {
    // Simulate an entity assembled with circe's DEFAULT Instant codec (ISO-8601 string) while
    // `FieldDef.DateTime` expects JSON number. The compile-time check in MarcelEntity now
    // rejects this construction via `derives Codec.AsObject + Instant`, but defense-in-depth at
    // boot still gives a clear hint if the entity is assembled manually or via some other path.
    case class HasInstant(scheduledAt: java.time.Instant)
    given Decoder[HasInstant] =
      Decoder.instance(c => c.get[java.time.Instant]("scheduledAt").map(HasInstant(_)))
    given Encoder[HasInstant] =
      Encoder.instance(h => Json.obj("scheduledAt" -> Json.fromString(h.scheduledAt.toString)))
    val ed = EntityDef[HasInstant](
      name = EntityName("hasInstant"),
      fields = Map("scheduledAt" -> FieldDef.DateTime(required = true))
    )
    val errors = EntitySchemaCheck.check(List(ed))
    assertEquals(errors.size, 1, s"expected 1 error, got: $errors")
    val msg = errors.head
    assert(
      msg.contains("scheduledAt") && msg.contains("Instant"),
      s"hint should name the Instant field, got: $msg"
    )
    assert(
      msg.contains("MarcelCodec"),
      s"hint should suggest MarcelCodec fix, got: $msg"
    )
    assert(
      !msg.contains("EnumCodec"),
      s"DateTime hint must NOT mention EnumCodec (was the legacy generic message), got: $msg"
    )
  }

  test("flags an encoder that produces the wrong JSON type per FieldDef") {
    // Decoder accepts {"name": ""}, but encoder emits {"name": true} — asymmetric Codec.
    given Decoder[WeirdEntity] = Decoder.instance(c => c.get[String]("name").map(WeirdEntity(_)))
    given Encoder[WeirdEntity] =
      Encoder.instance(_ => Json.obj("name" -> Json.fromBoolean(true)))

    val ed = EntityDef[WeirdEntity](
      name = EntityName("weird"),
      fields = Map("name" -> FieldDef.Str(required = true))
    )
    val errors = EntitySchemaCheck.check(List(ed))
    assertEquals(errors.size, 1, s"expected 1 error, got: $errors")
    val msg = errors.head
    assert(msg.contains("weird"), s"error should name the entity, got: $msg")
    assert(msg.contains("name"), s"error should name the field, got: $msg")
    assert(
      msg.contains("FieldDef.Str expects a JSON string"),
      s"error should say what was expected, got: $msg"
    )
  }

  // Time-typed fields: `Instant` and `LocalDate` round-trip through the framework's
  // FieldDef.DateTime / DateOnly. Regression test for the missing `Encoder[Instant]` /
  // `Decoder[Instant]` overrides that previously made every entity with an `Instant`
  // field fail the self-check (circe's default codec emits ISO-8601 strings, but
  // FieldDef.DateTime expects JSON numbers).

  case class Booking(
      id: RefTo[Booking],
      createdAt: Instant,
      updatedAt: Instant,
      scheduledAt: java.time.Instant,
      day: java.time.LocalDate
  ) extends Entity[Booking] derives MarcelCodec, MarcelEntity

  test("passes for an entity with Instant and LocalDate fields (MarcelCodec)") {
    val ed = MarcelEntity.of[Booking]
    val errors = EntitySchemaCheck.check(List(ed))
    assertEquals(errors, Nil, s"expected no errors, got: $errors")
  }

  case class Reservation(
      id: RefTo[Reservation],
      createdAt: Instant,
      updatedAt: Instant,
      checkInAt: java.time.Instant,
      cancelledAt: Option[java.time.Instant]
  ) extends Entity[Reservation] derives MarcelCodec, MarcelEntity

  case class Season(
      id: RefTo[Season],
      createdAt: Instant,
      updatedAt: Instant,
      slot: DateTimeInterval,
      stay: DateInterval.Exclusive,
      months: Option[MonthInterval.Inclusive],
      hours: TimeOfDayInterval
  ) extends Entity[Season] derives MarcelCodec, MarcelEntity

  test("passes for an entity with interval fields") {
    val errors = EntitySchemaCheck.check(List(MarcelEntity.of[Season]))
    assertEquals(errors, Nil, s"expected no errors, got: $errors")
  }

  test("flags an encoder that writes an interval field in another shape") {
    given Decoder[WeirdEntity] = Decoder.const(WeirdEntity("x"))
    given Encoder[WeirdEntity] =
      Encoder.instance(_ => Json.obj("name" -> Json.fromString("2026-11-01/2026-11-04")))
    val ed = EntityDef[WeirdEntity](
      name = EntityName("weird"),
      fields = Map("name" -> FieldDef.DateInterval(required = true, IntervalEnd.Exclusive))
    )
    assertEquals(
      EntitySchemaCheck.check(List(ed)),
      List(
        "entity 'weird', field 'name': encoder produced \"2026-11-01/2026-11-04\", which the " +
          "interval's decoder rejects; declare the field with the framework interval type and " +
          "its own codec"
      )
    )
  }

  test("passes for an entity with Option[Instant] and required Instant") {
    val ed = MarcelEntity.of[Reservation]
    val errors = EntitySchemaCheck.check(List(ed))
    assertEquals(errors, Nil, s"expected no errors, got: $errors")
  }

  // Constrained domain primitives: the synthesized sample must satisfy each primitive's decoder
  // (Email rejects "", PositiveInt rejects 0, …). Regression test for the boot-time false
  // positive where any entity using common primitives failed the self-check.

  case class Guest(
      id: RefTo[Guest],
      createdAt: Instant,
      updatedAt: Instant,
      name: NonEmptyString,
      email: Email,
      partySize: PositiveInt
  ) extends Entity[Guest] derives MarcelCodec, MarcelEntity

  test(
    "passes for an entity with constrained domain primitives (Email, NonEmptyString, PositiveInt)"
  ) {
    val ed = MarcelEntity.of[Guest]
    val errors = EntitySchemaCheck.check(List(ed))
    assertEquals(errors, Nil, s"expected no errors, got: $errors")
  }

  case class Contact(
      id: RefTo[Contact],
      createdAt: Instant,
      updatedAt: Instant,
      phone: PhoneNumber
  ) extends Entity[Contact] derives MarcelCodec, MarcelEntity

  // A shape constraint with no branch in `stringSample` synthesizes `""`, the decoder refuses it,
  // and EVERY app declaring the primitive fails to boot. `PhoneNumber` shipped exactly that way.
  test(
    "passes for an entity with a required PhoneNumber, which boots every app that declares one"
  ) {
    val ed = MarcelEntity.of[Contact]
    val errors = EntitySchemaCheck.check(List(ed))
    assertEquals(errors, Nil, s"expected no errors, got: $errors")
  }

  case class Listing(
      id: RefTo[Listing],
      createdAt: Instant,
      updatedAt: Instant,
      slug: Slug,
      website: UrlString,
      title: MinLengthString[3],
      code: MaxLengthString[5],
      rating: BoundedInt[1, 5],
      priceCents: MoneyCents["BRL"],
      contact: Option[Email]
  ) extends Entity[Listing] derives MarcelCodec, MarcelEntity

  test("passes for an entity covering every framework FieldConstraint kind") {
    val ed = MarcelEntity.of[Listing]
    val errors = EntitySchemaCheck.check(List(ed))
    assertEquals(errors, Nil, s"expected no errors, got: $errors")
  }

  case class TimedRecord(startsAt: LocalTime)

  test("synthesizes a strict LocalTime string for form-only time metadata") {
    given Decoder[TimedRecord] = Decoder.instance { cursor =>
      cursor.get[String]("startsAt").flatMap {
        case "09:30" => Right(TimedRecord(LocalTime.of(9, 30)))
        case value => Left(DecodingFailure(s"invalid local time: $value", cursor.history))
      }
    }
    given Encoder[TimedRecord] = Encoder.instance { record =>
      Json.obj("startsAt" -> Json.fromString(record.startsAt.toString))
    }
    val entityDef = EntityDef[TimedRecord](
      name = EntityName("timedRecord"),
      fields = Map("startsAt" -> FieldDef.Str(required = true)),
      fieldConstraints = Map("startsAt" -> List(FieldConstraint.LocalTime))
    )

    assertEquals(EntitySchemaCheck.check(List(entityDef)), Nil)
  }

  // Multiple entities, multiple errors — check accumulates.

  test("accumulates errors across multiple misconfigured entities") {
    val ed1 = MarcelEntity.of[BadMessage]
    // Synthesize a second broken EntityDef with a custom encoder that produces a number for a
    // boolean-declared field.
    case class Toggle(flag: Boolean)
    given Decoder[Toggle] = Decoder.instance(c => c.get[Boolean]("flag").map(Toggle(_)))
    given Encoder[Toggle] = Encoder.instance(_ => Json.obj("flag" -> Json.fromInt(1)))
    val ed2 = EntityDef[Toggle](
      name = EntityName("toggle"),
      fields = Map("flag" -> FieldDef.Bool(required = true))
    )

    val errors = EntitySchemaCheck.check(List(ed1, ed2))
    assertEquals(errors.size, 2, s"expected 2 errors, got: $errors")
  }

/** Boot wiring: `Runtime.create` runs `EntitySchemaCheck` before opening the log, so a
  * misconfigured entity crashes boot loudly instead of surfacing as a write-time 422.
  */
class EntitySchemaCheckBootSpec extends munit.CatsEffectSuite:

  enum BadBootRole derives Codec.AsObject:
    case User, Assistant

  case class BadBootMessage(
      id: RefTo[BadBootMessage],
      createdAt: Instant,
      updatedAt: Instant,
      role: BadBootRole
  ) extends Entity[BadBootMessage] derives MarcelCodec, MarcelEntity

  test("Runtime.create fails boot when an entity's Codec disagrees with its FieldDef schema"):
    val opts = RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      dbPath = java.nio.file.Files.createTempFile("schema-check-boot-", ".db"),
      entities = List(MarcelEntity.of[BadBootMessage]),
      ports = ()
    )
    Runtime.create(opts).use(_.state).attempt.map {
      case Left(err) =>
        val msg = err.getMessage
        assert(
          msg.contains("entity schema self-check failed"),
          s"boot error should say the self-check failed, got: $msg"
        )
        assert(msg.contains("badBootMessage"), s"boot error should name the entity, got: $msg")
      case Right(_) => fail("boot should have failed the entity schema self-check")
    }

  case class BootContact(
      id: RefTo[BootContact],
      createdAt: Instant,
      updatedAt: Instant,
      phone: PhoneNumber
  ) extends Entity[BootContact] derives MarcelCodec, MarcelEntity

  test("Runtime.create boots an app whose entity declares a required PhoneNumber"):
    val opts = RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      dbPath = java.nio.file.Files.createTempFile("phone-boot-", ".db"),
      entities = List(MarcelEntity.of[BootContact]),
      ports = ()
    )
    Runtime.create(opts).use(_.state).attempt.map {
      case Right(_) => ()
      case Left(err) => fail(s"boot should have succeeded, got: ${err.getMessage}")
    }
