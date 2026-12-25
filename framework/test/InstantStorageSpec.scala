package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import munit.FunSuite

import java.time.Instant

/** Storage-level invariants for entities with `java.time.Instant` fields. These complement the
  * codec-resolution test in `EntitySchemaCheckSpec` — that one only verifies the synthesized sample
  * (`0L`) round-trips. Here we exercise real values, optional fields, and the `schemaEvolutions`
  * paths an app actually uses to evolve toward `Instant`.
  *
  * Storage rule (see `MarcelCodec`): `Instant` is encoded as a JSON number (epoch millis).
  * `FieldDef.DateTime` validates the same shape. Any encoder producing a string (e.g. circe's
  * default ISO-8601) would fail `EntitySchemaCheck` before these tests ever run.
  */
class InstantStorageSpec extends FunSuite:

  case class Booking(
      id: RefTo[Booking],
      createdAt: Instant,
      updatedAt: Instant,
      scheduledAt: Instant,
      cancelledAt: Option[Instant]
  ) extends Entity[Booking] derives MarcelCodec, MarcelEntity

  case class NewBooking(
      scheduledAt: Instant,
      cancelledAt: Option[Instant]
  ) derives MarcelCodec

  // Wire format: Instant fields encode as JSON numbers (epoch millis).

  test("required Instant encodes as a JSON number (epoch millis)"):
    val moment = Instant.parse("2026-05-15T12:34:56.789Z")
    val newB = NewBooking(scheduledAt = moment, cancelledAt = None)
    val payload = encodeAsMap(newB)
    assertEquals(payload("scheduledAt"), Json.fromLong(moment.toEpochMilli))

  test("Option[Instant] = Some encodes as a JSON number"):
    val moment = Instant.parse("2026-05-15T12:34:56.789Z")
    val newB = NewBooking(scheduledAt = moment, cancelledAt = Some(moment.plusSeconds(60)))
    val payload = encodeAsMap(newB)
    assertEquals(
      payload("cancelledAt"),
      Json.fromLong(moment.plusSeconds(60).toEpochMilli)
    )

  test("Option[Instant] = None drops the key from the event payload (encodeAsMap strips nulls)"):
    val moment = Instant.parse("2026-05-15T12:34:56.789Z")
    val newB = NewBooking(scheduledAt = moment, cancelledAt = None)
    val payload = encodeAsMap(newB)
    assert(!payload.contains("cancelledAt"), s"expected absent cancelledAt, got: $payload")
    assert(payload.contains("scheduledAt"), s"required field must remain, got: $payload")

  // Round-trip through the entity decoder: the case-class field's Instant value
  // must survive an encode → decode cycle with millisecond precision intact.

  test("Booking round-trips encode → decode preserving Instant precision (ms)"):
    val moment = Instant.parse("2026-05-15T12:34:56.789Z")
    val original = Booking(
      id = RefTo("b-1"),
      createdAt = Instant.ofEpochMilli(1000L),
      updatedAt = Instant.ofEpochMilli(2000L),
      scheduledAt = moment,
      cancelledAt = Some(moment.plusMillis(123L))
    )
    val encoded: Json = original.asJson
    val decoded = encoded.as[Booking]
    assertEquals(decoded, Right(original))

  test("Booking round-trip preserves negative epoch (pre-1970 Instant)"):
    val negative = Instant.parse("1969-12-25T00:00:00Z")
    val b = Booking(
      id = RefTo("b-2"),
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      scheduledAt = negative,
      cancelledAt = None
    )
    val decoded = b.asJson.as[Booking]
    assertEquals(decoded, Right(b))

  // Migration: addField for a new Instant field encodes its default as a number.
  // The `addField` builder summons `Encoder[Instant]` for the default; with
  // MarcelCodec / the framework given, it must be `Json.fromLong(...)`.

  case class Order(
      id: RefTo[Order],
      createdAt: Instant,
      updatedAt: Instant,
      placedAt: Instant
  ) extends Entity[Order] derives MarcelCodec, MarcelEntity

  test("addField for an Instant default encodes as a JSON number (epoch millis)"):
    val anchor = Instant.parse("2026-01-01T00:00:00Z")
    val ev: SchemaEvolution = evolutionFor[Order].addField("placedAt", anchor).build
    assertEquals(ev.entity, EntityName("order"))
    ev.steps.head match
      case SchemaEvolutionStep.AddField(name, default) =>
        assertEquals(name, "placedAt")
        assertEquals(default, Json.fromLong(anchor.toEpochMilli))
      case other => fail(s"expected AddField with numeric default, got: $other")

  // Migration: transformField[Long] → Instant. Common path when an existing
  // entity stored a timestamp as a raw Long (legacy / pre-Instant) and an app
  // wants to migrate the type to Instant without rewriting the log.

  test(
    "transformField[Long] → Instant produces a Transform step that wraps with Instant.ofEpochMilli"
  ):
    val ev: SchemaEvolution =
      evolutionFor[Order]
        .transformField[Long]("placedAt", l => Instant.ofEpochMilli(l))
        .build
    ev.steps.head match
      case SchemaEvolutionStep.TransformField(name, fn) =>
        assertEquals(name, "placedAt")
        // Apply the captured transform to a stored Long and verify the result is the
        // expected Instant encoded as a number (the projection writes the new shape
        // through the field's Encoder — our framework given for Instant).
        val storedLegacy = Json.fromLong(1700000000000L)
        val migrated = fn(storedLegacy)
        assertEquals(migrated, Json.fromLong(1700000000000L))
      case other => fail(s"expected TransformField step, got: $other")
