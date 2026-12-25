package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import munit.FunSuite

import java.time.Instant

/** `MarcelCodec.Impl.encodeObject` — the encoding half of the codec every entity and command-args
  * type derives. It delegates to the circe codec the `derived` macro built with the framework's
  * `Encoder[Instant]` injected, so the object it returns is what the event log ultimately stores.
  *
  * `InstantStorageSpec` asserts the storage SHAPE through `encodeAsMap`; this spec calls
  * `encodeObject` itself, including the shapes `encodeAsMap` deliberately hides (a `None` field
  * stays as an explicit `null` in the JsonObject and is only dropped later).
  */
class MarcelCodecSpec extends FunSuite:

  final case class Address(street: String, number: Int) derives MarcelCodec

  final case class Booking(
      code: String,
      seats: Int,
      startsAt: Instant,
      endsAt: Option[Instant],
      address: Address
  ) derives MarcelCodec

  private val startsAt: Instant = Instant.parse("2026-06-18T17:30:00Z")

  private val booking: Booking =
    Booking("B-1", 3, startsAt, None, Address("Rua Um", 42))

  private val codec: MarcelCodec[Booking] = summon[MarcelCodec[Booking]]

  test("encodeObject emits one key per declared field, in declaration order"):
    assertEquals(
      codec.encodeObject(booking).keys.toList,
      List("code", "seats", "startsAt", "endsAt", "address")
    )

  test("encodeObject writes an Instant as epoch-millis, not as an ISO-8601 string"):
    // The whole reason MarcelCodec exists instead of `derives Codec.AsObject`.
    assertEquals(
      codec.encodeObject(booking)("startsAt"),
      Some(Json.fromLong(startsAt.toEpochMilli))
    )

  test("encodeObject writes a Some[Instant] as epoch-millis too"):
    val withEnd = booking.copy(endsAt = Some(startsAt.plusSeconds(3600)))
    assertEquals(
      codec.encodeObject(withEnd)("endsAt"),
      Some(Json.fromLong(startsAt.plusSeconds(3600).toEpochMilli))
    )

  test("encodeObject keeps a None field as an explicit null (encodeAsMap is what drops it)"):
    assertEquals(codec.encodeObject(booking)("endsAt"), Some(Json.Null))
    assertEquals(encodeAsMap(booking).get("endsAt"), None)

  test("encodeObject nests a member case class as a JSON object, not a string"):
    assertEquals(
      codec.encodeObject(booking)("address"),
      Some(Json.obj("street" -> Json.fromString("Rua Um"), "number" -> Json.fromInt(42)))
    )

  test("encodeObject writes a negative epoch for a pre-1970 instant"):
    val ancient = booking.copy(startsAt = Instant.parse("1969-07-20T20:17:00Z"))
    assertEquals(
      codec.encodeObject(ancient)("startsAt"),
      Some(Json.fromLong(Instant.parse("1969-07-20T20:17:00Z").toEpochMilli))
    )

  test("encodeObject agrees with the Encoder view of the same codec"):
    assertEquals(Json.fromJsonObject(codec.encodeObject(booking)), booking.asJson)

  test("encodeObject output decodes back into the same value"):
    assertEquals(
      codec.decodeJson(Json.fromJsonObject(codec.encodeObject(booking))),
      Right(booking)
    )

  test("encodeObject round-trips sub-second precision as truncated millis"):
    // Storage is epoch-MILLIS: nanos below the millisecond are not representable and are lost.
    val precise = booking.copy(startsAt = Instant.parse("2026-06-18T17:30:00.123456789Z"))
    assertEquals(
      codec.encodeObject(precise)("startsAt"),
      Some(Json.fromLong(Instant.parse("2026-06-18T17:30:00.123Z").toEpochMilli))
    )
    assertEquals(
      codec.decodeJson(Json.fromJsonObject(codec.encodeObject(precise))).map(_.startsAt),
      Right(Instant.parse("2026-06-18T17:30:00.123Z"))
    )

  test("encodeObject is pure: encoding twice yields equal objects"):
    assertEquals(codec.encodeObject(booking), codec.encodeObject(booking))
