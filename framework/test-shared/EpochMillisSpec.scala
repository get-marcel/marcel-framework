package marcel.test

import io.circe.{Decoder, Encoder, Json}
import marcel.codec.EpochMillis
import munit.FunSuite

import java.time.Instant
import scala.concurrent.duration.DurationLong

class EpochMillisSpec extends FunSuite:

  private val encoder: Encoder[Instant] = EpochMillis.instantEncoder
  private val decoder: Decoder[Instant] = EpochMillis.instantDecoder

  test("encodes an Instant as its epoch milliseconds"):
    assertEquals(encoder(Instant.ofEpochMilli(1793810679285L)), Json.fromLong(1793810679285L))

  test("encodes a pre-epoch Instant as a negative number"):
    assertEquals(encoder(Instant.parse("1969-12-31T23:59:59.999Z")), Json.fromLong(-1L))

  test("drops sub-millisecond precision when encoding"):
    assertEquals(encoder(Instant.ofEpochSecond(1L, 999_999L)), Json.fromLong(1000L))

  test("decodes epoch milliseconds into the same Instant"):
    assertEquals(
      decoder.decodeJson(Json.fromLong(1793810679285L)),
      Right(Instant.ofEpochMilli(1793810679285L))
    )

  test("refuses an ISO-8601 string"):
    assert(decoder.decodeJson(Json.fromString("2026-11-04T12:00:00Z")).isLeft)

  test("storable keeps the millisecond an encode keeps"):
    assertEquals(
      EpochMillis.storable(Instant.ofEpochSecond(1L, 999_999L)),
      Instant.ofEpochMilli(1000L)
    )
    assertEquals(
      EpochMillis.storable(Instant.parse("1969-12-31T23:59:59.9995Z")),
      Instant.ofEpochMilli(-1L)
    )

  test("plusSaturating moves by a duration inside the storable range"):
    assertEquals(
      EpochMillis.plusSaturating(Instant.ofEpochMilli(1000L), (-1500L).millis),
      Instant.ofEpochMilli(-500L)
    )

  test("plusSaturating stops at the latest and earliest storable instants"):
    assertEquals(
      EpochMillis.plusSaturating(Instant.ofEpochMilli(Long.MaxValue - 10L), 11L.millis),
      EpochMillis.Latest
    )
    assertEquals(EpochMillis.Latest.toEpochMilli, Long.MaxValue)
    assertEquals(
      EpochMillis.plusSaturating(Instant.ofEpochMilli(Long.MinValue + 10L), (-11L).millis),
      EpochMillis.Earliest
    )
    assertEquals(EpochMillis.Earliest.toEpochMilli, Long.MinValue)
