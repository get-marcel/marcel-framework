package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.core.*
import marcel.write.*
import munit.FunSuite

class EntityTimestampsSpec extends FunSuite:
  test("decodes framework metadata field names"):
    val instance = Map(
      EntityRecord.CreatedAtField -> Json.fromLong(123L),
      EntityRecord.UpdatedAtField -> Json.fromLong(456L)
    )

    assertEquals(
      EntityTimestamps.decode(instance),
      Right(EntityTimestamps(Some(Instant.ofEpochMilli(123L)), Some(Instant.ofEpochMilli(456L))))
    )
    assertEquals(
      EntityTimestamps.decodeOrThrow(instance),
      EntityTimestamps(Some(Instant.ofEpochMilli(123L)), Some(Instant.ofEpochMilli(456L)))
    )

  test("preserves genuinely missing timestamps"):
    assertEquals(EntityTimestamps.decode(Map.empty), Right(EntityTimestamps(None, None)))

  test("rejects malformed timestamps"):
    val instance = Map(EntityRecord.CreatedAtField -> Json.fromString("not-a-timestamp"))

    assert(EntityTimestamps.decode(instance).isLeft)
    intercept[IllegalStateException](EntityTimestamps.decodeOrThrow(instance))
