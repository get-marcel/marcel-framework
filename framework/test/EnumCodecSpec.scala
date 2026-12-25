package marcel.test

import io.circe.{Codec, Json}
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.codec.*
import munit.FunSuite

/** Covers `EnumCodec.byName` — the helper apps use to produce a `Codec[E]` whose JSON shape (a
  * plain string equal to the case name) matches what `MarcelEntity` declares for an enum field
  * (`FieldDef.Enum(values = <case names>)`).
  */
class EnumCodecSpec extends FunSuite:

  enum Status derives EnumCodec:
    case Active, Pending, Closed

  // A second enum to confirm the manual `byName` escape hatch still produces the same shape.
  enum Priority:
    case Low, High

  object Priority:
    given Codec[Priority] = EnumCodec.byName(Priority.values)

  test("encoder produces a plain JSON string equal to the case name") {
    assertEquals(Status.Active.asJson, Json.fromString("Active"))
    assertEquals(Status.Pending.asJson, Json.fromString("Pending"))
    assertEquals(Status.Closed.asJson, Json.fromString("Closed"))
  }

  test("decoder accepts the case name as a string") {
    assertEquals(parse("\"Active\"").flatMap(_.as[Status]), Right(Status.Active))
    assertEquals(parse("\"Pending\"").flatMap(_.as[Status]), Right(Status.Pending))
  }

  test("decoder rejects an unknown string with a helpful message") {
    val result = parse("\"Bogus\"").flatMap(_.as[Status])
    assert(result.isLeft, s"expected decode to fail, got: $result")
    val msg = result.swap.toOption.get.getMessage
    assert(msg.contains("Bogus"), s"message should mention the bad value, got: $msg")
    assert(msg.contains("Active"), s"message should list allowed values, got: $msg")
  }

  test("decoder rejects a non-string JSON value") {
    val result = parse("""{"Active": {}}""").flatMap(_.as[Status])
    assert(
      result.isLeft,
      s"expected decode to fail (FieldDef.Enum expects string, not object), got: $result"
    )
  }

  test("round-trip preserves identity for every case") {
    Status.values.foreach { v =>
      val decoded = v.asJson.as[Status]
      assertEquals(decoded, Right(v), s"round-trip failed for $v")
    }
  }

  test("manual EnumCodec.byName produces the same JSON shape as `derives EnumCodec`") {
    assertEquals(Priority.Low.asJson, Json.fromString("Low"))
    assertEquals(Priority.High.asJson, Json.fromString("High"))
    assertEquals(parse("\"Low\"").flatMap(_.as[Priority]), Right(Priority.Low))
  }
