package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.core.EnumName
import munit.FunSuite

/** The opaque type that keeps an enum's TYPE name apart from its CASE names. Both are bare strings
  * on the wire and both travel together (`FieldDef.Enum`, `EnumCopy`, the catalog's
  * `enums.<enumName>.<caseName>` section), so the codecs are load-bearing in both positions: as a
  * value and as a JSON object KEY.
  */
class EnumNameSpec extends FunSuite:

  test("value gives the wrapped simple type name back"):
    assertEquals(EnumName("BookingStatus").value, "BookingStatus")

  test("an enum name encodes as a bare string"):
    assertEquals(EnumName("BookingStatus").asJson, Json.fromString("BookingStatus"))

  test("an enum name round-trips through its codec"):
    val name = EnumName("BookingStatus")
    assertEquals(name.asJson.as[EnumName], Right(name))

  test("an enum name round-trips as a JSON object key"):
    // The catalog's `enums` section is a Map[EnumName, ...], so the KEY codecs are what decide
    // whether a translated enum section survives a write/read cycle.
    val sections = Map(EnumName("BookingStatus") -> 1, EnumName("Currency") -> 2)
    assertEquals(sections.asJson.as[Map[EnumName, Int]], Right(sections))
    assertEquals(
      sections.asJson.hcursor.keys.map(_.toSet),
      Some(Set("BookingStatus", "Currency"))
    )

  test("enum names sort by their string value"):
    assertEquals(
      List(EnumName("Currency"), EnumName("BookingStatus")).sorted.map(_.value),
      List("BookingStatus", "Currency")
    )
