package marcel.test

import io.circe.Json
import marcel.core.*
import marcel.schema.*
import munit.FunSuite

class SchemaHashSpec extends FunSuite:

  private val widgetEntities: List[EntityDef[?]] =
    List(
      EntityDef[Json](EntityName("widget"), Map("name" -> FieldDef.Str(required = true))),
      EntityDef[Json](EntityName("gadget"), Map("name" -> FieldDef.Str(required = true)))
    )

  test("SchemaHash.of is order-insensitive over the entity list") {
    assertEquals(SchemaHash.of(widgetEntities), SchemaHash.of(widgetEntities.reverse))
  }

  test("SchemaHash.of differs when a field is added") {
    val a = List(EntityDef[Json](EntityName("x"), Map("a" -> FieldDef.Str(required = true))))
    val b = List(
      EntityDef[Json](
        EntityName("x"),
        Map(
          "a" -> FieldDef.Str(required = true),
          "b" -> FieldDef.Num(required = false, kind = NumberKind.Decimal)
        )
      )
    )
    assertNotEquals(SchemaHash.of(a), SchemaHash.of(b))
  }

  test("SchemaHash.of differs when a flag changes (ephemeral)") {
    val a = List(EntityDef[Json](EntityName("x"), Map("a" -> FieldDef.Str(required = true))))
    val b = List(
      EntityDef[Json](
        EntityName("x"),
        Map("a" -> FieldDef.Str(required = true)),
        ephemeral = true
      )
    )
    assertNotEquals(SchemaHash.of(a), SchemaHash.of(b))
  }
