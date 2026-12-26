//> using target.platform jvm

package app

import marcel.entity.{EntitySchemaCheck, Schema}
import munit.FunSuite

/** Runs the runtime's fail-fast `Codec` ↔ `FieldDef` compatibility check during tests.
  *
  * Stored enums need `EnumCodec`; `Codec.AsObject` emits a sum-type shape that structural
  * validation rejects.
  */
class SchemaSelfCheckSpec extends FunSuite:

  test("entity schema self-check passes (Codec/FieldDef alignment)"):
    val errors = EntitySchemaCheck.check(Schema.entitiesOf[Schema])
    assert(
      errors.isEmpty,
      s"schema self-check failed:\n  - ${errors.mkString("\n  - ")}"
    )
