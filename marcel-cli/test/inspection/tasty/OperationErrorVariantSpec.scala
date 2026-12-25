package marcel.cli.inspection.tasty

import io.circe.syntax.*
import munit.FunSuite

final class OperationErrorVariantSpec extends FunSuite:

  test("an operation error variant's wire value is its kebab case name") {
    assertEquals(OperationErrorVariant.Permission.asJson.noSpaces, "\"permission\"")
  }
