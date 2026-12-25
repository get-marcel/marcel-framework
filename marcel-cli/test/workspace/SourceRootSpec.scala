package marcel.cli.workspace

import marcel.cli.report.*
import munit.FunSuite

class SourceRootSpec extends FunSuite:
  test("namePrecedence ranks js/ last, then by file and line") {
    val ranked = List(
      SourceLocation("js/A.scala", 1),
      SourceLocation("shared/B.scala", 9),
      SourceLocation("jvm/C.scala", 2),
      SourceLocation("jvm/C.scala", 1)
    ).sorted(using SourceRoot.namePrecedence)
    assertEquals(
      ranked,
      List(
        SourceLocation("jvm/C.scala", 1),
        SourceLocation("jvm/C.scala", 2),
        SourceLocation("shared/B.scala", 9),
        SourceLocation("js/A.scala", 1)
      )
    )
  }

  test("a path under a root is the root directory, a slash and the name") {
    assertEquals(SourceRoot.Test.path("AppPorts.scala"), "test/AppPorts.scala")
    assertEquals(SourceRoot.TestJs.path("adversarial"), "test-js/adversarial")
  }
