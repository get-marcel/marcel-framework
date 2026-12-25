package marcel.cli.compile

import munit.FunSuite

class ScalaCliCompilerSpec extends FunSuite:

  test("stripAnsiEscapes removes color and cursor sequences and keeps the text") {
    val colored =
      "\u001b[31m[error]\u001b[0m ./shared/Broken.scala:3:14\n" +
        "\u001b[1;33mFound:    (\"s\" : String)\u001b[0m\u001b[2K\u001b[?25h"
    assertEquals(
      ScalaCliCompiler.stripAnsiEscapes(colored),
      "[error] ./shared/Broken.scala:3:14\nFound:    (\"s\" : String)"
    )
  }

  test("stripAnsiEscapes leaves plain text and lone brackets untouched") {
    val plain = "[warn] a [b] c; d:e"
    assertEquals(ScalaCliCompiler.stripAnsiEscapes(plain), plain)
    assertEquals(ScalaCliCompiler.stripAnsiEscapes(""), "")
  }
