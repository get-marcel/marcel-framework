package marcel.cli.dev

import munit.FunSuite

class CompilerLogSpec extends FunSuite:

  test("findings keeps the compiler's lines without colors") {
    val output =
      "Compiling project\n[\u001b[31merror\u001b[0m] ./js/App.scala:1:1\n[warn] unused\ndone"
    assertEquals(CompilerLog.findings(output), "[error] ./js/App.scala:1:1\n[warn] unused")
  }

  test("findings falls back to the end of the output") {
    val lines = (1 to 100).map(number => s"line $number")
    assertEquals(CompilerLog.findings(lines.mkString("\n")), lines.takeRight(40).mkString("\n"))
  }

  test("the page's findings are dropped only when the server's repeat them all") {
    val server = DevProblem(DevStep.CompileServer, "[error] shared/A.scala\n[error] jvm/B.scala")
    val repeated = DevProblem(DevStep.BuildPage, "[error] shared/A.scala")
    val own = DevProblem(DevStep.BuildPage, "[error] shared/A.scala\n[error] js/C.scala")
    val style = DevProblem(DevStep.BuildStyle, "[error] shared/A.scala")
    assertEquals(CompilerLog.withoutRepeats(List(server, repeated)), List(server))
    assertEquals(CompilerLog.withoutRepeats(List(server, own)), List(server, own))
    assertEquals(CompilerLog.withoutRepeats(List(repeated)), List(repeated))
    assertEquals(CompilerLog.withoutRepeats(List(server, style)), List(server, style))
  }
