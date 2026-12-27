package marcel.cli.dev

import cats.data.NonEmptyList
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

  test("only a finding in the app's own code blames it") {
    val inCode = "[\u001b[31merror\u001b[0m] ./shared/A.scala:1:25\n[error] Found: String"
    val download = "[error] ./project.scala:2:15\n[error] Error downloading com.example:missing:1"
    val inPageProject = download.replace("./project", "./js/project")
    assert(CompilerLog.blamesSource(inCode))
    assert(CompilerLog.blamesSource(s"$download\n$inCode"))
    List(download, inPageProject, "scala-cli: no space left on device")
      .foreach(output => assert(!CompilerLog.blamesSource(output), output))
  }

  test("one failure that stops several steps is reported once") {
    val offline = DevProblem(DevStep.RunBuild, "[error] Error downloading")
    val style = DevProblem(DevStep.BuildStyle, "CssSyntaxError")
    assertEquals(
      CompilerLog.withoutRepeats(NonEmptyList.of(offline, offline, style)).toList,
      List(offline, style)
    )
  }

  test("the page's findings are dropped only when the server's repeat them all") {
    val server = DevProblem(DevStep.CompileServer, "[error] shared/A.scala\n[error] jvm/B.scala")
    val repeated = DevProblem(DevStep.BuildPage, "[error] shared/A.scala")
    val own = DevProblem(DevStep.BuildPage, "[error] shared/A.scala\n[error] js/C.scala")
    val style = DevProblem(DevStep.BuildStyle, "[error] shared/A.scala")
    val silent = DevProblem(DevStep.BuildPage, "")
    def kept(first: DevProblem, others: DevProblem*) =
      CompilerLog.withoutRepeats(NonEmptyList.of(first, others*)).toList
    assertEquals(kept(server, repeated), List(server))
    assertEquals(kept(server, own), List(server, own))
    assertEquals(kept(repeated), List(repeated))
    assertEquals(kept(server, style), List(server, style))
    assertEquals(kept(silent), List(silent))
    assertEquals(kept(silent, style), List(silent, style))
  }
