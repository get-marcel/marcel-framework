package marcel.cli.dev

import cats.data.NonEmptyList
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.nio.file.Files

class ReloadScriptSpec extends FunSuite:

  test("the page's code keeps its line numbers") {
    val page = "first();\nsecond();\n"
    val served = ReloadScript.prependedTo(page)
    assert(served.endsWith(page))
    assertEquals(served.linesIterator.size, page.linesIterator.size)
  }

  test("a failed state has the keys that the script reads") {
    val problem = DevProblem(DevStep.BuildPage, "[error] js/App.scala")
    val state = DevState(
      url = "http://localhost:8080/",
      logFile = "/app/data/dev/app.log",
      sources = Fingerprint.of(Nil),
      served = None,
      outcome = DevOutcome.Failed(NonEmptyList.one(problem))
    ).asJson.hcursor
    assertEquals(state.keys.exists(_.toList.contains("served")), true)
    assertEquals(
      Right(state.downField("outcome").focus.getOrElse(fail("no outcome"))),
      parse(
        """{"Failed":{"problems":[{"step":{"BuildPage":{}},"output":"[error] js/App.scala"}]}}"""
      )
    )
    List("state.outcome.Failed", "failed.problems", "problem.output", "state.served")
      .foreach(read => assert(ReloadScript.line.contains(read), read))
  }

  test("a static page loads the script from a file of the app") {
    val directory = DevDirectory(WorkspaceLayout(Files.createTempDirectory("reload-script-")))
    assertEquals(Files.readString(directory.writeReloadScript()), ReloadScript.line)
  }

  test("the script reads the state from where the app serves it") {
    assert(ReloadScript.line.contains(s"\"/${ReloadScript.StatePath}\""))
  }
