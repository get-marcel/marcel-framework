package marcel.cli.dev

import cats.data.NonEmptyList
import marcel.cli.report.ContractReport
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.nio.file.{Files, Path}
import java.util.concurrent.{Executors, TimeUnit, TimeoutException}
import scala.util.Using

class DevStatusSpec extends FunSuite:

  private def state(outcome: DevOutcome, sources: Fingerprint = Fingerprint.of(Nil)) =
    DevState("http://localhost:8080/", "/app/data/dev/app.log", sources, None, outcome)

  private val problems =
    NonEmptyList.one(DevProblem(DevStep.CompileServer, "[error] jvm/A.scala:1:1"))
  private val failed = DevOutcome.Failed(problems)

  private def readyWith(translationFindings: List[String]) =
    DevStatus.Ready(
      "http://localhost:8080/",
      true,
      "/app/data/dev/app.log",
      translationFindings
    )
  private val ready = readyWith(Nil)
  private val notReady = DevStatus.Failed(problems, "/app/data/dev/app.log")

  test("a state answers once the build has ended") {
    assertEquals(DevStatus.of(state(DevOutcome.Ready(Nil)), hasDevAccount = true), Some(ready))
    assertEquals(DevStatus.of(state(failed), hasDevAccount = true), Some(notReady))
    assertEquals(DevStatus.of(state(DevOutcome.Building), hasDevAccount = true), None)
  }

  test("the exit code tells ready, failed and not running apart") {
    assertEquals(ready.exitCode, 0)
    assertEquals(notReady.exitCode, 3)
    assertEquals(DevStatus.NotRunning.exitCode, 7)
  }

  test("a refusal to start has an exit code of its own") {
    val refusals = List(
      DevRefusal.NotPrepared,
      DevRefusal.ProjectNotWritten,
      DevRefusal.AlreadyRunning(None),
      DevRefusal.PortInUse(8080)
    )
    assertEquals(refusals.map(_.exitCode), List(1, 1, 5, 6))
  }

  test("no other outcome of the command has the exit code of an app that is not running") {
    val others = List(
      ContractReport.toolError("a wrong option").exitCode,
      DevRefusal.NotAnApp(Path.of("folder")).exitCode,
      ready.exitCode,
      notReady.exitCode
    )
    assertEquals(others, List(4, 1, 0, 3))
    assert(!others.contains(DevStatus.NotRunning.exitCode))
  }

  test("a ready app prints its address, its account and its log") {
    assertEquals(
      ready.toString,
      """Ready: http://localhost:8080/ runs the saved code.
        |To use the app, sign in with dev@example.com and the password marcel-dev.
        |App log: /app/data/dev/app.log""".stripMargin
    )
  }

  test("a ready app lists what its translations miss, and is still ready") {
    val untranslated = readyWith(List("web/i18n/pt-BR.json: 'Book'"))
    assertEquals(untranslated.exitCode, 0)
    assertEquals(
      untranslated.toString.linesIterator.drop(3).toList,
      List(
        "marcel build will refuse this app until its translations are complete (1):",
        "  web/i18n/pt-BR.json: 'Book'",
        "Run marcel i18n sync, then write the translations it lists in web/i18n/."
      )
    )
    val many = readyWith(List.tabulate(23)(index => s"finding $index"))
    assert(many.toString.contains("finding 19\n  and 3 more\n"), many.toString)
  }

  test("a failed build prints what failed") {
    assertEquals(
      notReady.toString,
      """The server does not compile:
        |[error] jvm/A.scala:1:1
        |App log: /app/data/dev/app.log""".stripMargin
    )
  }

  test("await answers only for the files as they are saved now") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-dev-status"))
    val dev = DevDirectory(workspace)
    val held = dev.lock().getOrElse(fail("the lock is free"))
    dev.writeState(state(DevOutcome.Ready(Nil), SourceSnapshot.read(workspace).fingerprint))
    workspace.write("jvm/AppMain.scala", "saved after the build")
    Using.resource(Executors.newVirtualThreadPerTaskExecutor()) { executor =>
      val answer = executor.submit(() => DevStatus.await(workspace))
      intercept[TimeoutException](answer.get(600, TimeUnit.MILLISECONDS))
      val latest = state(failed, SourceSnapshot.read(workspace).fingerprint)
      dev.writeState(latest)
      assertEquals(answer.get(5, TimeUnit.SECONDS), notReady)
    }
    held.channel().close()
  }
