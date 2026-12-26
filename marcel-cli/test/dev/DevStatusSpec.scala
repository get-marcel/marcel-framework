package marcel.cli.dev

import cats.data.NonEmptyList
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.nio.file.Files
import java.util.concurrent.{Executors, TimeUnit, TimeoutException}
import scala.util.Using

class DevStatusSpec extends FunSuite:

  private def state(outcome: DevOutcome, sources: Fingerprint = Fingerprint.of(Nil)) =
    DevState("http://localhost:8080/", "/app/data/dev/app.log", sources, None, outcome)

  private val problems =
    NonEmptyList.one(DevProblem(DevStep.CompileServer, "[error] jvm/A.scala:1:1"))
  private val failed = DevOutcome.Failed(problems)

  private val ready = DevStatus.Ready("http://localhost:8080/", true, "/app/data/dev/app.log")
  private val notReady = DevStatus.Failed(problems, "/app/data/dev/app.log")

  test("a state answers once the build has ended") {
    assertEquals(DevStatus.of(state(DevOutcome.Ready), hasDevAccount = true), Some(ready))
    assertEquals(DevStatus.of(state(failed), hasDevAccount = true), Some(notReady))
    assertEquals(DevStatus.of(state(DevOutcome.Building), hasDevAccount = true), None)
  }

  test("the exit code tells ready, failed and not running apart") {
    assertEquals(ready.exitCode, 0)
    assertEquals(notReady.exitCode, 3)
    assertEquals(DevStatus.NotRunning.exitCode, 4)
  }

  test("a refusal to start has an exit code of its own") {
    val refusals = List(
      DevRefusal.NotPrepared,
      DevRefusal.AlreadyRunning(None),
      DevRefusal.PortInUse(8080)
    )
    assertEquals(refusals.map(_.exitCode), List(1, 5, 6))
  }

  test("a ready app prints its address, its account and its log") {
    assertEquals(
      ready.toString,
      """Ready: http://localhost:8080/ runs the saved code.
        |To use the app, sign in with dev@example.com and the password marcel-dev.
        |App log: /app/data/dev/app.log""".stripMargin
    )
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
    dev.writeState(state(DevOutcome.Ready, SourceSnapshot.read(workspace).fingerprint))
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
