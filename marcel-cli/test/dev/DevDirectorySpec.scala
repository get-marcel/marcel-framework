package marcel.cli.dev

import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.nio.file.Files

class DevDirectorySpec extends FunSuite:

  private def directory() =
    DevDirectory(WorkspaceLayout(Files.createTempDirectory("marcel-dev-directory")))

  test("only one run holds an app, and releasing it lets another in") {
    val dev = directory()
    assert(!dev.isRunning)
    val held = dev.lock().getOrElse(fail("the first run must get the lock"))
    assert(dev.isRunning)
    assertEquals(dev.lock(), None)
    held.channel().close()
    assert(!dev.isRunning)
    dev.lock().foreach(_.channel().close())
  }

  test("the state reads back as written, and is gone once deleted") {
    val dev = directory()
    assertEquals(dev.readState(), None)
    List(
      DevOutcome.Building,
      DevOutcome.Ready,
      DevOutcome.Failed(List(DevProblem(DevStep.CompileServer, "[error] no")))
    ).foreach { outcome =>
      val sources = Fingerprint.of(Nil)
      val state =
        DevState("http://localhost:8080/", "/app/data/dev/app.log", sources, Some(sources), outcome)
      dev.writeState(state)
      assertEquals(dev.readState(), Some(state))
    }
    dev.deleteState()
    assertEquals(dev.readState(), None)
  }

  test("the auth secret survives a restart") {
    val dev = directory()
    dev.lock().foreach(_.channel().close())
    dev.createAuthSecret()
    val secret = Files.readAllBytes(dev.authSecret).toList
    assertEquals(secret.size, 32)
    dev.createAuthSecret()
    assertEquals(Files.readAllBytes(dev.authSecret).toList, secret)
  }

  test("a leftover app is found while it runs, and never mistaken for another process") {
    val dev = directory()
    dev.lock().foreach(_.channel().close())
    assertEquals(dev.leftoverApp(), None)
    val app = ProcessBuilder("sleep", "60").start()
    try
      dev.recordApp(app.toHandle)
      assertEquals(dev.leftoverApp(), Some(app.toHandle))
      val record = dev.root.resolve("app-process.json")
      val reused =
        Files.readString(record).replaceAll("\"startedAt\":\"\\d+", "\"startedAt\":\"1999")
      Files.writeString(record, reused)
      assertEquals(dev.leftoverApp(), None)
      dev.recordApp(app.toHandle)
      AppProcess.stop(app.toHandle)
      assertEquals(dev.leftoverApp(), None)
    finally
      val _ = app.destroyForcibly()
  }

  test("the development account is remembered") {
    val dev = directory()
    dev.lock().foreach(_.channel().close())
    assert(!dev.hasDevAccount)
    dev.recordDevAccount()
    assert(dev.hasDevAccount)
  }
