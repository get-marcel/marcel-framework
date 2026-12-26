package marcel.cli.dev

import munit.FunSuite

import java.nio.file.Files

class AppProcessSpec extends FunSuite:

  test("an app that cannot start leaves its reason in the output and the log") {
    val log = Files.createTempFile("marcel-dev-app", ".log")
    val launch = AppLaunch(
      classpath = List(log),
      environment = Map("MARCEL_PORT" -> "1"),
      removedVariables = Set("MARCEL_AUTH_SECRET"),
      log = log
    )
    val app = AppProcess.start(launch)
    val _ = app.handle.onExit().get()
    assert(!app.isAlive)
    assert(app.finalOutput.contains("marcel.server.AppRunner"), app.finalOutput)
    assertEquals(Files.readString(log).trim, app.finalOutput)
  }
