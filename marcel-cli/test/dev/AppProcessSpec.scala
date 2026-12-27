package marcel.cli.dev

import munit.FunSuite

import java.nio.file.Files
import java.util.concurrent.{CompletableFuture, TimeUnit}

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

  test("a stop returns for an app that its parent never reaps") {
    val parent = ProcessBuilder("bash", "-c", "sleep 60 & echo $!; exec sleep 60").start()
    try
      val app = ProcessHandle.of(parent.inputReader().readLine().toLong).get
      val _ = CompletableFuture.runAsync(() => AppProcess.stop(app)).get(10, TimeUnit.SECONDS)
    finally
      val _ = parent.destroyForcibly()
  }
