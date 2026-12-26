package marcel.cli.dev

import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.net.{InetAddress, ServerSocket}
import java.nio.file.Files
import scala.util.Using

class DevServerSpec extends FunSuite:

  private def workspace() = WorkspaceLayout(Files.createTempDirectory("marcel-dev-server"))

  private def run(workspace: WorkspaceLayout, port: Int = 8080): String =
    DevServer(workspace, port, workspace.root).run()

  test("production settings in the shell do not reach the development app") {
    List("MARCEL_S3_EVENT_LOG_BUCKET", "MARCEL_REQUIRE_PUBLISHED_INDEX", "MARCEL_AUTH_SECRET")
      .foreach(name => assert(DevServer.isDeploymentVariable(name), name))
    List("MARCEL_LOGIN_METHODS", "ANTHROPIC_API_KEY", "PATH")
      .foreach(name => assert(!DevServer.isDeploymentVariable(name), name))
  }

  test("a long list of changes is cut short") {
    assertEquals(DevServer.summary(List("a", "b", "c")), "a, b, c")
    assertEquals(DevServer.summary(List("a", "b", "c", "d", "e")), "a, b, c and 2 more")
  }

  test("a folder without an app is refused") {
    val folder = workspace()
    assertEquals(run(folder), s"${folder.root} is not a Marcel app: it has no project.scala")
  }

  test("a second run names the address of the first") {
    val app = workspace()
    app.write("project.scala", "")
    val dev = DevDirectory(app)
    val held = dev.lock().getOrElse(fail("the lock is free"))
    dev.writeState(
      DevState("http://localhost:8123/", "log", Fingerprint.of(Nil), None, DevOutcome.Building)
    )
    val refusal = run(app)
    assert(refusal.contains("already running at http://localhost:8123/"), refusal)
    held.channel().close()
  }

  test("a taken port is refused, and the app is free for another run") {
    val app = workspace()
    app.write("project.scala", "")
    Using.resource(ServerSocket(0, 1, InetAddress.getLoopbackAddress)) { taken =>
      val refusal = run(app, taken.getLocalPort)
      assert(refusal.startsWith(s"Port ${taken.getLocalPort} is in use."), refusal)
    }
    assert(!DevDirectory(app).isRunning)
  }
