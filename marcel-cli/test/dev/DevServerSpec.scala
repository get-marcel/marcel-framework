package marcel.cli.dev

import marcel.cli.workspace.WorkspaceLayout
import marcel.server.{
  AppEnv,
  AuthSecretSource,
  BootstrapTokenSource,
  EnabledLoginMethodsEnv,
  S3EventLogEnv
}
import munit.FunSuite

import java.net.http.HttpClient
import java.net.{InetAddress, ServerSocket}
import java.nio.file.Files
import scala.util.{Try, Using}

class DevServerSpec extends FunSuite:

  private def workspace() = WorkspaceLayout(Files.createTempDirectory("marcel-dev-server"))

  private def server(workspace: WorkspaceLayout, port: Int = 8080): DevServer =
    DevServer(workspace, port, workspace.root, HttpClient.newHttpClient())

  private def state(outcome: DevOutcome) =
    DevState("http://localhost:8123/", "log", Fingerprint.of(Nil), None, outcome)

  test("production settings in the shell do not reach the development app") {
    List(
      S3EventLogEnv.EnvBucket,
      AppEnv.EnvRequirePublishedIndex,
      AuthSecretSource.EnvSecret,
      BootstrapTokenSource.EnvBootstrapTokenPath,
      "MARCEL_TOKEN"
    ).foreach(name => assert(DevServer.isDeploymentVariable(name), name))
    List(EnabledLoginMethodsEnv.EnvEnabledLoginMethods, "ANTHROPIC_API_KEY", "PATH")
      .foreach(name => assert(!DevServer.isDeploymentVariable(name), name))
  }

  test("a long list of changes is cut short") {
    assertEquals(DevServer.summary(List("a", "b", "c")), "a, b, c")
    assertEquals(DevServer.summary(List("a", "b", "c", "d", "e")), "a, b, c and 2 more")
  }

  test("an app whose project files cannot be written is refused and freed") {
    val app = workspace()
    val freePort = Using.resource(ServerSocket(0))(_.getLocalPort)
    assertEquals(server(app, freePort).run(), DevRefusal.ProjectNotWritten)
    assert(!DevDirectory(app).isRunning)
  }

  test("a second run names the address of the first") {
    val app = workspace()
    val dev = DevDirectory(app)
    val held = dev.lock().getOrElse(fail("the lock is free"))
    dev.writeState(state(DevOutcome.Building))
    assertEquals(server(app).run(), DevRefusal.AlreadyRunning(Some("http://localhost:8123/")))
    held.channel().close()
  }

  List("127.0.0.1", "0.0.0.0", "::1").foreach { address =>
    test(s"a port that another server holds on $address is refused") {
      val app = workspace()
      val bound = Try(ServerSocket(0, 5, InetAddress.getByName(address)))
      assume(bound.isSuccess, s"this machine has no $address")
      Using.resource(bound.get) { taken =>
        val port = taken.getLocalPort
        assertEquals(server(app, port).run(), DevRefusal.PortInUse(port))
      }
    }
  }

  test("a refused run frees the app and leaves no answer of an earlier run") {
    val app = workspace()
    val dev = DevDirectory(app)
    dev.writeState(state(DevOutcome.Ready(TranslationProblems.Findings(Nil))))
    Using.resource(ServerSocket(0, 5, InetAddress.getLoopbackAddress)) { taken =>
      val _ = server(app, taken.getLocalPort).run()
    }
    assertEquals(dev.readState(), None)
    assert(!dev.isRunning)
  }
