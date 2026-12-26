package marcel.cli.dev

import marcel.cli.workspace.WorkspaceLayout
import marcel.effects.LocalFileStorage
import marcel.server.{
  AppEnv,
  AppPublicUrlEnv,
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
      BootstrapTokenSource.EnvBootstrapTokenPath
    ).foreach(name => assert(DevServer.isDeploymentVariable(name), name))
    List(EnabledLoginMethodsEnv.EnvEnabledLoginMethods, "ANTHROPIC_API_KEY", "PATH")
      .foreach(name => assert(!DevServer.isDeploymentVariable(name), name))
  }

  test("the app gets its settings under the names the runtime reads") {
    val environment = server(workspace(), port = 8123).appEnvironment
    assertEquals(
      environment.keySet,
      Set(
        AppEnv.EnvHost,
        AppEnv.EnvPort,
        AppEnv.EnvAppName,
        AppPublicUrlEnv.EnvAppPublicUrl,
        AppEnv.EnvWebDir,
        AppEnv.EnvDbPath,
        LocalFileStorage.EnvRoot,
        AuthSecretSource.EnvSecretPath,
        BootstrapTokenSource.EnvBootstrapToken,
        AppEnv.EnvPromotion
      )
    )
    assertEquals(environment.get(AppEnv.EnvHost), Some("127.0.0.1"))
    assertEquals(environment.get(AppEnv.EnvPort), Some("8123"))
  }

  test("a long list of changes is cut short") {
    assertEquals(DevServer.summary(List("a", "b", "c")), "a, b, c")
    assertEquals(DevServer.summary(List("a", "b", "c", "d", "e")), "a, b, c and 2 more")
  }

  test("a folder without an app is refused") {
    val folder = workspace()
    assertEquals(server(folder).run(), DevRefusal.NotAnApp(folder.root))
  }

  test("a second run names the address of the first") {
    val app = workspace()
    app.write("project.scala", "")
    val dev = DevDirectory(app)
    val held = dev.lock().getOrElse(fail("the lock is free"))
    dev.writeState(state(DevOutcome.Building))
    assertEquals(server(app).run(), DevRefusal.AlreadyRunning(Some("http://localhost:8123/")))
    held.channel().close()
  }

  List("127.0.0.1", "0.0.0.0", "::1").foreach { address =>
    test(s"a port that another server holds on $address is refused") {
      val app = workspace()
      app.write("project.scala", "")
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
    app.write("project.scala", "")
    val dev = DevDirectory(app)
    dev.writeState(state(DevOutcome.Ready))
    Using.resource(ServerSocket(0, 5, InetAddress.getLoopbackAddress)) { taken =>
      val _ = server(app, taken.getLocalPort).run()
    }
    assertEquals(dev.readState(), None)
    assert(!dev.isRunning)
  }
