package marcel.cli.cloud

import com.sun.net.httpserver.{HttpExchange, HttpServer}
import munit.FunSuite

import java.net.http.HttpClient
import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.duration.*

class CloudCommandSpec extends FunSuite:

  private final case class Received(call: String, authorization: Option[String], body: String)

  /** A Marcel Cloud that gives each call its next scripted answer. */
  private final class FakeCloud(server: HttpServer, answers: Map[String, List[(Int, String)]]):
    private val pending = AtomicReference(answers)
    private val calls = AtomicReference(List.empty[Received])

    val address: CloudAddress =
      CloudAddress.parse(s"http://127.0.0.1:${server.getAddress.getPort}").get

    def received: List[Received] = calls.get.reverse

    def handle(exchange: HttpExchange): Unit =
      val call = s"${exchange.getRequestMethod} ${exchange.getRequestURI}"
      val body = String(exchange.getRequestBody.readAllBytes(), UTF_8)
      val authorization = Option(exchange.getRequestHeaders.getFirst("Authorization"))
      calls.updateAndGet(Received(call, authorization, body) :: _): Unit
      val (status, answer) =
        pending
          .getAndUpdate(_.updatedWith(call)(_.map(_.drop(1))))
          .get(call)
          .flatMap(_.headOption)
          .getOrElse(500 -> "")
      val bytes = answer.getBytes(UTF_8)
      exchange.sendResponseHeaders(status, if bytes.isEmpty then -1 else bytes.length)
      exchange.getResponseBody.write(bytes)
      exchange.close()

  private final class RecordingTerminal extends CloudTerminal:
    private val waits = AtomicReference(List.empty[FiniteDuration])
    def pauses: List[FiniteDuration] = waits.get.reverse
    def showLogin(login: DeviceLogin, address: CloudAddress): Unit = ()
    def pause(duration: FiniteDuration): Unit = waits.updateAndGet(duration :: _): Unit

  private val terminal = FunFixture[RecordingTerminal](_ => RecordingTerminal(), _ => ())
  private val home = FunFixture[Path](_ => Files.createTempDirectory("marcel-cloud"), _ => ())
  private val fixture = FunFixture.map2(terminal, home)

  private def withCloud(answers: (String, List[(Int, String)])*)(test: FakeCloud => Unit): Unit =
    val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
    val cloud = FakeCloud(server, answers.toMap)
    server.createContext("/", cloud.handle(_)): Unit
    server.start()
    try test(cloud)
    finally server.stop(0)

  private def runner(settings: CloudSettings, terminal: CloudTerminal) =
    CloudCommandRunner(
      settings,
      "ana's laptop",
      CloudClient(_, HttpClient.newHttpClient()),
      terminal
    )

  private def credentialIn(home: Path) = home.resolve("nested/credential.json")

  private val start = "POST /oauth/device_authorization"
  private val poll = "POST /oauth/token"
  private val started = 200 ->
    """{"device_code":"device","user_code":"BCDF-GHJK","verification_uri":"https://c/device",
       "verification_uri_complete":"https://c/device?user_code=BCDF-GHJK","expires_in":600,
       "interval":5}"""
  private val pending = 400 -> """{"error":"authorization_pending"}"""
  private val granted =
    200 -> """{"access_token":"mrcl_login","token_type":"Bearer","expires_in":10}"""
  private val identity =
    200 -> """{"account":{"id":"1","email":"ana@example.com"},"grant":{"kind":"login"}}"""

  fixture.test("login waits as told, then saves a credential only its owner reads") {
    (terminal, home) =>
      withCloud(
        start -> List(started),
        poll -> List(pending, 400 -> """{"error":"slow_down"}""", granted),
        "GET /api/access" -> List(identity)
      ) { cloud =>
        val file = credentialIn(home)
        val settings = CloudSettings(Some(cloud.address), None, file)
        assertEquals(
          runner(settings, terminal).run(CloudCommand.Login),
          Right(CloudResult.SignedIn("ana@example.com"))
        )
        assertEquals(terminal.pauses, List(5.seconds, 5.seconds, 10.seconds))
        assertEquals(cloud.received.head.body, "client_id=marcel-cli&device_name=ana%27s+laptop")
        assertEquals(
          CloudCredentialStore(file).read(),
          Right(Some(CloudCredential(cloud.address, CloudToken("mrcl_login"))))
        )
        assertEquals(
          PosixFilePermissions.toString(Files.getPosixFilePermissions(file)),
          "rw-------"
        )
      }
  }

  fixture.test("a refused login saves nothing") { (terminal, home) =>
    withCloud(start -> List(started), poll -> List(400 -> """{"error":"access_denied"}""")) {
      cloud =>
        val settings = CloudSettings(Some(cloud.address), None, credentialIn(home))
        assertEquals(
          runner(settings, terminal).run(CloudCommand.Login),
          Left(CloudFailure.LoginDenied)
        )
        assert(Files.notExists(credentialIn(home)))
    }
  }

  fixture.test("login gives up when the code expires") { (terminal, home) =>
    withCloud(start -> List(started), poll -> List.fill(200)(pending)) { cloud =>
      val settings = CloudSettings(Some(cloud.address), None, credentialIn(home))
      assertEquals(
        runner(settings, terminal).run(CloudCommand.Login),
        Left(CloudFailure.LoginExpired)
      )
      assertEquals(terminal.pauses.size, 120)
    }
  }

  fixture.test("MARCEL_TOKEN wins over the saved sign-in") { (terminal, home) =>
    withCloud(
      "GET /api/access" -> List(identity),
      "GET /api/apps" -> List(200 -> """{"apps":[]}""")
    ) { cloud =>
      CloudCredentialStore(credentialIn(home))
        .write(CloudCredential(cloud.address, CloudToken("saved")))
      val settings =
        CloudSettings(Some(cloud.address), Some(CloudToken("environment")), credentialIn(home))
      val result = runner(settings, terminal).run(CloudCommand.WhoAmI)
      assertEquals(result.map(_.toString), Right("ana@example.com, with a browser sign-in"))
      assertEquals(cloud.received.flatMap(_.authorization).distinct, List("Bearer environment"))
    }
  }

  fixture.test("a saved sign-in never goes to another address") { (terminal, home) =>
    withCloud() { cloud =>
      val saved = CloudAddress.parse("https://cloud.example.com").get
      CloudCredentialStore(credentialIn(home)).write(CloudCredential(saved, CloudToken("saved")))
      val settings = CloudSettings(Some(cloud.address), None, credentialIn(home))
      assertEquals(
        runner(settings, terminal).run(CloudCommand.WhoAmI),
        Left(CloudFailure.NotSignedIn)
      )
      assertEquals(cloud.received, Nil)
    }
  }

  fixture.test("token create asks for one app and names an app that does not exist") {
    (terminal, home) =>
      val created = 201 ->
        """{"token":{"id":"t1","name":"shop","grant":{"kind":"app","appId":"a1",
           "permissions":["app:read","app:publish"]},"createdAt":0,"expiresAt":86400000,
           "lastUsedAt":null},"secret":"mrcl_new"}"""
      withCloud("POST /api/tokens" -> List(created, 404 -> """{"error":"APP_NOT_FOUND"}""")) {
        cloud =>
          val settings =
            CloudSettings(Some(cloud.address), Some(CloudToken("t")), credentialIn(home))
          val scope =
            TokenScope.App("shop", List(AppPermission.Read, AppPermission.Publish))
          val command = CloudCommand.TokenCreate(NewToken("shop", 90, scope))
          val text = runner(settings, terminal).run(command).map(_.toString)
          assert(text.exists(_.startsWith("mrcl_new\n")), text)
          assert(text.exists(_.contains("1970-01-02")), text)
          assertEquals(
            cloud.received.head.body,
            """{"name":"shop","expiresInDays":90,"scope":{"app":"shop",""" +
              """"permissions":["app:read","app:publish"],"kind":"app"}}"""
          )
          assertEquals(
            runner(settings, terminal).run(command),
            Left(CloudFailure.AppNotFound("shop"))
          )
      }
  }

  fixture.test("logout forgets the sign-in even when Marcel Cloud fails") { (terminal, home) =>
    withCloud("DELETE /api/access" -> List(503 -> "")) { cloud =>
      CloudCredentialStore(credentialIn(home))
        .write(CloudCredential(cloud.address, CloudToken("saved")))
      val settings = CloudSettings(None, None, credentialIn(home))
      assertEquals(
        runner(settings, terminal).run(CloudCommand.Logout),
        Right(CloudResult.SignedOut(isTokenRevoked = false))
      )
      assertEquals(
        runner(settings, terminal).run(CloudCommand.Logout),
        Left(CloudFailure.NotSignedIn)
      )
    }
  }

  test("an address is an https origin, or http on this machine") {
    assertEquals(
      CloudAddress.parse("https://cloud.example.com/").map(_.value),
      Some("https://cloud.example.com")
    )
    assert(CloudAddress.parse("http://localhost:8095").isDefined)
    List("http://cloud.example.com", "https://a.com/path", "https://u@a.com", "nonsense", "")
      .foreach(text => assertEquals(CloudAddress.parse(text), None, text))
  }

  test("settings refuse a bad address and read the home folder") {
    val bad = Map("MARCEL_CLOUD_URL" -> "http://cloud.example.com")
    assertEquals(
      CloudSettings.fromEnvironment(bad.get),
      Left(CloudFailure.BadAddress("http://cloud.example.com"))
    )
    val good = Map("MARCEL_HOME" -> "/home/ana/m", "MARCEL_TOKEN" -> "t")
    assertEquals(
      CloudSettings.fromEnvironment(good.get),
      Right(
        CloudSettings(None, Some(CloudToken("t")), Path.of("/home/ana/m/cloud-credential.json"))
      )
    )
  }

  test("token create needs exactly one reach and a sane expiry") {
    def parse(args: String*) = CloudArguments.parse("token" :: "create" :: args.toList).get
    assertEquals(
      parse("--app", "shop", "--expires", "30d"),
      Right(
        CloudCommand.TokenCreate(
          NewToken(
            "shop",
            30,
            TokenScope.App("shop", List(AppPermission.Read, AppPermission.Publish))
          )
        )
      )
    )
    assert(parse().isLeft)
    assert(parse("--app", "shop", "--account").isLeft)
    assert(parse("--app").isLeft)
    List("30", "0d", "366d", "xd").foreach(value =>
      assert(parse("--account", "--expires", value).isLeft, value)
    )
    assertEquals(CloudArguments.parse(List("app", "verify")), None)
  }
