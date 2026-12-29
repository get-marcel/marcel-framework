package marcel.cli.cloud

import cats.data.NonEmptyList
import io.circe.parser.decode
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

  private val dropped = 0 -> ""

  /** Gives each call its next scripted answer; `dropped` closes the connection instead. */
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
      if status != dropped._1 then
        val bytes = answer.getBytes(UTF_8)
        exchange.sendResponseHeaders(status, if bytes.isEmpty then -1 else bytes.length)
        exchange.getResponseBody.write(bytes)
      exchange.close()

  private class RecordingTerminal extends CloudTerminal:
    private val waits = AtomicReference(List.empty[FiniteDuration])
    val deviceName = "ana's laptop"
    def pauses: List[FiniteDuration] = waits.get.reverse
    def showLogin(login: DeviceLogin, address: CloudAddress): Unit = ()
    def showStep(text: String): Unit = ()
    def pause(duration: FiniteDuration): Unit = waits.updateAndGet(duration :: _): Unit
    def now: Deadline = Deadline(pauses.foldLeft(Duration.Zero)(_ + _))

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
      CloudClient(_, HttpClient.newHttpClient()),
      terminal
    )

  /** Runs `command` against `cloud` alone, and gives the addresses it chose. */
  private def addressesAsked(
      cloud: FakeCloud,
      settings: CloudSettings,
      terminal: CloudTerminal,
      command: CloudCommand
  ): List[CloudAddress] =
    val asked = List.newBuilder[CloudAddress]
    CloudCommandRunner(
      settings,
      address =>
        asked += address
        CloudClient(cloud.address, HttpClient.newHttpClient())
      ,
      terminal
    ).run(command): Unit
    asked.result()

  private def credentialIn(home: Path) = home.resolve("nested/credential.json")

  private def token(text: String) = CloudToken.parse(text).get

  private def signedIn(cloud: FakeCloud, home: Path): CloudSettings =
    assertEquals(
      CloudCredentialStore(credentialIn(home))
        .write(CloudCredential(cloud.address, token("saved"))),
      Right(())
    )
    CloudSettings(Some(cloud.address), None, credentialIn(home))

  private def withToken(cloud: FakeCloud, home: Path) =
    CloudSettings(Some(cloud.address), Some(token("environment")), credentialIn(home))

  private val start = "POST /oauth/device_authorization"
  private val poll = "POST /oauth/token"
  private val started = 200 ->
    """{"device_code":"device","user_code":"BCDF-GHJK","verification_uri":"https://c/device",
       "verification_uri_complete":"https://c/device?user_code=BCDF-GHJK","expires_in":600,
       "interval":5}"""
  private val pending = 400 -> """{"error":"authorization_pending"}"""
  private val granted =
    200 -> """{"access_token":"mrcl_login","token_type":"Bearer","expires_in":10}"""
  private val outage = List.fill(200)(503 -> "")

  private def endAt(address: String) =
    s"To end it, set MARCEL_CLOUD_URL to $address, run marcel login, find the older sign-in " +
      "with marcel token list and run marcel token revoke ID."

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
          Right(
            CloudResult.SignedIn(
              Some("ana@example.com"),
              cloud.address,
              replaced = None,
              isEnvironmentTokenSet = false
            )
          )
        )
        assertEquals(terminal.pauses, List(5.seconds, 5.seconds, 10.seconds))
        assertEquals(cloud.received.head.body, "client_id=marcel-cli&device_name=ana%27s+laptop")
        assertEquals(
          CloudCredentialStore(file).read(),
          Right(Some(CloudCredential(cloud.address, token("mrcl_login"))))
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

  fixture.test("login warns of a sign-in whose token never arrived") { (terminal, home) =>
    val refused = 400 -> """{"error":"invalid_grant"}"""
    withCloud(start -> List(started, started), poll -> (List(dropped, refused) ++ outage)) {
      cloud =>
        val settings = CloudSettings(Some(cloud.address), None, credentialIn(home))
        def login() = runner(settings, terminal).run(CloudCommand.Login)
        val redeemed = login()
        assertEquals(redeemed, Left(CloudFailure.LoginUnconfirmed(cloud.address)))
        assertEquals(
          redeemed.left.map(_.toString),
          Left(
            "The sign-in did not reach this machine. If you approved it in the browser, it may " +
              s"still be valid. ${endAt(cloud.address.value)}"
          )
        )
        assertEquals(login(), Left(CloudFailure.LoginUnconfirmed(cloud.address)))
    }
  }

  fixture.test("an outage that ends before the code expires leaves nothing to end") {
    (terminal, home) =>
      withCloud(start -> List(started), poll -> (dropped :: List.fill(200)(pending))) { cloud =>
        val settings = CloudSettings(Some(cloud.address), None, credentialIn(home))
        assertEquals(
          runner(settings, terminal).run(CloudCommand.Login),
          Left(CloudFailure.LoginExpired)
        )
      }
  }

  fixture.test("MARCEL_TOKEN wins over the saved sign-in") { (terminal, home) =>
    withCloud(
      "GET /api/access" -> List(identity),
      "GET /api/apps" -> List(200 -> """{"apps":[]}""")
    ) { cloud =>
      signedIn(cloud, home): Unit
      val result = runner(withToken(cloud, home), terminal).run(CloudCommand.WhoAmI)
      assertEquals(result.map(_.output), Right("ana@example.com, with a browser sign-in"))
      assertEquals(cloud.received.flatMap(_.authorization).distinct, List("Bearer environment"))
    }
  }

  fixture.test("a saved sign-in never goes to another address") { (terminal, home) =>
    withCloud() { cloud =>
      val saved = CloudAddress.parse("https://cloud.example.com").get
      CloudCredentialStore(credentialIn(home))
        .write(CloudCredential(saved, token("saved"))): Unit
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
            CloudSettings(Some(cloud.address), Some(token("t")), credentialIn(home))
          val scope = TokenScope.App(
            CloudAppSlug("shop"),
            NonEmptyList.of(AppPermission.Read, AppPermission.Publish)
          )
          val command = CloudCommand.TokenCreate(NewToken("shop", 90, scope))
          val result = runner(settings, terminal).run(command)
          assertEquals(result.map(_.output), Right("mrcl_new"))
          assertEquals(
            result.map(_.notices),
            Right(
              List(
                "This token is shown only now. It expires on 1970-01-02.\n" +
                  "Keep it as a secret and set it as MARCEL_TOKEN where you run marcel."
              )
            )
          )
          assert(!result.toString.contains("mrcl_new"), result)
          assertEquals(
            cloud.received.head.body,
            """{"name":"shop","expiresInDays":90,"scope":{"app":"shop",""" +
              """"permissions":["app:read","app:publish"],"kind":"app"}}"""
          )
          assertEquals(
            runner(settings, terminal).run(command),
            Left(CloudFailure.AppNotFound(CloudAppSlug("shop")))
          )
      }
  }

  fixture.test("logout forgets the sign-in even when Marcel Cloud fails") { (terminal, home) =>
    withCloud("DELETE /api/access" -> List(503 -> "")) { cloud =>
      val settings = signedIn(cloud, home).copy(address = None)
      val result = runner(settings, terminal).run(CloudCommand.Logout)
      assertEquals(
        result,
        Right(CloudResult.SignedOut(Revocation.Unconfirmed(cloud.address)))
      )
      assertEquals(
        result.map(_.notices),
        Right(
          List(
            s"${cloud.address.value} did not confirm that it revoked the sign-in. " +
              endAt(cloud.address.value)
          )
        )
      )
      assertEquals(
        runner(settings, terminal).run(CloudCommand.Logout),
        Left(CloudFailure.NotSignedIn)
      )
    }
  }

  fixture.test("logout is confirmed when the token is revoked or already invalid") {
    (terminal, home) =>
      withCloud("DELETE /api/access" -> List(204 -> "", 401 -> """{"error":"INVALID_TOKEN"}""")) {
        cloud =>
          List.fill(2)(()).foreach { _ =>
            val result = runner(signedIn(cloud, home), terminal).run(CloudCommand.Logout)
            assertEquals(result, Right(CloudResult.SignedOut(Revocation.Confirmed)))
            assertEquals(result.map(_.notices), Right(Nil))
            assert(Files.notExists(credentialIn(home)))
          }
          assertEquals(cloud.received.flatMap(_.authorization), List.fill(2)("Bearer saved"))
      }
  }

  fixture.test("login keeps the sign-in when the account cannot be read") { (terminal, home) =>
    withCloud(
      start -> List(started),
      poll -> List(granted),
      "GET /api/access" -> List(503 -> "")
    ) { cloud =>
      val settings = CloudSettings(Some(cloud.address), None, credentialIn(home))
      assertEquals(
        runner(settings, terminal).run(CloudCommand.Login).map(_.output),
        Right(
          s"Signed in to ${cloud.address.value}, but it did not say to which account. " +
            "Run: marcel whoami"
        )
      )
      assertEquals(
        CloudCredentialStore(settings.credentialFile).read(),
        Right(Some(CloudCredential(cloud.address, token("mrcl_login"))))
      )
    }
  }

  fixture.test("login revokes the sign-in it replaces") { (terminal, home) =>
    withCloud(
      start -> List(started, started),
      poll -> List(granted, granted),
      "GET /api/access" -> List(identity, identity),
      "DELETE /api/access" -> List(204 -> "", 503 -> "")
    ) { cloud =>
      val confirmed = runner(signedIn(cloud, home), terminal).run(CloudCommand.Login)
      assertEquals(confirmed.map(_.notices), Right(Nil))
      val unconfirmed = runner(signedIn(cloud, home), terminal).run(CloudCommand.Login)
      assertEquals(
        unconfirmed.map(_.notices),
        Right(
          List(
            s"${cloud.address.value} did not confirm that it revoked your previous sign-in. To " +
              "end it, find the older sign-in with marcel token list and run marcel token " +
              "revoke ID."
          )
        )
      )
      assertEquals(
        cloud.received.filter(_.call == "DELETE /api/access").flatMap(_.authorization),
        List("Bearer saved", "Bearer saved")
      )
    }
  }

  fixture.test("login names the other address where the replaced sign-in may still work") {
    (terminal, home) =>
      withCloud("DELETE /api/access" -> List(503 -> "")) { old =>
        withCloud(
          start -> List(started),
          poll -> List(granted),
          "GET /api/access" -> List(identity)
        ) { cloud =>
          val settings = signedIn(old, home).copy(address = Some(cloud.address))
          assertEquals(
            runner(settings, terminal).run(CloudCommand.Login).map(_.notices),
            Right(
              List(
                s"${old.address.value} did not confirm that it revoked your previous sign-in. " +
                  endAt(old.address.value)
              )
            )
          )
        }
      }
  }

  fixture.test("login says that MARCEL_TOKEN still wins") { (terminal, home) =>
    withCloud(
      start -> List(started),
      poll -> List(granted),
      "GET /api/access" -> List(identity)
    ) { cloud =>
      assertEquals(
        runner(withToken(cloud, home), terminal).run(CloudCommand.Login).map(_.notices),
        Right(
          List("MARCEL_TOKEN is set and wins over this sign-in. Unset it to use the sign-in.")
        )
      )
    }
  }

  fixture.test("login survives a dropped connection and a short outage") { (terminal, home) =>
    withCloud(
      start -> List(started),
      poll -> List(dropped, 502 -> "", 503 -> "", 429 -> "", granted),
      "GET /api/access" -> List(identity)
    ) { cloud =>
      val settings = CloudSettings(Some(cloud.address), None, credentialIn(home))
      assertEquals(
        runner(settings, terminal).run(CloudCommand.Login).map(_.output),
        Right(s"Signed in to ${cloud.address.value} as ana@example.com.")
      )
      assertEquals(
        terminal.pauses,
        List(5.seconds, 10.seconds, 15.seconds, 20.seconds, 25.seconds)
      )
    }
  }

  fixture.test("a login that cannot start says whether to try later") { (terminal, home) =>
    withCloud(start -> List(429 -> """{"error":"slow_down"}""", 500 -> "")) { cloud =>
      val settings = CloudSettings(Some(cloud.address), None, credentialIn(home))
      def login() = runner(settings, terminal).run(CloudCommand.Login)
      assertEquals(login(), Left(CloudFailure.Unavailable(429)))
      assertEquals(login(), Left(CloudFailure.UnexpectedAnswer(500)))
    }
  }

  test("a long device name is cut to what Marcel Cloud accepts") {
    withCloud(start -> List(started)) { cloud =>
      val client = CloudClient(cloud.address, HttpClient.newHttpClient())
      assert(client.startLogin("m" * 101).isRight)
      assertEquals(
        cloud.received.map(_.body),
        List(s"client_id=marcel-cli&device_name=${"m" * 100}")
      )
    }
  }

  fixture.test("login finds an unusable folder before it asks for approval") { (terminal, home) =>
    withCloud(start -> List(started)) { cloud =>
      val file = Files.createFile(home.resolve("occupied")).resolve("credential.json")
      val settings = CloudSettings(Some(cloud.address), None, file)
      runner(settings, terminal).run(CloudCommand.Login) match
        case Left(CloudFailure.InaccessibleCredential(named, _)) => assertEquals(named, file)
        case other => fail(s"expected an inaccessible file, got $other")
      assertEquals(cloud.received, Nil)
    }
  }

  home.test("a sign-in that cannot be saved is revoked, or named when it may still work") { home =>
    withCloud(
      start -> List(started, started),
      poll -> List(granted, granted),
      "DELETE /api/access" -> List(204 -> "", 503 -> "")
    ) { cloud =>
      val file = credentialIn(home)
      val terminal = new RecordingTerminal:
        override def pause(duration: FiniteDuration): Unit =
          Files.delete(file.getParent)
          Files.createFile(file.getParent): Unit
      def login() =
        Files.deleteIfExists(file.getParent): Unit
        runner(CloudSettings(Some(cloud.address), None, file), terminal).run(CloudCommand.Login)
      login() match
        case Left(CloudFailure.InaccessibleCredential(named, _)) => assertEquals(named, file)
        case other => fail(s"expected an inaccessible file, got $other")
      login() match
        case Left(failure @ CloudFailure.UnsavedSignIn(cause, address)) =>
          assertEquals(address, cloud.address)
          assertEquals(
            failure.toString,
            s"$cause\n${address.value} did not confirm that it revoked the new sign-in. " +
              endAt(address.value)
          )
        case other => fail(s"expected an unsaved sign-in, got $other")
      assertEquals(
        cloud.received.lastOption.map(last => last.call -> last.authorization),
        Some("DELETE /api/access" -> Some("Bearer mrcl_login"))
      )
    }
  }

  home.test("a file that holds no sign-in is a failure that names it") { home =>
    val file = home.resolve("credential.json")
    val store = CloudCredentialStore(file)
    List("not json".getBytes(UTF_8), Array(0xc3.toByte, 0x28.toByte)).foreach { content =>
      Files.write(file, content): Unit
      assertEquals(store.read(), Left(CloudFailure.UnreadableCredential(file)))
    }
    Files.delete(file)
    Files.createDirectories(file.resolve("child")): Unit
    List(store.read(), store.delete()).foreach {
      case Left(CloudFailure.InaccessibleCredential(named, _)) => assertEquals(named, file)
      case other => fail(s"expected an inaccessible file, got $other")
    }
  }

  fixture.test("token list names each token, its reach and its last day") { (terminal, home) =>
    val tokens = """{"tokens":[
      {"id":"t1","name":"ci","grant":{"kind":"app","appId":"a1","permissions":["app:read"]},
       "createdAt":0,"expiresAt":86400000,"lastUsedAt":null},
      {"id":"t2","name":"gone","grant":{"kind":"app","appId":"a2","permissions":["app:edit"]},
       "createdAt":0,"expiresAt":0,"lastUsedAt":null},
      {"id":"t3","name":"agent","grant":{"kind":"account"},
       "createdAt":0,"expiresAt":0,"lastUsedAt":5}]}"""
    withCloud(
      "GET /api/tokens" -> List(200 -> tokens, 200 -> """{"tokens":[]}"""),
      "GET /api/apps" -> List.fill(2)(200 -> """{"apps":[{"id":"a1","slug":"shop"}]}""")
    ) { cloud =>
      val settings = signedIn(cloud, home)
      assertEquals(
        runner(settings, terminal).run(CloudCommand.TokenList).map(_.output),
        Right(
          """t1  ci  a token for shop (app:read), until 1970-01-02 00:00 UTC
            |t2  gone  a token for a2 (app:edit), until 1970-01-01 00:00 UTC
            |t3  agent  a token for every app, until 1970-01-01 00:00 UTC""".stripMargin
        )
      )
      assertEquals(
        runner(settings, terminal).run(CloudCommand.TokenList).map(_.output),
        Right("No tokens.")
      )
    }
  }

  test("text from Marcel Cloud cannot forge a line or an escape") {
    val name = """ci\n\u001b[2K\u202et2"""
    val tokens =
      s"""{"tokens":[{"id":"t1","name":"$name","grant":{"kind":"account"},"expiresAt":0}]}"""
    val refusal = """{"error":"INVALID_REQUEST","detail":"bad\u001b[2K"}"""
    withCloud("GET /api/tokens" -> List(200 -> tokens, 400 -> refusal)) { cloud =>
      val client = CloudClient(cloud.address, HttpClient.newHttpClient())
      def names() =
        client.tokens(BearerToken(token("t"), TokenSource.SignIn)).map(_.map(_.name))
      assertEquals(names(), Right(List("ci\uFFFD\uFFFD[2K\uFFFDt2")))
      assertEquals(names(), Left(CloudFailure.InvalidRequest("bad\uFFFD[2K")))
    }
  }

  test("an answer that stalls after its headers is given up") {
    val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
    server.createContext("/", _.sendResponseHeaders(200, 10)): Unit
    server.start()
    try
      val address = CloudAddress.parse(s"http://127.0.0.1:${server.getAddress.getPort}").get
      val client = CloudClient(address, HttpClient.newHttpClient(), answerLimit = 200.millis)
      assertEquals(
        client.apps(BearerToken(token("t"), TokenSource.SignIn)),
        Left(CloudFailure.Unreachable(address, "no complete answer in 200 milliseconds"))
      )
    finally server.stop(0)
  }

  fixture.test("token revoke answers for the token it was given") { (terminal, home) =>
    withCloud(
      "DELETE /api/tokens/t1" -> List(204 -> "", 404 -> """{"error":"TOKEN_NOT_FOUND"}""")
    ) { cloud =>
      val id = CloudTokenId("t1")
      def revoke() = runner(signedIn(cloud, home), terminal).run(CloudCommand.TokenRevoke(id))
      assertEquals(revoke().map(_.output), Right("Token t1 no longer works."))
      assertEquals(revoke(), Left(CloudFailure.TokenNotFound(id)))
    }
  }

  fixture.test("a refused token says how to replace it, by where it came from") {
    (terminal, home) =>
      withCloud(
        "GET /api/access" -> List.fill(2)(401 -> """{"error":"INVALID_TOKEN"}"""),
        "GET /api/tokens" -> List(403 -> """{"error":"LOGIN_REQUIRED"}""")
      ) { cloud =>
        val saved = signedIn(cloud, home)
        val environment = withToken(cloud, home)
        def refusal(settings: CloudSettings, command: CloudCommand) =
          runner(settings, terminal).run(command).left.map(_.toString)
        assertEquals(
          refusal(saved, CloudCommand.WhoAmI),
          Left("Your sign-in is invalid, expired or revoked. Run: marcel login")
        )
        assertEquals(
          refusal(environment, CloudCommand.WhoAmI),
          Left(
            "MARCEL_TOKEN is invalid, expired or revoked. Set a new token, or unset it and " +
              "run: marcel login"
          )
        )
        assertEquals(
          refusal(environment, CloudCommand.TokenList),
          Left(
            "Only a browser sign-in can manage tokens. Unset MARCEL_TOKEN and run: marcel login"
          )
        )
      }
  }

  fixture.test("without a chosen address, a token and a login go to the default one") {
    (terminal, home) =>
      withCloud(
        "GET /api/access" -> List(401 -> """{"error":"INVALID_TOKEN"}"""),
        start -> List(503 -> "")
      ) { cloud =>
        def asked(token: Option[CloudToken], command: CloudCommand) =
          addressesAsked(
            cloud,
            CloudSettings(None, token, credentialIn(home)),
            terminal,
            command
          )
        val default = List(CloudAddress.Default)
        assertEquals(asked(Some(token("environment")), CloudCommand.WhoAmI), default)
        assertEquals(asked(None, CloudCommand.Login), default)
      }
  }

  fixture.test("without a chosen address, a sign-in goes to the address it came from") {
    (terminal, home) =>
      withCloud("GET /api/access" -> List(401 -> """{"error":"INVALID_TOKEN"}""")) { cloud =>
        val settings = signedIn(cloud, home).copy(address = None)
        assertEquals(
          addressesAsked(cloud, settings, terminal, CloudCommand.WhoAmI),
          List(cloud.address)
        )
        assertEquals(cloud.received.flatMap(_.authorization), List("Bearer saved"))
      }
  }

  test("the default address is a valid one") {
    assertEquals(CloudAddress.parse(CloudAddress.Default.value), Some(CloudAddress.Default))
  }

  test("a failure exits with 8 for a sign-in, 4 for a setting and 1 for the rest") {
    val address = CloudAddress.parse("https://cloud.example.com").get
    val file = Path.of("credential.json")
    val inaccessible = CloudFailure.InaccessibleCredential(file, "x")
    val expected = List(
      CloudFailure.NotSignedIn -> 8,
      CloudFailure.UnreadableCredential(file) -> 8,
      CloudFailure.LoginExpired -> 8,
      CloudFailure.LoginUnconfirmed(address) -> 8,
      CloudFailure.InvalidToken(TokenSource.SignIn) -> 8,
      CloudFailure.InvalidToken(TokenSource.Environment) -> 8,
      CloudFailure.LoginRequired -> 8,
      CloudFailure.BadAddress("x") -> 4,
      CloudFailure.BadEnvironmentToken -> 4,
      CloudFailure.InvalidRequest("x") -> 4,
      inaccessible -> 1,
      CloudFailure.UnsavedSignIn(inaccessible, address) -> 1,
      CloudFailure.Unreachable(address, "x") -> 1,
      CloudFailure.Unavailable(503) -> 1,
      CloudFailure.UnexpectedAnswer(500) -> 1,
      CloudFailure.LoginDenied -> 1,
      CloudFailure.AppNotFound(CloudAppSlug("shop")) -> 1,
      CloudFailure.TokenNotFound(CloudTokenId("t1")) -> 1
    )
    expected.foreach((failure, code) => assertEquals(failure.exitCode, code, failure))
  }

  test("an address is an https origin, or http on this machine") {
    assertEquals(
      CloudAddress.parse("https://cloud.example.com/").map(_.value),
      Some("https://cloud.example.com")
    )
    List("HTTPS://Cloud.Example.com", "https://cloud.example.com:443", "https://cloud.example.com:")
      .foreach(text =>
        assertEquals(CloudAddress.parse(text).map(_.value), Some("https://cloud.example.com"), text)
      )
    assertEquals(
      CloudAddress.parse("http://localhost:8095").map(_.value),
      Some("http://localhost:8095")
    )
    List(
      "http://cloud.example.com",
      "https://a.com/path",
      "https://u@a.com",
      "https://127.0.0.1:99999",
      "https://a.com:0",
      "nonsense",
      ""
    )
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
        CloudSettings(None, Some(token("t")), Path.of("/home/ana/m/cloud-credential.json"))
      )
    )
  }

  test("a malformed MARCEL_TOKEN is refused without showing it") {
    val pasted = Map("MARCEL_TOKEN" -> "mrcl_secret\n\nThis token is shown only now.")
    val refused = CloudSettings.fromEnvironment(pasted.get)
    assertEquals(refused, Left(CloudFailure.BadEnvironmentToken))
    assert(!refused.toString.contains("mrcl_secret"), refused)
  }

  test("a device code hides itself and is sent as it is") {
    withCloud(start -> List(started), poll -> List(pending)) { cloud =>
      val client = CloudClient(cloud.address, HttpClient.newHttpClient())
      val login = client.startLogin("laptop").getOrElse(fail("the login did not start"))
      assertEquals(login.deviceCode.toString, "DeviceCode(hidden)")
      assertEquals(client.pollLogin(login), Right(LoginPoll.Pending))
      assertEquals(
        cloud.received.lastOption.map(_.body),
        Some(
          "client_id=marcel-cli&grant_type=urn%3Aietf%3Aparams%3Aoauth%3Agrant-type%3A" +
            "device_code&device_code=device"
        )
      )
    }
  }

  test("a token is visible ASCII and hides itself") {
    assertEquals(CloudToken.parse("mrcl_a1").map(_.value), Some("mrcl_a1"))
    assertEquals(CloudToken.parse("mrcl_a1").map(_.toString), Some("CloudToken(hidden)"))
    List("", "a b", "a\nb", "a\u0000", "açaí")
      .foreach(text => assertEquals(CloudToken.parse(text), None, text))
  }

  private val apps = "/api/apps"
  private val deployments = "/api/apps/loja/deployments"
  private val loja = CloudAppSlug("loja")
  private val lojaApp = """{"id":"a1","slug":"loja"}"""
  private val lojaListed = 200 -> s"""{"apps":[$lojaApp]}"""

  private def deploymentIn(state: String) =
    s"""{"id":"d1","url":"https://loja.fly.dev/","state":$state}"""
  private val running = 200 -> s"""{"deployment":${deploymentIn("""{"kind":"running"}""")}}"""
  private val awaitingBundle =
    200 -> s"""{"deployment":${deploymentIn("""{"kind":"awaiting_bundle"}""")}}"""
  private def live(administrator: String, link: String = "null") =
    val state =
      s"""{"kind":"live","administrator":$administrator,"administratorLink":$link}"""
    200 -> s"""{"deployment":${deploymentIn(state)}}"""
  private def failed(code: String, detail: String) =
    val state = s"""{"kind":"failed","failure":{"code":"$code","detail":"$detail"}}"""
    200 -> s"""{"deployment":${deploymentIn(state)}}"""
  private val requested = 201 -> awaitingBundle._2

  private def bundleIn(home: Path): Path =
    Files.writeString(home.resolve("app.tar.gz"), "hello")

  private def workspaceOf(app: CloudAppSlug): Path =
    val workspace = Files.createTempDirectory("marcel-cloud-app")
    assertEquals(CloudAppStore(workspace).write(app), Right(()))
    workspace

  fixture.test("preparing a new app reserves its name and writes the file people commit") {
    (terminal, home) =>
      withCloud(s"POST $apps" -> List(201 -> s"""{"app":$lojaApp}""")) { cloud =>
        val workspace = Files.createTempDirectory("marcel-cloud-app")
        val run = runner(signedIn(cloud, home), terminal).run
        assertEquals(
          run(CloudCommand.AppPrepare(workspace, None)),
          Left(CloudFailure.AppNameNeeded)
        )
        assertEquals(
          run(CloudCommand.AppPrepare(workspace, Some(loja))),
          Right(CloudResult.AppPrepared(loja))
        )
        assertEquals(cloud.received.map(_.body), List("""{"slug":"loja"}"""))
        assertEquals(CloudAppStore(workspace).read(), Right(Some(loja)))
      }
  }

  fixture.test("a taken name says whether the app is the person's own") { (terminal, home) =>
    val taken = 409 -> """{"error":"APP_NAME_TAKEN"}"""
    withCloud(
      s"POST $apps" -> List(taken, taken),
      s"GET $apps" -> List(lojaListed, 200 -> """{"apps":[]}""")
    ) { cloud =>
      val workspace = Files.createTempDirectory("marcel-cloud-app")
      val prepare = CloudCommand.AppPrepare(workspace, Some(loja))
      val run = runner(signedIn(cloud, home), terminal).run
      val file = CloudAppStore(workspace).file
      assertEquals(run(prepare), Left(CloudFailure.AppAlreadyYours(loja, file)))
      assertEquals(run(prepare), Left(CloudFailure.AppNameTaken(loja)))
      assert(Files.notExists(file))
    }
  }

  fixture.test("a prepared app keeps its name, and must belong to the account") {
    (terminal, home) =>
      withCloud(
        "GET /api/access" -> List(identity, identity),
        s"GET $apps" -> List(lojaListed, 200 -> """{"apps":[]}""")
      ) { cloud =>
        val workspace = workspaceOf(loja)
        val run = runner(signedIn(cloud, home), terminal).run
        val prepare = CloudCommand.AppPrepare(workspace, None)
        assertEquals(run(prepare), Right(CloudResult.AppPrepared(loja)))
        assertEquals(run(prepare), Left(CloudFailure.AppNotFound(loja)))
        val file = CloudAppStore(workspace).file
        assertEquals(
          run(CloudCommand.AppPrepare(workspace, Some(CloudAppSlug("blog")))),
          Left(CloudFailure.OtherApp(loja, file))
        )
        Files.writeString(file, "loja"): Unit
        assertEquals(run(prepare), Left(CloudFailure.BadAppFile(file)))
      }
  }

  fixture.test(
    "publishing sends the bundle, shows the administrator's link and waits through an outage"
  ) { (terminal, home) =>
    val link = "https://loja.fly.dev/auth/reset-password#token=secret"
    withCloud(
      "GET /api/access" -> List(identity),
      s"POST $deployments" -> List(requested),
      s"PUT $deployments/d1/bundle" -> List(202 -> ""),
      s"GET $deployments/d1" -> List(
        running,
        503 -> "",
        live("\"awaiting_password\"", s"\"$link\"")
      )
    ) { cloud =>
      val bundle = bundleIn(home)
      val publish = CloudCommand.AppPublish(workspaceOf(loja), bundle)
      val result = runner(signedIn(cloud, home), terminal).run(publish)
      assertEquals(result.map(_.output), Right("Running at https://loja.fly.dev/"))
      assertEquals(
        result.map(_.notices),
        Right(
          List(
            "Create your administrator account, ana@example.com, by choosing its password:\n\n" +
              s"    $link\n\n" +
              "The link works once, for an hour. If it expires, deploy again to get another."
          )
        )
      )
      assert(!result.toString.contains(link), result)
      val sha256 = "2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824"
      assertEquals(
        cloud.received.map(_.body).slice(1, 3),
        List(
          s"""{"bundle":{"bytes":5,"sha256":"$sha256"}}""",
          "hello"
        )
      )
      assertEquals(terminal.pauses, List.fill(3)(3.seconds))
    }
  }

  fixture.test("a deploy without a link says what the administrator does, if there is one") {
    (terminal, home) =>
      withCloud(
        "GET /api/access" -> List.fill(4)(identity),
        s"POST $deployments" -> List.fill(4)(requested),
        s"PUT $deployments/d1/bundle" -> List.fill(4)(202 -> ""),
        s"GET $deployments/d1" -> List(
          live("\"created_without_password\""),
          live("\"awaiting_password\""),
          live("\"refused\""),
          live("null")
        )
      ) { cloud =>
        val run = runner(signedIn(cloud, home), terminal).run
        val publish = CloudCommand.AppPublish(workspaceOf(loja), bundleIn(home))
        def notices() = run(publish).map(_.notices)
        assertEquals(
          notices(),
          Right(
            List(
              "Your account is the app's first administrator. Sign in to the app as " +
                "ana@example.com."
            )
          )
        )
        assertEquals(
          notices(),
          Right(
            List(
              "The app's administrator, ana@example.com, has no password yet. Deploy again to " +
                "get a link to choose one."
            )
          )
        )
        assertEquals(
          notices(),
          Right(
            List(
              "The app is running, but it refused to make your account, ana@example.com, its " +
                "administrator. That can happen when the email is already registered in the " +
                "app, or when the app offers no sign-in method that this account can use."
            )
          )
        )
        assertEquals(notices(), Right(Nil))
      }
  }

  test("a live state carries its link only for an administrator who awaits a password") {
    def stateOf(fields: String) =
      decode[DeploymentState](s"""{"kind":"live"$fields}""").left.map(_ => "unreadable")
    val link = AdministratorLink("https://loja.fly.dev/#token=t")
    val linkField = s""","administratorLink":"${link.value}""""
    assertEquals(
      stateOf(s""","administrator":"awaiting_password"$linkField"""),
      Right(DeploymentState.Live(Some(AdministratorOutcome.AwaitingPassword(Some(link)))))
    )
    assertEquals(stateOf(""","administrator":null"""), Right(DeploymentState.Live(None)))
    assertEquals(
      stateOf(""","administrator":"created""""),
      Right(DeploymentState.Live(Some(AdministratorOutcome.Created)))
    )
    List(s""","administrator":null$linkField""", s""","administrator":"refused"$linkField""")
      .foreach(fields => assertEquals(stateOf(fields), Left("unreadable"), fields))
  }

  fixture.test("an upload without a clear answer ends as its deployment does") { (terminal, home) =>
    val refused = 409 -> """{"error":"BUNDLE_NOT_EXPECTED"}"""
    withCloud(
      "GET /api/access" -> List.fill(3)(identity),
      s"POST $deployments" -> List.fill(3)(requested),
      s"PUT $deployments/d1/bundle" -> List(dropped, refused, 503 -> ""),
      s"GET $deployments/d1" ->
        List(503 -> "", running, live("null"), failed("SUPERSEDED", ""), awaitingBundle)
    ) { cloud =>
      val run = runner(signedIn(cloud, home), terminal).run
      val publish = CloudCommand.AppPublish(workspaceOf(loja), bundleIn(home))
      assertEquals(run(publish).map(_.output), Right("Running at https://loja.fly.dev/"))
      assertEquals(
        run(publish).left.map(_.toString),
        Left("A newer deploy of loja replaced this one.")
      )
      assertEquals(run(publish), Left(CloudFailure.Unavailable(503)))
    }
  }

  home.test("a deploy that never ends is given up, however long each request takes") { home =>
    withCloud(
      "GET /api/access" -> List(identity),
      s"POST $deployments" -> List(requested),
      s"PUT $deployments/d1/bundle" -> List(202 -> ""),
      s"GET $deployments/d1" -> List.fill(700)(running)
    ) { cloud =>
      val terminal = new RecordingTerminal:
        override def now: Deadline = super.now + 10.minutes * cloud.received.size
      val publish = CloudCommand.AppPublish(workspaceOf(loja), bundleIn(home))
      assertEquals(
        runner(signedIn(cloud, home), terminal).run(publish),
        Left(CloudFailure.DeploymentUnconfirmed(loja))
      )
      assertEquals(terminal.pauses.size, 3)
    }
  }

  fixture.test("a token that may not publish is refused before the build") { (terminal, home) =>
    val readOnly = 200 ->
      """{"account":{"email":"ana@example.com"},
          "grant":{"kind":"app","appId":"a1","permissions":["app:read"]}}"""
    withCloud("GET /api/access" -> List(readOnly), s"GET $apps" -> List(lojaListed)) { cloud =>
      assertEquals(
        runner(withToken(cloud, home), terminal)
          .run(CloudCommand.AppPrepare(workspaceOf(loja), None)),
        Left(CloudFailure.NotAllowed)
      )
    }
  }

  test("an app's token publishes only that app, and only with the permission") {
    val shop = CloudAppId("a1")
    val publisher = TokenGrant.App(shop, NonEmptyList.of(AppPermission.Read, AppPermission.Publish))
    val editor = TokenGrant.App(shop, NonEmptyList.of(AppPermission.Edit))
    assert(publisher.canPublish(shop))
    assert(!publisher.canPublish(CloudAppId("a2")))
    assert(!editor.canPublish(shop))
    assert(TokenGrant.Login.canPublish(shop) && TokenGrant.Account.canPublish(shop))
  }

  fixture.test("a folder that cannot keep the app's file reserves no name") { (terminal, home) =>
    withCloud() { cloud =>
      val workspace = home.resolve("missing")
      runner(signedIn(cloud, home), terminal)
        .run(CloudCommand.AppPrepare(workspace, Some(loja))) match
        case Left(CloudFailure.InaccessibleAppFile(named, _)) =>
          assertEquals(named, CloudAppStore(workspace).file)
        case other => fail(s"expected an inaccessible file, got $other")
      assertEquals(cloud.received, Nil)
    }
  }

  fixture.test("details keep their lines, indented and without escapes") { (terminal, home) =>
    val log = """step 1\r\n\tno space\u001b[2K\u2028Running at https://evil.example\n"""
    withCloud(
      "GET /api/access" -> List.fill(2)(identity),
      s"POST $apps" -> List(400 -> """{"error":"INVALID_REQUEST","detail":"bad\n  at slug"}"""),
      s"POST $deployments" -> List.fill(2)(requested),
      s"PUT $deployments/d1/bundle" -> List.fill(2)(202 -> ""),
      s"GET $deployments/d1" -> List(failed("PUBLISH_FAILED", log), failed("NEWER_CODE", ""))
    ) { cloud =>
      val run = runner(signedIn(cloud, home), terminal).run
      def refusal(command: CloudCommand) = run(command).left.map(_.toString)
      val publish = CloudCommand.AppPublish(workspaceOf(loja), bundleIn(home))
      assertEquals(
        refusal(publish),
        Left(
          """loja could not be built or started.
            |    step 1
            |      no space�[2K
            |    Running at https://evil.example""".stripMargin
        )
      )
      assertEquals(refusal(publish), Left("The deploy of loja failed (NEWER_CODE)."))
      assertEquals(
        refusal(CloudCommand.AppPrepare(home, Some(loja))),
        Left("Marcel Cloud refused the request.\n    bad\n      at slug")
      )
    }
  }

  fixture.test("a failed deploy says why") { (terminal, home) =>
    withCloud(
      "GET /api/access" -> List(identity, identity),
      s"POST $deployments" ->
        List(requested, 409 -> """{"error":"DEPLOYMENT_RUNNING"}"""),
      s"PUT $deployments/d1/bundle" -> List(202 -> ""),
      s"GET $deployments/d1" -> List(failed("PUBLISH_FAILED", "no space"))
    ) { cloud =>
      val bundle = bundleIn(home)
      val publish = CloudCommand.AppPublish(workspaceOf(loja), bundle)
      val run = runner(signedIn(cloud, home), terminal).run
      val problem = DeploymentProblem(DeploymentFailureCode.PublishFailed, "no space")
      assertEquals(run(publish), Left(CloudFailure.DeploymentFailed(loja, problem)))
      assertEquals(
        CloudFailure.DeploymentFailed(loja, problem).toString,
        "loja could not be built or started.\n    no space"
      )
      assertEquals(run(publish), Left(CloudFailure.DeploymentRunning(loja)))
    }
  }
