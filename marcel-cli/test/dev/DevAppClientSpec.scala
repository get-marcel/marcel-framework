package marcel.cli.dev

import com.sun.net.httpserver.HttpServer
import io.circe.syntax.*
import munit.FunSuite

import java.net.http.HttpClient
import java.net.{InetAddress, InetSocketAddress, ServerSocket}
import java.nio.charset.StandardCharsets
import java.util.concurrent.atomic.AtomicReference

class DevAppClientSpec extends FunSuite:

  private def bootstrapBodySentTo(answerOfApp: String)(
      check: DevAppClient => Unit
  ): Option[String] =
    val received = AtomicReference(Option.empty[String])
    val server = HttpServer.create(InetSocketAddress(InetAddress.getLoopbackAddress, 0), 0)
    server.createContext(
      "/",
      exchange =>
        val body = String(exchange.getRequestBody.readAllBytes(), StandardCharsets.UTF_8)
        if exchange.getRequestURI.getPath == "/__marcel/auth/bootstrap" then
          received.set(Some(body))
        val answer = answerOfApp.getBytes(StandardCharsets.UTF_8)
        exchange.sendResponseHeaders(200, answer.length)
        exchange.getResponseBody.write(answer)
        exchange.close()
    )
    server.start()
    try
      check(
        DevAppClient(s"http://localhost:${server.getAddress.getPort}/", HttpClient.newHttpClient())
      )
    finally server.stop(0)
    received.get

  test("an app that waits for its first administrator gets the development account") {
    val received = bootstrapBodySentTo("""{"needsFirstAdmin":true,"emailEnabled":true}""") {
      client =>
        assert(client.createFirstAdmin("token"))
    }
    assertEquals(
      received,
      Some("""{"token":"token","email":"dev@example.com","password":"marcel-dev"}""")
    )
  }

  test("an app without email login or with an administrator gets no account") {
    List(
      """{"needsFirstAdmin":true,"emailEnabled":false}""",
      """{"needsFirstAdmin":false,"emailEnabled":true}"""
    ).foreach { status =>
      assertEquals(
        bootstrapBodySentTo(status)(client => assert(!client.createFirstAdmin("token"))),
        None
      )
    }
  }

  test("the served state is read back, and another server has none") {
    val state =
      DevState(
        "http://localhost:1/",
        "log",
        Fingerprint.of(Nil),
        None,
        DevOutcome.Ready(TranslationProblems.Findings(Nil))
      )
    val _ = bootstrapBodySentTo(state.asJson.noSpaces)(client =>
      assertEquals(client.servedState, Some(state))
    )
    val _ = bootstrapBodySentTo("<html></html>")(client => assertEquals(client.servedState, None))
  }

  test("an app that is not listening serves no state") {
    val port = ServerSocket(0)
    val url = s"http://localhost:${port.getLocalPort}/"
    port.close()
    assertEquals(DevAppClient(url, HttpClient.newHttpClient()).servedState, None)
  }
