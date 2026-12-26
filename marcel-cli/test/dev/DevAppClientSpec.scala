package marcel.cli.dev

import com.sun.net.httpserver.HttpServer
import munit.FunSuite

import java.net.http.HttpClient
import java.net.{InetAddress, InetSocketAddress}
import java.nio.charset.StandardCharsets
import java.util.concurrent.atomic.AtomicReference

class DevAppClientSpec extends FunSuite:

  /** Runs `check` against an app that answers `status`; returns the bootstrap body it received. */
  private def withApp(status: String)(check: DevAppClient => Unit): Option[String] =
    val received = AtomicReference(Option.empty[String])
    val server = HttpServer.create(InetSocketAddress(InetAddress.getLoopbackAddress, 0), 0)
    server.createContext(
      "/",
      exchange =>
        val body = String(exchange.getRequestBody.readAllBytes(), StandardCharsets.UTF_8)
        if exchange.getRequestURI.getPath == "/__marcel/auth/bootstrap" then
          received.set(Some(body))
        val answer = status.getBytes(StandardCharsets.UTF_8)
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
    val received = withApp("""{"needsFirstAdmin":true,"emailEnabled":true}""") { client =>
      assert(client.isAnswering)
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
      assertEquals(withApp(status)(client => assert(!client.createFirstAdmin("token"))), None)
    }
  }

  test("an app that is not listening does not answer") {
    val port = java.net.ServerSocket(0)
    val url = s"http://localhost:${port.getLocalPort}/"
    port.close()
    assert(!DevAppClient(url, HttpClient.newHttpClient()).isAnswering)
  }
