package marcel.test

import marcel.effects.{HttpAnswer, PortFailure}
import munit.FunSuite

import java.net.{InetAddress, ServerSocket, URI}
import java.net.http.{HttpClient, HttpRequest}

class PortFailureSpec extends FunSuite:

  private val refused: HttpAnswer => PortFailure[TestRefusal] =
    answer => PortFailure.Known(TestRefusal.Refused(answer.body))

  test("fromHttp: an answer below 400 is the happy path"):
    List(200, 201, 204, 302).foreach(status =>
      assertEquals(
        PortFailure.fromHttp(HttpAnswer(status, "ok"))(refused),
        Right(HttpAnswer(status, "ok"))
      )
    )

  test("fromHttp: a 429 was never acted on, so it is NotSent"):
    assertEquals(
      PortFailure.fromHttp(HttpAnswer(429, "slow down"))(refused),
      Left(PortFailure.NotSent("HTTP 429: slow down"))
    )

  test("fromHttp: a 5xx may have taken effect, so its outcome is unknown"):
    List(500, 502, 503).foreach(status =>
      assertEquals(
        PortFailure.fromHttp(HttpAnswer(status, "down"))(refused),
        Left(PortFailure.OutcomeUnknown(s"HTTP $status: down"))
      )
    )

  test("fromHttp: every other 4xx is the port's to classify"):
    List(400, 401, 404, 409, 422).foreach(status =>
      assertEquals(
        PortFailure.fromHttp(HttpAnswer(status, s"refused-$status"))(refused),
        Left(PortFailure.Known(TestRefusal.Refused(s"refused-$status")))
      )
    )

  test("fromHttp: a long answer body is cut in the failure detail"):
    val detail = PortFailure.fromHttp(HttpAnswer(503, "x" * 2000))(refused) match
      case Left(PortFailure.OutcomeUnknown(detail)) => detail
      case other => fail(s"expected OutcomeUnknown, got: $other")
    assertEquals(detail, "HTTP 503: " + "x" * 500)

  private def request: HttpRequest =
    HttpRequest.newBuilder(URI.create("https://provider.test/charge")).build()

  private def exchangeWith(client: HttpClient) = PortFailure.exchange(client)(request)

  test("exchange: an answer of any status is the provider's answer"):
    assertEquals(
      exchangeWith(RecordingHttpClient.respondingWith(422, "nope")),
      Right(HttpAnswer(422, "nope"))
    )

  test("exchange: a request that fails to build is never sent"):
    val client = RecordingHttpClient.respondingWith(200, "ok")
    val result = PortFailure.exchange(client)(
      HttpRequest.newBuilder(URI.create("https://provider.test/search?q=a b")).build()
    )
    result match
      case Left(PortFailure.NotSent(detail)) =>
        assert(detail.startsWith("IllegalArgumentException: Illegal character in query"), detail)
      case other => fail(s"expected NotSent, got $other")
    assertEquals(client.requests, Nil)
    assertEquals(exchangeWith(client), Right(HttpAnswer(200, "ok")))
    assertEquals(client.requests.map(_.uri.toString), List("https://provider.test/charge"))

  test("exchange: endless recursion while building the request sends nothing"):
    val client = RecordingHttpClient.respondingWith(200, "ok")
    val result = PortFailure.exchange(client)(
      HttpRequest.newBuilder(URI.create(s"/${EndlessRecursion.depth(0)}")).build()
    )
    assertEquals(
      result,
      Left(PortFailure.NotSent("AppCodeFailure: java.lang.StackOverflowError"))
    )
    assertEquals(client.requests, Nil)

  test("exchange: a connect-level failure never reached the provider"):
    List(
      new java.net.ConnectException("connection refused"),
      new java.net.UnknownHostException("provider.test"),
      new javax.net.ssl.SSLHandshakeException("handshake"),
      new java.net.http.HttpConnectTimeoutException("connect")
    ).foreach(thrown =>
      assertEquals(
        exchangeWith(RecordingHttpClient.failingWith(thrown)),
        Left(PortFailure.NotSent(s"${thrown.getClass.getSimpleName}: ${thrown.getMessage}"))
      )
    )

  test("exchange: a refused local port never reached the provider"):
    val closedPort =
      val socket = new ServerSocket(0, 1, InetAddress.getLoopbackAddress)
      try socket.getLocalPort
      finally socket.close()
    val result = PortFailure.exchange(HttpClient.newHttpClient())(
      HttpRequest.newBuilder(URI.create(s"http://127.0.0.1:$closedPort/charge")).build()
    )
    result match
      case Left(PortFailure.NotSent(detail)) =>
        assert(detail.startsWith("ConnectException"), detail)
      case other => fail(s"expected NotSent, got $other")

  test("exchange: a response timeout has an unknown outcome"):
    assertEquals(
      exchangeWith(
        RecordingHttpClient.failingWith(new java.net.http.HttpTimeoutException("timed out"))
      ),
      Left(PortFailure.OutcomeUnknown("HttpTimeoutException: timed out"))
    )

  test("exchange: any other failure while sending has an unknown outcome"):
    assertEquals(
      exchangeWith(RecordingHttpClient.failingWith(new IllegalArgumentException("bad header"))),
      Left(PortFailure.OutcomeUnknown("IllegalArgumentException: bad header"))
    )
    assertEquals(
      exchangeWith(RecordingHttpClient.failingWith(new RuntimeException(null: String))),
      Left(PortFailure.OutcomeUnknown("RuntimeException: "))
    )

  test("exchange: an interrupt has an unknown outcome and leaves the thread interrupted"):
    val result = exchangeWith(RecordingHttpClient.failingWith(new InterruptedException("stop")))
    assert(Thread.interrupted(), "the interrupt flag was swallowed")
    assertEquals(result, Left(PortFailure.OutcomeUnknown("InterruptedException: stop")))

  test("mapKnown converts only the known error and keeps every other variant"):
    val convert: TestRefusal => String = { case TestRefusal.Refused(reason) => reason }
    assertEquals(
      PortFailure.Known(TestRefusal.Refused("declined")).mapKnown(convert),
      PortFailure.Known("declined")
    )
    List[PortFailure[TestRefusal]](
      PortFailure.NotSent("a"),
      PortFailure.OutcomeUnknown("b"),
      PortFailure.KeyConflict("c")
    ).foreach(failure => assertEquals(failure.mapKnown(convert): PortFailure[Any], failure))
