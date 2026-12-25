package marcel.test

import marcel.effects.TestOnlyEffectCapabilities.given

import io.circe.Json
import io.circe.parser.parse
import marcel.boot.{Secret, Secrets}
import marcel.values.Email
import marcel.effects.{
  EmailError,
  EmailLayout,
  EmailMessageId,
  EmailSender,
  FakeEmailSender,
  Mailbox,
  NonIdempotentWriteEffect,
  PlatformEmailSender,
  PlatformEmailSettings,
  PortFailure,
  ResendApiClient,
  ResendApiKey,
  ResendEmailSender,
  ResendMessage
}
import munit.FunSuite
import scalatags.Text.all.*

import java.net.http.{HttpClient, HttpHeaders, HttpRequest, HttpResponse}
import java.net.{Authenticator, CookieHandler, ProxySelector, URI}
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets
import java.time.Duration
import java.util.Optional
import java.util.concurrent.{CompletableFuture, ConcurrentLinkedQueue, Executor, Flow}
import javax.net.ssl.{SSLContext, SSLParameters, SSLSession}
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

class EmailSenderSpec extends FunSuite:

  private def withSecrets[A](bindings: Map[String, String])(f: => A): A =
    val previous = Secrets.keys.flatMap(k => Secrets.get(k).map(v => k -> v)).toMap
    Secrets.init(bindings)
    try f
    finally Secrets.init(previous)

  private val resendApiKey = ResendApiKey.parse("re_key").getOrElse(fail("no key"))

  private val welcomeMessage = ResendMessage(
    from = Mailbox.addressOnly(Email.unsafe("noreply@example.com")),
    to = Email.unsafe("alice@x.com"),
    subject = "Reset your password",
    html = p("Click here."),
    text = "Click here."
  )

  private def sendThrough(
      client: HttpClient,
      message: ResendMessage = welcomeMessage
  ): Either[PortFailure[EmailError], EmailMessageId] =
    new ResendApiClient(client).send_!(message, resendApiKey)

  private def sendKeyedThrough(
      client: HttpClient,
      key: String = "te-123:abcd"
  ): Either[PortFailure[EmailError], EmailMessageId] =
    new ResendApiClient(client)
      .send_!(welcomeMessage, resendApiKey)(using NonIdempotentWriteEffect(Some(key)))

  private def requestBody(client: RecordingHttpClient): Json =
    client.sentBodies.headOption
      .flatMap(body => parse(body).toOption)
      .getOrElse(fail("expected one JSON request body"))

  private def sentRequest(client: RecordingHttpClient): HttpRequest =
    client.requests.headOption.getOrElse(fail("no request was sent"))

  private def refusedWith(
      status: Int,
      name: String
  ): Either[PortFailure[EmailError], EmailMessageId] =
    sendKeyedThrough(
      RecordingHttpClient.respondingWith(status, s"""{"name":"$name","message":"nope"}""")
    )

  private def sendFailingWith(failure: Throwable): PortFailure[EmailError] =
    val result = sendThrough(RecordingHttpClient.failingWith(failure))
    result.left.getOrElse(fail(s"expected a port failure, got: $result"))

  private def isNotSent(result: Either[PortFailure[EmailError], EmailMessageId]): Boolean =
    result.left.exists(_.isInstanceOf[PortFailure.NotSent[?]])

  private def isOutcomeUnknown(result: Either[PortFailure[EmailError], EmailMessageId]): Boolean =
    result.left.exists(_.isInstanceOf[PortFailure.OutcomeUnknown[?]])

  test("the client posts to Resend with the bearer key and a JSON content type"):
    val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
    val _ = sendThrough(client)
    val request = sentRequest(client)
    assertEquals(request.uri.toString, "https://api.resend.com/emails")
    assertEquals(request.method, "POST")
    assertEquals(request.headers.firstValue("Authorization").orElse(""), "Bearer re_key")
    assertEquals(request.headers.firstValue("Content-Type").orElse(""), "application/json")

  test("the request body carries from, to, subject and both the html and text parts"):
    val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
    val _ = sendThrough(client)
    val body = requestBody(client).hcursor
    assertEquals(body.get[String]("from").toOption, Some("noreply@example.com"))
    assertEquals(body.downField("to").as[List[String]].toOption, Some(List("alice@x.com")))
    assertEquals(body.get[String]("subject").toOption, Some("Reset your password"))
    assertEquals(body.get[String]("html").toOption, Some("<p>Click here.</p>"))
    assertEquals(body.get[String]("text").toOption, Some("Click here."))

  test("a named sender goes out as its display header"):
    val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
    val named =
      welcomeMessage.copy(from = Mailbox.named(Email.unsafe("noreply@getmarcel.app"), "Ana, Ltda."))
    val _ = sendThrough(client, named)
    assertEquals(
      requestBody(client).hcursor.get[String]("from").toOption,
      Some("\"Ana, Ltda.\" <noreply@getmarcel.app>")
    )

  test("the capability's idempotency key is sent as the Idempotency-Key header"):
    val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
    val _ = sendKeyedThrough(client, "te-123:abcd")
    assertEquals(
      sentRequest(client).headers.firstValue("Idempotency-Key").orElse(""),
      "te-123:abcd"
    )

  test("no Idempotency-Key header is sent when the capability carries no key"):
    val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
    val _ = sendThrough(client)
    assert(!sentRequest(client).headers.map.containsKey("Idempotency-Key"))

  test("the rendered Frag is what reaches the Resend payload, already escaped"):
    val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
    val escaped = welcomeMessage.copy(
      html = EmailLayout(marcel.i18n.Locale.En, "Welcome")(p("<b>not bold</b>"))
    )
    val _ = sendThrough(client, escaped)
    val html = requestBody(client).hcursor
      .get[String]("html")
      .getOrElse(fail("expected an 'html' field"))
    assert(html.contains("&lt;b&gt;not bold&lt;/b&gt;"), s"expected escaped content: $html")
    assert(!html.contains("<b>not bold</b>"), s"raw markup leaked into the payload: $html")

  test("a 2xx answer yields the provider message id"):
    val client =
      RecordingHttpClient.respondingWith(200, """{"id":"49a3999c-0ce1-4ea6-ab68-afcd6dc2e794"}""")
    assertEquals(
      sendKeyedThrough(client),
      Right(EmailMessageId("49a3999c-0ce1-4ea6-ab68-afcd6dc2e794"))
    )

  test("a 2xx answer without an id has an unknown outcome"):
    val client = RecordingHttpClient.respondingWith(200, """{"status":"queued"}""")
    assert(isOutcomeUnknown(sendKeyedThrough(client)))

  test("a 2xx answer with an unreadable body has an unknown outcome (sent, result lost)"):
    sendKeyedThrough(RecordingHttpClient.respondingWith(200, "not-json")) match
      case Left(PortFailure.OutcomeUnknown(detail)) =>
        assert(detail.contains("unparseable"), s"expected 'unparseable' phrasing, got: $detail")
      case other => fail(s"expected OutcomeUnknown, got: $other")

  test("an answer below 400 that is not a 2xx was never sent, even with an id"):
    List(302 -> """{"id":"msg-1"}""", 304 -> "").foreach((status, body) =>
      assertEquals(
        sendKeyedThrough(RecordingHttpClient.respondingWith(status, body)),
        Left(PortFailure.NotSent(s"HTTP $status: $body"))
      )
    )

  test("a 4xx refusal is a known error carrying Resend's error name and message"):
    val client = RecordingHttpClient.respondingWith(
      403,
      """{"name":"validation_error","message":"From address is not verified","statusCode":403}"""
    )
    assertEquals(
      sendThrough(client),
      Left(
        PortFailure.Known(EmailError.Other("validation_error", "From address is not verified"))
      )
    )

  test("a used-up sending quota is its own known error"):
    List("daily_quota_exceeded", "monthly_quota_exceeded").foreach(name =>
      assertEquals(refusedWith(429, name), Left(PortFailure.Known(EmailError.QuotaExceeded)), name)
    )

  test("a same-key, different-payload conflict is a KeyConflict"):
    val body =
      """{"name":"invalid_idempotent_request","message":"Same idempotency key used with a different request payload."}"""
    sendKeyedThrough(RecordingHttpClient.respondingWith(409, body)) match
      case Left(PortFailure.KeyConflict(detail)) =>
        assert(detail.contains("invalid_idempotent_request"), detail)
      case other => fail(s"expected KeyConflict, got: $other")

  test("a 5xx has an unknown outcome and keeps the answer in its detail"):
    sendKeyedThrough(RecordingHttpClient.respondingWith(500, """{"oops":"server down"}""")) match
      case Left(PortFailure.OutcomeUnknown(detail)) =>
        assertEquals(detail, """HTTP 500: {"oops":"server down"}""")
      case other => fail(s"expected OutcomeUnknown, got: $other")

  test("a non-JSON 4xx body is a known error named by its status"):
    val gatewayPage = "<html>bad gateway</html>"
    assertEquals(
      sendThrough(RecordingHttpClient.respondingWith(400, gatewayPage)),
      Left(PortFailure.Known(EmailError.Other("http_400", s"HTTP 400: $gatewayPage")))
    )
    assert(isNotSent(sendThrough(RecordingHttpClient.respondingWith(429, gatewayPage))))

  test("refusals no retry can fix are known errors"):
    List(
      401 -> "restricted_api_key",
      403 -> "validation_error",
      422 -> "invalid_from_address"
    ).foreach((status, name) =>
      assertEquals(
        refusedWith(status, name),
        Left(PortFailure.Known(EmailError.Other(name, "nope")))
      )
    )

  test("transient 4xx refusals were never sent and stay retryable"):
    List(408 -> "timeout", 409 -> "concurrent_idempotent_requests", 429 -> "rate_limit_exceeded")
      .foreach((status, name) => assert(isNotSent(refusedWith(status, name)), status))

  test("a nameless 429 is a rate limit"):
    val result = sendKeyedThrough(
      RecordingHttpClient.respondingWith(429, """{"message":"slow down"}""")
    )
    assert(isNotSent(result), result.toString)

  test("a refused connection never reached Resend"):
    assertEquals(
      sendFailingWith(new java.net.ConnectException("connection refused")),
      PortFailure.NotSent("ConnectException: connection refused")
    )

  test("a response timeout has an unknown outcome"):
    assert(
      sendFailingWith(new java.net.http.HttpTimeoutException("request timed out"))
        .isInstanceOf[PortFailure.OutcomeUnknown[?]]
    )

  test("an API key is trimmed and must not be empty"):
    assertEquals(ResendApiKey.parse(" re_key ").map(_.reveal), Some("re_key"))
    List("", "   ", "\n").foreach(raw => assertEquals(ResendApiKey.parse(raw), None, raw))

  test("an API key prints redacted"):
    assertEquals(resendApiKey.toString, "ResendApiKey(<redacted>)")

  private def appSender(
      client: HttpClient,
      apiKeyName: String = "RESEND_API_KEY",
      senderName: String = "MAIL_FROM"
  ): ResendEmailSender =
    new ResendEmailSender(
      apiKey = Secret(apiKeyName, ""),
      from = Secret(senderName, "", masked = false),
      httpClient = client
    )

  private def appSend(
      sender: ResendEmailSender,
      from: Option[Email]
  ): Either[PortFailure[EmailError], EmailMessageId] =
    sender.send_!(
      to = Email.unsafe("a@x.com"),
      subject = "s",
      html = p("h"),
      text = "h",
      from = from
    )

  private def notConfigured(
      setting: String,
      problem: String
  ): Either[PortFailure[EmailError], EmailMessageId] =
    Left(PortFailure.Known(EmailError.NotConfigured(setting, problem)))

  test("send_!: an explicit per-call from wins over the sender secret"):
    withSecrets(Map("RESEND_API_KEY" -> "re_key", "MAIL_FROM" -> "Marcel <noreply@x.com>")) {
      val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
      val result = appSend(appSender(client), Some(Email.unsafe("override@x.com")))
      assertEquals(result, Right(EmailMessageId("msg-1")))
      assertEquals(requestBody(client).hcursor.get[String]("from"), Right("override@x.com"))
    }

  test("send_!: an unset sender secret is NotConfigured naming the secret and the problem"):
    withSecrets(Map("RESEND_API_KEY" -> "re_key")) {
      val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
      assertEquals(
        appSend(appSender(client, senderName = "UNBOUND_SENDER_XYZ"), from = None),
        notConfigured("UNBOUND_SENDER_XYZ", "it is not set")
      )
      assertEquals(client.requests, Nil)
    }

  test("send_!: a malformed sender secret is NotConfigured saying why it is invalid"):
    withSecrets(Map("RESEND_API_KEY" -> "re_key", "MALFORMED_SENDER_XYZ" -> "not-an-email")) {
      val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
      assertEquals(
        appSend(appSender(client, senderName = "MALFORMED_SENDER_XYZ"), from = None),
        notConfigured("MALFORMED_SENDER_XYZ", "the address is not a valid email address")
      )
      assertEquals(client.requests, Nil)
    }

  List("Marcel <noreply@getmarcel.app>", "noreply@getmarcel.app").foreach: mailFrom =>
    test(s"MAIL_FROM=$mailFrom reaches the Resend request body's from field"):
      withSecrets(Map("RESEND_API_KEY" -> "re_key", "MAIL_FROM" -> mailFrom)) {
        val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
        val result = appSend(appSender(client), from = None)
        assertEquals(result, Right(EmailMessageId("msg-1")))
        assertEquals(requestBody(client).hcursor.get[String]("from"), Right(mailFrom))
      }

  test("send_!: a sender secret with an injected header line is NotConfigured"):
    withSecrets(
      Map(
        "RESEND_API_KEY" -> "re_key",
        "MAIL_FROM" -> "Marcel\r\nBcc: victim@evil.com <noreply@getmarcel.app>"
      )
    ) {
      val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
      assertEquals(
        appSend(appSender(client), from = None),
        notConfigured("MAIL_FROM", "it contains a line break or another control character")
      )
      assertEquals(client.requests, Nil)
    }

  test("send_!: an unset API key is NotConfigured without any network"):
    withSecrets(Map.empty) {
      val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
      assertEquals(
        appSend(appSender(client, apiKeyName = "UNBOUND_KEY_XYZ"), Some(Email.unsafe("f@x.com"))),
        notConfigured("UNBOUND_KEY_XYZ", "it is not set")
      )
      assertEquals(client.requests, Nil)
    }

  test("send_!: bound-but-blank API key is NotConfigured without any network"):
    withSecrets(Map("BLANK_KEY_XYZ" -> "   ")) {
      val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
      assertEquals(
        appSend(appSender(client, apiKeyName = "BLANK_KEY_XYZ"), Some(Email.unsafe("f@x.com"))),
        notConfigured("BLANK_KEY_XYZ", "it is set but empty")
      )
      assertEquals(client.requests, Nil)
    }

  test("send_!: the app sender posts through the injected client"):
    withSecrets(Map("INJECTED_KEY_XYZ" -> "re_injected", "MAIL_FROM" -> "noreply@x.com")) {
      val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-9"}""")
      val result = appSend(appSender(client, apiKeyName = "INJECTED_KEY_XYZ"), from = None)
      assertEquals(result, Right(EmailMessageId("msg-9")))
      assertEquals(
        sentRequest(client).headers.firstValue("Authorization").orElse(""),
        "Bearer re_injected"
      )
    }

  test("send_!: the app sender hands Resend's refusal to the app as a known error"):
    withSecrets(Map("RESEND_API_KEY" -> "re_key")) {
      val client = RecordingHttpClient.respondingWith(
        401,
        """{"name":"restricted_api_key","message":"no"}"""
      )
      assertEquals(
        appSend(appSender(client), Some(Email.unsafe("f@x.com"))),
        Left(PortFailure.Known(EmailError.Other("restricted_api_key", "no")))
      )
    }

  test("FakeEmailSender records every send_! call in order"):
    val fake = new FakeEmailSender
    val _ = fake.send_!(Email.unsafe("a@x.com"), "first", p("1"), "1")
    val _ = fake.send_!(Email.unsafe("b@x.com"), "second", p("2"), "2")
    val sent = fake.sent
    assertEquals(sent.size, 2)
    assertEquals(sent.map(_.to.value), List("a@x.com", "b@x.com"))
    assertEquals(sent.map(_.subject), List("first", "second"))

  test("FakeEmailSender returns Right with a fake-prefixed id"):
    val fake = new FakeEmailSender
    val r = fake.send_!(Email.unsafe("a@x.com"), "s", p("h"), "h")
    assert(r.exists(_.value.startsWith("fake-")), s"expected fake- prefix, got: $r")

  test("FakeEmailSender.clear() empties the captured log"):
    val fake = new FakeEmailSender
    val _ = fake.send_!(Email.unsafe("a@x.com"), "s", p("h"), "h")
    fake.clear()
    assertEquals(fake.sent, Nil)

  test("FakeEmailSender uses provided 'from' when override is given"):
    val fake = new FakeEmailSender
    val _ = fake.send_!(
      to = Email.unsafe("a@x.com"),
      subject = "s",
      html = p("h"),
      text = "h",
      from = Some(Email.unsafe("custom@x.com"))
    )
    assertEquals(fake.sent.head.from.value, "custom@x.com")

  test("a Frag escapes user-controlled text instead of emitting it as markup"):
    val hostile = """<script>alert("x")</script> Tom & 'Jerry'"""
    val fake = new FakeEmailSender
    val _ = fake.send_!(Email.unsafe("a@x.com"), "s", p(hostile), hostile)
    val rendered = fake.sent.head.html
    assert(!rendered.contains("<script>"), s"script tag survived escaping: $rendered")
    assert(rendered.contains("&lt;script&gt;"), s"expected escaped tag, got: $rendered")
    assert(rendered.contains("Tom &amp; "), s"expected escaped ampersand, got: $rendered")
    assertEquals(fake.sent.head.text, hostile)

  test("a hostile attribute value cannot break out of the attribute it sits in"):
    val fake = new FakeEmailSender
    val hostileHref = """https://x.com/?q="onmouseover="alert(1)"""
    val _ = fake.send_!(Email.unsafe("a@x.com"), "s", a(href := hostileHref)("go"), "go")
    val rendered = fake.sent.head.html
    assert(!rendered.contains("onmouseover=\"alert"), s"attribute break-out: $rendered")
    assert(rendered.contains("&quot;onmouseover=&quot;"), s"expected escaped quotes: $rendered")

  private val platformAddress = Email.unsafe("noreply@getmarcel.app")
  private val platformSettings = PlatformEmailSettings(resendApiKey, platformAddress)

  private def configuredPlatformSender(
      appName: String,
      client: HttpClient = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
  ): PlatformEmailSender.Configured =
    PlatformEmailSender.of(Some(platformSettings), appName, new ResendApiClient(client)) match
      case configured: PlatformEmailSender.Configured => configured
      case other => fail(s"expected a configured sender, got $other")

  private def sendReset(sender: EmailSender, from: Option[Email] = None) =
    sender.send_!(Email.unsafe("ana@x.com"), "Reset", p("hi"), "hi", from)

  test("platform settings never print the key"):
    assert(!platformSettings.toString.contains("re_key"), platformSettings.toString)

  test("no settings gives the unconfigured sender"):
    val sender = PlatformEmailSender.of(None, "Salon", new ResendApiClient(RecordingHttpClient()))
    assert(sender eq PlatformEmailSender.Unconfigured)

  test("an unconfigured platform sender refuses as NotConfigured before any network"):
    assertEquals(
      sendReset(PlatformEmailSender.Unconfigured),
      notConfigured("MARCEL_PLATFORM_RESEND_API_KEY", "it is not set")
    )

  test("the platform sender is rendered as app name plus the platform address"):
    assertEquals(
      configuredPlatformSender("Salon").sender.headerValue,
      "Salon <noreply@getmarcel.app>"
    )

  test("an app name with a comma or dot is quoted in the sender header"):
    assertEquals(
      configuredPlatformSender("Ana, Ltda.").sender.headerValue,
      "\"Ana, Ltda.\" <noreply@getmarcel.app>"
    )

  test("a blank app name falls back to the bare platform address"):
    assertEquals(configuredPlatformSender("  ").sender.headerValue, "noreply@getmarcel.app")

  test("a control character in the app name cannot inject a header line"):
    val header = configuredPlatformSender("Salon\r\nBcc: evil@x.com").sender.headerValue
    assert(!header.exists(Character.isISOControl), header)

  test("a configured platform sender posts as the platform with its bearer key"):
    val client = RecordingHttpClient.respondingWith(200, """{"id":"msg-1"}""")
    assertEquals(
      sendReset(configuredPlatformSender("Salon", client)),
      Right(EmailMessageId("msg-1"))
    )
    assertEquals(
      sentRequest(client).headers.firstValue("Authorization").orElse(""),
      "Bearer re_key"
    )
    assertEquals(
      requestBody(client).hcursor.get[String]("from").toOption,
      Some("Salon <noreply@getmarcel.app>")
    )

  test("a per-call from on the configured platform sender is a programming error, never sent"):
    val client = RecordingHttpClient()
    val thrown = intercept[IllegalArgumentException](
      sendReset(configuredPlatformSender("Salon", client), Some(Email.unsafe("x@y.com")))
    )
    assertEquals(
      thrown.getMessage,
      "requirement failed: platform email always sends from the platform sender"
    )
    assertEquals(client.requests, Nil)

  test("a configured platform sender reports a provider refusal as a known error"):
    val client =
      RecordingHttpClient.respondingWith(401, """{"name":"restricted_api_key","message":"no"}""")
    assertEquals(
      sendReset(configuredPlatformSender("Salon", client)),
      Left(PortFailure.Known(EmailError.Other("restricted_api_key", "no")))
    )

  test("a configured platform sender reports a refused connection as NotSent"):
    val client = RecordingHttpClient.failingWith(new java.net.ConnectException("refused"))
    assert(isNotSent(sendReset(configuredPlatformSender("Salon", client))))

  test("a configured platform sender reports a lost response as an unknown outcome"):
    val client = RecordingHttpClient.failingWith(new java.net.http.HttpTimeoutException("slow"))
    assert(isOutcomeUnknown(sendReset(configuredPlatformSender("Salon", client))))

final class RecordingHttpClient private (outcome: Either[Throwable, (Int, String)])
    extends HttpClient:

  private val recorded = new ConcurrentLinkedQueue[HttpRequest]()

  def requests: List[HttpRequest] = recorded.asScala.toList

  def sentBodies: List[String] = requests.flatMap(request =>
    request.bodyPublisher.toScala.toList.map(publisher =>
      val subscriber = HttpResponse.BodySubscribers.ofString(StandardCharsets.UTF_8)
      publisher.subscribe(new BodyForwarder(subscriber))
      subscriber.getBody.toCompletableFuture.get()
    )
  )

  override def send[T](
      request: HttpRequest,
      responseBodyHandler: HttpResponse.BodyHandler[T]
  ): HttpResponse[T] =
    recorded.add(request)
    outcome match
      case Left(failure) => throw failure
      case Right((status, body)) =>
        new CannedResponse(request, status, body).asInstanceOf[HttpResponse[T]]

  override def sendAsync[T](
      request: HttpRequest,
      responseBodyHandler: HttpResponse.BodyHandler[T]
  ): CompletableFuture[HttpResponse[T]] =
    CompletableFuture.completedFuture(send(request, responseBodyHandler))

  override def sendAsync[T](
      request: HttpRequest,
      responseBodyHandler: HttpResponse.BodyHandler[T],
      pushPromiseHandler: HttpResponse.PushPromiseHandler[T]
  ): CompletableFuture[HttpResponse[T]] = sendAsync(request, responseBodyHandler)

  override def cookieHandler(): Optional[CookieHandler] = Optional.empty()
  override def connectTimeout(): Optional[Duration] = Optional.empty()
  override def followRedirects(): HttpClient.Redirect = HttpClient.Redirect.NEVER
  override def proxy(): Optional[ProxySelector] = Optional.empty()
  override def sslContext(): SSLContext = SSLContext.getDefault
  override def sslParameters(): SSLParameters = new SSLParameters()
  override def authenticator(): Optional[Authenticator] = Optional.empty()
  override def version(): HttpClient.Version = HttpClient.Version.HTTP_1_1
  override def executor(): Optional[Executor] = Optional.empty()

object RecordingHttpClient:
  def apply(): RecordingHttpClient = respondingWith(500, "{}")
  def respondingWith(status: Int, body: String): RecordingHttpClient =
    new RecordingHttpClient(Right((status, body)))
  def failingWith(failure: Throwable): RecordingHttpClient =
    new RecordingHttpClient(Left(failure))

private final class BodyForwarder(subscriber: HttpResponse.BodySubscriber[String])
    extends Flow.Subscriber[ByteBuffer]:
  override def onSubscribe(subscription: Flow.Subscription): Unit =
    subscriber.onSubscribe(subscription)
  override def onNext(item: ByteBuffer): Unit = subscriber.onNext(java.util.List.of(item))
  override def onError(throwable: Throwable): Unit = subscriber.onError(throwable)
  override def onComplete(): Unit = subscriber.onComplete()

private final class CannedResponse(sentRequest: HttpRequest, status: Int, bodyText: String)
    extends HttpResponse[String]:
  override def statusCode(): Int = status
  override def request(): HttpRequest = sentRequest
  override def previousResponse(): Optional[HttpResponse[String]] = Optional.empty()
  override def headers(): HttpHeaders = HttpHeaders.of(java.util.Map.of(), (_, _) => true)
  override def body(): String = bodyText
  override def sslSession(): Optional[SSLSession] = Optional.empty()
  override def uri(): URI = sentRequest.uri()
  override def version(): HttpClient.Version = HttpClient.Version.HTTP_1_1
